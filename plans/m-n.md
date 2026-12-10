# Plan: tasks on several OS threads (M:N)

Roadmap item 9, second milestone. The first ([green-threads.md](green-threads.md))
runs every task on one OS thread. This one runs them on a pool of OS
threads, so that tasks that compute run in parallel. The language doesn't
change: `std::task` and `std::channel` keep their meaning, and a program
that is correct on one thread is correct on several.

The aim is the best concurrency runtime we can build, taking each idea
from wherever it was done best: Go, Erlang, Tokio, OCaml, Cilk, the
MaPLe compiler, or the research behind them. Each section below says
what we take, from where, and what we leave.

## What Aja has that the others don't

Three properties of Aja, all already true, decide most of this plan:

1. **No data races, by construction.** Every value is immutable except a
   `var` cell, and a cell never reaches a second task (the checker and
   the runtime both enforce it). Go has a shared mutable heap and a race
   detector; Aja has nothing to detect. Pony and Erlang get the same
   guarantee, with reference capabilities or with copying; Aja gets it
   from immutability.
2. **Values cross between tasks at a few known points:** the closure
   given to `spawn`, a value sent on a channel, and a task's result
   through `join`. The runtime already stops at the first two to check
   for cells (`intrinsics.rs`). Globals are written only while the
   program starts (and by the REPL, one input at a time).
3. **Structured concurrency.** Every task belongs to a scope, and no task
   outlives its scope, so the tasks of a run form a tree, as in Cilk and
   fork-join languages.

Together they make a memory design possible that a language with a
shared mutable heap can't use: each task allocates into a heap of its
own, that heap can be collected without stopping or even telling any
other thread, and memory only has to be moved, rarely, when a value
crosses to another task.

## Memory: task heaps

**What we take:** local heaps with promotion, from Doligez, Leroy, and
Gonthier's concurrent collector for ML (POPL 1993, 1994) and its
descendants Manticore (Fluet, Rainey, Reppy et al.) and MultiMLton
(Sivaramakrishnan, Ziarek, Jagannathan, ISMM 2012); per-process
collection from Erlang; and, as the end point, hierarchical heaps that
follow the task tree, from MaPLe (Raghunathan et al., ICFP 2016; Guatto
et al., PPoPP 2018; Westrick et al., POPL 2020; Arora, Westrick, Acar,
POPL 2021).

- **Each task has a heap of its own**, which it alone allocates into,
  with no lock and no atomic operation. A task that allocates nothing
  has an empty one. Its first block can live in the page that already
  holds the task's stack top and registers (see `Memory` in `rt.rs`), so
  a small task still costs one page.
- **The invariant:** nothing outside a task's heap points into it,
  except that task's own registers. A shared object never points into a
  task heap.
- **So a task's heap is collected by the task itself**, when it runs
  out of room, from its own registers alone, without stopping or telling
  any other thread. Pauses are as short as the task's live data is
  small, as in Erlang, where millions of processes each collect on
  their own. Most tasks finish before they ever collect, and then their
  heap is freed whole.
- **Promotion keeps the invariant.** When a value crosses to another
  task (at `spawn`, `send`, or `join`), what it reaches in the sender's
  heap moves to a heap both tasks can see. This is the walk the runtime
  already does to look for cells, so it costs a second pass over the
  same objects; and a value that is already shared is never walked
  again, as `cell_free` already does for cells.
- **Where promoted values go** is the step that improves over the
  stages:
  - First, one **shared heap** (the Doligez-Leroy design, two levels).
  - Then a **hierarchy that follows scopes** (MaPLe's design). A scope's
    tasks see their parents' heaps; a task's heap is merged into its
    parent's when it is joined, which costs nothing per object; and a
    value sent on a channel moves only as far up as the heap the channel
    lives in, which every task using the channel can already see. A
    `fib` that spawns and joins never copies anything.
- **The shared heap is collected concurrently**, while tasks run,
  marking from a snapshot (Yuasa) with a write barrier. In Go every
  pointer write needs that barrier. In Aja, objects never change once
  made, so the only writes into shared objects are the runtime's own
  (channel buffers, task results, scope state), and compiled code needs
  no barrier at all. Each task's heap is a root of this collection: a
  running task scans its own at its next safepoint, and the collector
  scans a parked task's itself, as in Doligez-Gonthier's handshakes. No
  thread ever stops for the whole heap.
- **Collection nodes become heap objects.** List, map, and sorted-map
  nodes are reference-counted Rust allocations today. Making them
  objects in the task heaps puts everything a value reaches in one place
  for promotion and collection, and removes the `Rc`s rather than paying
  for atomic `Arc`s.

**What we leave:**

- *A single shared heap that stops every thread to collect* (the first
  draft of this plan). It is simple, but every collection pauses every
  task, and the pause grows with the whole heap. It stays as the first
  working stage, and as the oracle the later stages are tested against.
- *Erlang's copying on every send.* It gives fully separate heaps, but
  copies even values that never change, which `std::channel` promises
  not to do. Promotion moves a value once, and never again.
- *Pony's ORCA* (counting references across actor heaps). Powerful, but
  built for mutable actors; Aja's immutability makes promotion simpler.
- *Reference counting with cycle collection* (Swift, Perceus). Settled
  against in DESIGN.md, and atomic counts are what M:N would make
  expensive.

## Scheduling

**What we take:** Go's processors and Tokio's refinements of them, with
Erlang's reductions, which Aja already counts.

- **A worker per core** by default, set by `AJA_THREADS`, as Go's
  `GOMAXPROCS`.
- **Each worker has a local run queue** (a bounded ring), and there is a
  global queue for tasks woken from outside a worker (by a timer, the
  poller, or a blocking call that finished). A worker checks the global
  queue every so many turns, so nothing there waits forever (Go checks
  every 61).
- **A "next" slot** (Go's `runnext`, Tokio's LIFO slot): a task woken by
  the running task runs next on the same worker, so a channel ping-pong
  stays on one core with warm caches. The slot is limited to a few uses
  in a row, so two tasks can't starve the queue.
- **Stealing**: an idle worker takes half of another's queue. Only a
  few idle workers search at once (Go's spinning limit, Tokio's
  searching count), so a burst of wake-ups doesn't wake every thread.
- **Preemption by reductions**, as today: compiled code counts down at
  calls and loop back edges. Go needed signals for loops with no calls;
  Aja counts back edges, so it never will.
- **Join runs an unstarted task inline.** A task that joins a task that
  no worker has started yet runs it at once, on the same worker, rather
  than waiting for it to be scheduled (as Cilk and Rayon do for
  fork-join). Recursive `spawn`/`join` then costs little more than a
  call when every core is already busy.
- **Later, heartbeat scheduling** (Acar, Charguéraud, Guatto, Rainey,
  Sieczkowski, PLDI 2018): spawns are recorded cheaply and only turned
  into real parallel tasks every so many microseconds, which bounds the
  cost of fine-grained parallelism in theory and in practice. It needs
  the inline join first.

**Timers** are a heap per worker (Go since 1.14), not one global heap
behind a lock. **The poller** (kqueue or epoll) is shared; a worker with
nothing to run waits on it, so I/O readiness wakes a worker directly.

## Blocking and long natives

**What we take:** Go's hand-off, and Erlang's separate pool of
schedulers for blocking work.

- Natives that are known to block (file system calls, DNS, `connect`
  today) run on a **pool of blocking threads**, as Tokio's
  `spawn_blocking` and Erlang's dirty I/O schedulers do, and the task
  waits as it would on a socket. On Linux, `io_uring` can take file I/O
  off the pool later.
- For a native that runs long without blocking (sorting a huge list,
  say), a **monitor thread** (Go's `sysmon`) notices a worker that has
  been in one native for more than a few milliseconds and hands that
  worker's queue to a spare thread, so the other tasks keep running.
- Natives also **count reductions** for the work they do (Erlang's
  BIFs do), so a loop that calls an expensive native still takes turns
  fairly.

## Waiting on several things: `select` and timeouts

**What we take:** first-class events from Concurrent ML (Reppy, PLDI
1991), and cancel scopes from Trio.

- A **receive, a send, a join, a timeout, or a socket being ready is an
  event**, a value. `select` waits on a list of events and gives the
  first that happens; the others are withdrawn, which is what CML
  formalised, and what Go's `select` can't express as a value. Events
  compose: `wrap` changes what an event gives, so a library can build a
  `recv_or_timeout` out of two events without the runtime's help.
- **Timeouts are cancellation**, as in Trio (`move_on_after`) and in
  Aja's scopes already: a deadline on a scope cancels it when it
  passes, unwinding its tasks through their deferred code. There is one
  way to stop work, not two.

This is the design for `select`; it lands after M:N, but the scheduler's
waits are built from the start as events that can be withdrawn, so it
needs no rework.

## Testing concurrent programs

**What we take:** deterministic simulation from FoundationDB and
TigerBeetle, and schedule exploration from CHESS and Probabilistic
Concurrency Testing (Burckhardt, Kothari, Musuvathi, Nagarakatte, ASPLOS
2010).

Since tasks can't race on memory, the only thing that can differ between
two runs of a test is the order in which tasks pass their waits and
safepoints. So `aja test` can run every concurrent test on one thread
under a **scheduler that picks the next task from a seed**, many times
with different seeds, using PCT's way of choosing, which finds bugs of a
given depth with a known probability. A failure prints its seed, and
`aja test --seed N` replays it exactly. Go can't offer this, since a
race there can happen anywhere in memory; in Aja it covers every
ordering a program can see. The runtime's own concurrency is tested the
same way.

## Steps

Each step leaves every test passing, and `AJA_THREADS=1` behaves as
today, the same every run.

1. **Schedule exploration for `aja test`** (seeded, PCT). It comes
   first because every later step is tested with it. ✅ A test that
   starts tasks runs in the two schedules of each of up to 50 seeds
   (`--seeds`), with time passing as the scheduler says, and `--seed`
   replays one. A task that keeps others waiting for 1,000 steps drops
   in priority, since PCT assumes every task finishes on its own and an
   Aja task may run until another cancels it.
2. **Split the runtime into shared and per-worker parts.** ✅ The
   native `Rt` is now three things:
   - a `Runtime` that the workers will share: the heap, the scheduler,
     globals, literals, and code;
   - a `Worker` for each OS thread: the task it is running, and an
     error on its way out;
   - a `Context` for each task, kept in its fiber: the fields compiled
     code reads at fixed offsets (register and stack limits, budget,
     deferred calls), the task's turn state, and the worker running it.

   Compiled code gets the task's `Context`, not the `Worker` as first
   planned: it keeps the pointer in the frames on the task's machine
   stack, which go wherever the task goes, so a task that moves to
   another thread must keep pointing at the same thing. Its context is
   pointed at the new worker when the turn starts. `Proto`, `Layout`,
   and the spawn sites the scheduler keeps are behind `Arc`. The
   benchmarks (`fib`, a channel ping-pong, and allocating closures and
   structs) are unchanged, within 1%. The locks for scope, task, and
   channel state wait for step 3: they only matter once the heap is
   shared, and how they are taken depends on how it is shared.
3. **Several workers, one shared heap that stops every thread to
   collect.** Local queues, stealing, the next slot, per-worker timers,
   the shared poller, the deadlock check, the blocking pool. This is a
   complete, correct M:N runtime, and the baseline every later step is
   measured and tested against. The scope, task, and channel state goes
   behind locks, and the nodes of lists, maps, and sorted maps, which
   are `Rc`s outside the heap, become `Arc`s until step 4 moves them
   into it, since tasks on different threads share them.
4. **Task heaps, promoting to the shared heap.** Collection nodes become
   heap objects; each task allocates into and collects its own heap;
   `spawn`, `send`, and `join` promote. The shared heap still stops
   every thread to collect, but now holds only what crossed between
   tasks.
5. **Collect the shared heap concurrently**, with handshakes instead of
   stopping every thread.
6. **Heaps that follow scopes**: merge on join, promote only up to the
   channel's heap.
7. **Inline join, then heartbeat scheduling.**
8. **The VM**, on the same scheduler and heaps. Until then it stays M:1,
   which suits `aja test` and the REPL.

`select` and timeouts follow, on the events the scheduler already has.

Every step is measured, on 1 thread and on N, against: `fib` in nested
tasks, a channel ping-pong, a pipeline of channels, a map built in
parallel and then merged, and the HTTP server under load, for
throughput, the longest pause, and memory per task.

## Open questions

- **Handles or pointers.** `Gc` is an index into a table of objects
  today. A table makes promotion cheap (an object changes heap without
  moving, so nothing pointing to it changes) at the price of an
  indirection on every access. Pointers are faster to follow, but
  promotion must then copy and leave forwarding addresses. Keep the
  table through step 4, and decide with the benchmarks.
- **The size of a value.** A `Value` is 32 bytes. Halving it would halve
  the memory registers, channels, and collections use, and matters more
  once many cores share the memory bus. A separate change, but worth
  doing before the benchmarks are taken as final.
- **How deep promotion goes before step 6.** A large structure built by
  one task and sent once is copied or relinked once, which is the cost
  every local-heap design pays. If a benchmark shows it, step 6 reduces
  it.
