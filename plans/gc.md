# Plan: a better collector

Roadmap item 6 of [gamedev.md](gamedev.md) ("GC latency"), and the
collector half of steps 4 and 5 of [m-n.md](m-n.md). The collector today
is a precise, non-moving, stop-the-world mark-and-sweep (`heap.rs`). This
plan says what to replace it with, in steps that each leave every test
passing, and what we take from OCaml 5, whose runtime solved the same
problems for a language much like Aja.

## What the collector does today

- **Objects** are 48-byte slots in a table reserved once (`Table`); a
  `Gc` is a slot's index. An object never moves. What it holds beyond the
  slot (a struct's fields, a string's bytes, a closure's upvalues) is a
  Rust allocation of its own.
- **List, map, and sorted-map nodes are not objects.** They are `Arc`s
  outside the table, shared between versions, and freed by their counts
  once the last object holding them is dropped.
- **A collection** stops every worker, marks from every task's registers,
  the globals, and the literals, then sweeps every slot ever used, and
  sets the next threshold to twice what survived (at least 64 KiB, or
  4 MiB with several workers).
- **Its cost** is the whole live heap to mark, plus every slot up to the
  high-water mark to sweep, plus a `HashSet` insert for every list, map,
  and sorted-map node reached (`seen_nodes`), on every collection. A game
  that keeps a large world alive re-marks all of it each time the
  short-lived per-frame garbage doubles the heap. That is what caused
  cube-game's 70–100 ms pauses before meshes moved into untraced packed
  buffers, and it will come back with the next large structure a program
  keeps.

## What Aja has that makes this easier

Both generational and incremental collection need the collector to hear
about every pointer **written into an object that already exists**: a
generational one to find old objects pointing at young ones, an
incremental one so that the program can't hide an object from a mark
that is already under way. In most languages that is a barrier on every
field store, in compiled code, everywhere.

In Aja, objects never change once made, but for a few kinds, and every
change to them already goes through the runtime:

| Write                         | Where it happens                         |
|-------------------------------|------------------------------------------|
| A `var` captured by a closure | `Heap::set_cell` (VM and `aja_rt_set_cell`) |
| A `Buffer`'s elements         | `Heap::change_buffer`, from natives      |
| A self-capturing closure      | `Heap::set_upvalue`, just after it's made |
| A task's result               | the scheduler, under its lock            |
| A channel's queued values     | `intrinsics.rs`, under the channel's lock |
| Globals                       | while the program starts (and the REPL)  |

List, map, and sorted-map nodes never change once made. So the barrier is
a few lines in six functions, and compiled code needs none at all. This
is the same position GHC is in (only `MutVar#`s and mutable arrays need
the barrier), and a better one than OCaml's, where `caml_modify` is on
every mutable field store.

Two more properties help:

- **Nothing moves, and every slot is the same size.** Fragmentation is
  limited to the payloads, which `malloc` manages, so there is no need
  for compaction. (OCaml 5 dropped compaction and had to add it back in
  5.2.)
- **Values cross between tasks only at `spawn`, `send`, and `join`**,
  which is what lets [m-n.md](m-n.md) give each task a heap of its own.
  OCaml 5 could not do that; see below.

## What OCaml 5 does

From "Retrofitting Parallelism onto OCaml" (Sivaramakrishnan, Dolan,
White, Jaffer, Kelly, Sahoo, Parimala, Dhiman, Madhavapeddy, ICFP 2020)
and the runtime's `major_gc.c` / `minor_gc.c`:

- **A minor heap per domain** (per OS thread): bump allocation, collected
  by copying survivors into the major heap. Every minor collection stops
  **every** domain, and they collect their minor heaps in parallel.
- **They tried the alternative first**: minor heaps collected
  independently, each domain on its own. That needs a read barrier,
  because a domain may read a pointer into another domain's minor heap,
  and the barrier broke C stubs that read fields directly. They kept the
  stop-the-world minor collection for compatibility, not because it was
  faster.
- **A shared major heap, marked and swept concurrently** with the
  program, non-moving, in size-segregated pools that each domain
  allocates from. Each domain does marking and sweeping work in
  **slices** whose size is set by how much it has allocated, so the
  collector keeps pace without a dedicated thread.
- **Snapshot-at-the-beginning (Yuasa) marking**: `caml_modify` darkens
  the value a write overwrites, objects made during marking start out
  marked, and roots are marked when the cycle starts. Only the start of
  a cycle and its end are short stops for every domain.
- **No unmarking pass.** Marked and unmarked swap meanings at each cycle
  (OCaml rotates its colour bits), so the sweep only has to look for
  "garbage", and sweeping is lazy, done by allocating domains.
- **Fibers' stacks are scanned when their continuation is marked**, and
  a continuation that is resumed during marking is darkened first. A
  suspended fiber costs nothing at the start of a cycle. Aja's parked
  tasks are exactly this case.
- **Mark-stack prefetching** (5.1): marking issues prefetches for the
  next objects on the stack, which hides much of the cache-miss latency
  that dominates marking.

## What we take, and what we leave

**Take:**

- *Generational collection*, but non-moving. With handles there is no
  need to copy a survivor to promote it: a young object becomes old by
  having its slot leave the young list. This is "sticky mark bits"
  (Demers, Weiser, Hayes, Boehm, Bobrow, Shenker, POPL 1990), which suits
  a table of slots that never move. A minor collection marks from the
  roots and the remembered set, stops at any old object, and sweeps only
  the young list, so it costs what survived plus the roots, not the
  heap.
- *Incremental, then concurrent, snapshot marking with lazy sweeping*,
  from OCaml 5's major heap, with its pacing by allocation, its colour
  rotation, and its handling of fibers for parked tasks.
- *Parallel marking in the stops that remain.* Every other worker is
  stopped anyway; OCaml 5 has them all work on the stop's collection.

**Leave:**

- *OCaml 5's stop-the-world minor collection.* It was a compromise for
  C compatibility. Aja's promotion at `spawn`, `send`, and `join` gives
  the invariant OCaml couldn't have: nothing outside a task's heap points
  into it. With that, each task's young objects can be collected by the
  task alone, with no read barrier, which is step 4 of
  [m-n.md](m-n.md). The generational collector below is the stepping
  stone to it: same barrier, same minor collection, a smaller scope.
- *Copying nurseries*, for now. They give bump allocation and free
  compaction of the young, but need forwarding, which handles don't
  have. Revisit with m-n.md's "handles or pointers" question.
- *Reference counting with a backup tracer* (LXR, Zhao, Blackburn,
  McKinley, PLDI 2022). Fast, but settled against in DESIGN.md, and the
  `Arc` counts on nodes are already the part M:N wants to remove.

## Steps

0. **Measure.** Count and time each collection's mark, sweep, and
   drop, and the live bytes and slots, behind `AJA_GC=trace` (and later
   a `std` function, for roadmap item 8). Record pauses for cube-game
   flying the same path, the allocation benchmarks in m-n.md, and an
   example that keeps a large map alive while making garbage. Every
   later step reports against these.
1. **Make the current collection cheaper**, without changing what it
   is:
   - *Nodes carry a mark.* Replace `seen_nodes` with a mark word in each
     node (the cycle's number, an `AtomicU32`), so visiting a node is a
     compare and a store, not a hash.
   - *Marks by cycle number*, as OCaml's colour rotation: a slot is
     marked if its mark equals the current cycle, so nothing has to
     unmark. The sweep becomes a separate pass.
   - *Lazy sweeping.* A view sweeps a run of slots when it `take`s free
     ones, and drops the garbage it finds there, on its own thread, as
     m-n.md wants. The stop is then the mark alone. A stale register
     that points at an unswept garbage slot only keeps it one cycle
     longer, as today.
   - *Parallel marking* across the stopped workers, each with its own
     mark stack and stealing from the others.
2. **Generational, non-moving.**
   - Each view keeps the handles it has made since the last collection:
     the young list. An old slot has an `old` bit.
   - *The barrier*: in the six writes above, if the object written is
     old and not yet remembered, set its `remembered` bit and push it to
     the view's remembered set. For a large `Buffer`, remember cards of
     its elements rather than the whole.
   - *Nodes* carry the cycle they were made in. A node made before the
     last collection can point only at objects that existed then, which
     are all old now, so a minor collection doesn't enter it. Without
     this, a new version of a big list would retrace the whole list at
     every minor collection.
   - *A minor collection* marks from the roots and the remembered sets,
     skipping old objects and old nodes, sweeps the young lists, and
     makes what survived old. It still stops every worker.
   - *A major collection* is step 1's, when old bytes have doubled
     since the last one.
   - Stress mode runs a minor collection before every allocation and a
     major one every so many, so a missing barrier shows up as a freed
     object, as a missing root does today.
3. **Incremental major marking**, on the same barrier:
   - While a major cycle is marking, each of the six writes darkens the
     value it overwrites (the snapshot), and objects made meanwhile
     start out marked.
   - The cycle starts with a short stop in which running tasks mark
     their registers, the globals, and the literals. A parked task's
     registers are marked by whoever reaches it, or by its worker before
     it runs again, as OCaml does for fibers.
   - Each worker marks a slice at each minor collection, sized by what
     it allocated, and the cycle ends with a short stop to drain the
     mark stacks. Sweeping is already lazy from step 1.
   - Minor collections go on during a major cycle; what they promote is
     marked.
4. **Task heaps** (m-n.md step 4): the young list of step 2 becomes per
   task, the minor collection runs on the task alone, and promotion at
   `spawn`, `send`, and `join` replaces the barrier's remembered set for
   anything that crosses. Nodes become heap objects here.
5. **Concurrent major marking** (m-n.md step 5): the slices of step 3
   run on any idle worker, with the barrier made safe for a marker on
   another thread, and handshakes instead of the two short stops.

Steps 1 and 2 are independent of M:N and pay off on one worker; step 2
is where cube-game should stop re-marking its world. Step 3 matters once
a program's long-lived heap is large enough that a full mark is a
dropped frame, which step 0 will tell us.

## Open questions

- **How big the young generation is.** A fixed size per view (OCaml's
  256k words) or a fraction of the old generation? A fixed size bounds
  the minor pause, which is what a game wants.
- **Whether lazy sweeping hurts locality.** Sweeping a run when taking
  slots reuses recently freed slots first, which today's sorted `taken`
  list also tries to do. Measure.
- **Prefetching while marking.** Every `Gc` is an index, so the slot to
  prefetch is known as soon as a handle is pushed. Cheap to try once
  step 0 can show the effect.
