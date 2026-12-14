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

0. **Measure.** ✅ With `AJA_GC=trace`, each collection prints its mark
   and sweep times, live bytes and slots, slots used, and garbage slots
   to standard error, and a second line with the same collection number
   prints how long dropping that garbage took. The drop is timed where
   it happens, which in a compiled program is after the other workers
   go on. `examples/gc_map.aja` keeps 100,000 map entries alive while
   making 500,000 strings.

   Baseline, release build on a 15-core arm64 Mac, p95 / max in ms
   (median pause in parentheses; 4 workers where shown):

   | Workload | Workers | Collections | Mark | Sweep | Pause | Drop | Peak live |
   | --- | ---: | ---: | --- | --- | --- | --- | --- |
   | cube-game, scripted 15 s straight flight | 15 | 98 | 0.490 / 0.600 | 0.068 / 0.162 | 0.562 / 0.685 (0.262) | 0.314 / 0.383 | 3.12 MB, 2,281 slots |
   | `gc_map.aja` | 1 | 324 | 1.839 / 3.193 | 0.009 / 0.945 | 1.851 / 4.078 (0.121) | 0.612 / 1.145 | 9.53 MB, 214 slots |
   | `gc_map.aja` | 4 | 147 | 2.287 / 3.114 | 0.013 / 1.029 | 2.298 / 4.049 (0.522) | 0.669 / 1.053 | 9.53 MB, 214 slots |
   | 2,000,000 closures and boxed structs | 1 | 11,494 | 0.001 / 0.020 | 0.002 / 0.021 | 0.003 / 0.023 (0.002) | 0.002 / 0.023 | 7.0 kB, 170 slots |
   | 2,000,000 closures and boxed structs | 4 | 160 | 0.003 / 0.007 | 0.071 / 0.173 | 0.073 / 0.180 (0.059) | 0.169 / 0.192 | 7.0 kB, 170 slots |
   | eight tasks each pushing 250,000 list elements | 1 | 154 | 4.643 / 6.789 | 0.201 / 0.589 | 4.839 / 7.367 (0.057) | 3.299 / 6.400 | 61.3 MB, 201 slots |
   | eight tasks each pushing 250,000 list elements | 4 | 88 | 3.631 / 4.059 | 0.178 / 0.245 | 3.777 / 4.222 (0.917) | 4.898 / 5.744 | 32.8 MB, 201 slots |

   The cube-game run flew straight forward for 15 s (W held, flight on,
   hidden window) at the default render distance 14, 240 FPS cap. Its
   pauses are now under a millisecond: the chunk meshes are untraced
   packed buffers, and what remains is marking 2,281 live slots and
   sweeping up to 20,480 slots. The large map and task lists show what
   step 1 targets: with only 214 and 201 live slots, pause time is almost
   all mark, retracing the map and list nodes through `seen_nodes` on
   every collection. Sweeping those collections still scans up to
   187,950 slots in the map case and 95,907 in the list case, and dropping
   the garbage can cost as much as sweeping or more (it is off the stop
   in the compiled runtime, but not always off the worker's next
   allocation).
1. **Make the current collection cheaper**, ✅ without changing what it
   is:
   - *Nodes carry a mark.* ✅ List, map, and sorted-map nodes (and a
     list's tail) carry an `AtomicU32` mark. Visiting a node swaps in
     the cycle number and reads its old value, so it is one atomic
     operation rather than a `HashSet` insert. `reaches_cell` uses a
     separate mark number too.
   - *Marks by cycle number*, as OCaml's colour rotation: ✅ A slot
     holds the cycle that marked it, and the mark phase does not clear
     marks at the end. A slot reserved by a view for a new object has a
     sentinel mark, so a lazy sweep never touches one as it is filled.
   - *Lazy sweeping.* ✅ A view sweeps up to 1,024 slots when it takes
     a batch of free ones, continuing a ring cursor around the table
     rather than resetting it at every collection. It collects the
     garbage it finds under the slot lock and, as m-n.md wants, drops
     it after releasing the lock on its own thread. The stop is now
     only the mark; a new collection starts a new mark cycle, and
     garbage behind the cursor waits until the cursor wraps to it.
   - *Parallel marking* across the stopped workers, each with its own
     mark stack and stealing from the others. ✅ The collecting worker
     publishes a mark job; any worker stopped at a safepoint joins it,
     and a busy marker spills half its stack to a shared work queue
     when idle workers are waiting. The mark ends when every marker has
     an empty stack and the queue is empty; marks and live totals are
     atomic.

   With `AJA_GC=trace`, the collection line now reports the mark alone
   (with `sweep 0.000 ms`), and each lazy sweep prints its own line with
   its sweep and drop times, garbage objects, and slots swept.

   After step 1, same workloads and release build, p95 / max in ms
   (medians omitted except as noted; cube-game best of three runs):

   | Workload | Workers | Colls | Mark p95 / max | Lazy sweep p95 / max | Drop p95 / max | Peak live |
   | --- | ---: | ---: | --- | --- | --- | --- |
   | cube-game, 15 s flight | 15 | 97 | 0.583 / 0.689 | 0.007 / 0.053 | 0.059 / 0.141 | 3.18 MB, 2,238 slots |
   | `gc_map.aja` | 1 | 324 | 0.843 / 1.759 | 0.002 / 0.077 | 0.062 / 0.349 | 9.53 MB, 214 slots |
   | `gc_map.aja` | 4 | 147 | 1.023 / 2.317 | 0.002 / 0.084 | 0.085 / 0.795 | 9.53 MB, 214 slots |
   | 2,000,000 closures and boxed structs | 1 | 11,494 | 0.001 / 0.014 | 0.001 / 0.034 | 0.002 / 0.018 | 7.0 kB, 170 slots |
   | 2,000,000 closures and boxed structs | 4 | 160 | 0.004 / 0.009 | 0.001 / 0.048 | 0.002 / 0.020 | 7.0 kB, 170 slots |
   | eight tasks each pushing 250,000 list elements | 1 | 154 | 3.893 / 5.297 | 0.002 / 0.067 | 0.019 / 0.162 | 61.3 MB, 201 slots |
   | eight tasks each pushing 250,000 list elements | 4 | 90 | 1.852 / 2.523 | 0.003 / 0.167 | 0.032 / 1.669 | 31.9 MB, 201 slots |

   The large map's mark fell from p95/max 1.839/3.193 ms to 0.843/1.759
   ms on one worker, and the list benchmark from 4.839/7.367 ms to
   3.893/5.297 ms on one worker and 3.777/4.222 ms to 1.852/2.523 ms
   on four. Dropping garbage in lazy-sweep batches took its maximum from
   6.4 ms to under 1.7 ms, and the heap reached the same peak slot count
   as before (187,904 vs 187,950 for the map; 96,000 vs 95,907 for the
   lists). Cube-game's median mark fell from 0.230 to 0.160 ms and its
   total mark time from 25.2 to 18.9 ms over the same 15 s flight; its
   p95 and max moved little (0.583/0.689 ms vs 0.490/0.600 ms before),
   because the heap is only ~2,200 live slots and waking helpers costs
   about as much as marking it. Its lazy sweeps stayed under 0.06 ms and
   drops under 0.15 ms.
2. **Generational, non-moving.** ✅
   - Each view keeps the handles it has made since the last collection:
     the young list. An old slot has an `old` bit.
   - *The barrier*: in the six writes above, if the object written is
     old and not yet remembered, set its `remembered` bit and push it to
     the remembered set. For a `Buffer`, cards of 64 values are
     remembered rather than the whole buffer. Globals are always roots,
     so setting one needs no barrier. The barriers are in
     `Heap::set_cell`, `Heap::set_upvalue`, `Heap::change_buffer` and
     `Heap::set_buffer_element`, channel sends under the channel's lock,
     and task results under the scheduler's lock.
   - *Nodes* carry the cycle they were made in, and a minor collection
     enters only nodes born since the last collection. A node made
     before then can point only at objects that existed then, all of
     which are old now, so a new version of a big list doesn't retrace
     the old nodes. Slots carry `old` and `remembered` bits beside their
     marks; each view's young list is registered with the store, and
     collections are stopped, so a view's list needs no lock to append.
   - *A minor collection* marks from the roots and the remembered
     objects and buffer cards, skips old slots and old nodes, clears
     the young lists, makes the marked young objects old, and lets the
     lazy sweep free the rest. It still stops every worker and uses the
     parallel marker from step 1.
   - *A major collection* is step 1's full mark, same as before, used
     when `old_bytes` reaches twice its value at the last major (at
     least `min_threshold`, 64 KiB, or 4 MiB with several workers).
     Minor collections run when young allocation reaches
     `min_threshold`; a collection line in `AJA_GC=trace` now ends with
     `minor` or `major`.
   - Stress mode runs a minor collection before every allocation and a
     major one every 16th collection, so a missing barrier shows up as
     a freed object, as a missing root does today.

   After step 2, same workloads and release build, p95 / max in ms
   (minor and major marks apart; cube-game from the best of three
   runs):

   | Workload | Workers | Minor / major | Minor mark | Major mark | Lazy sweep | Drop | Peak live |
   | --- | ---: | --- | --- | --- | --- | --- | --- |
   | cube-game, 15 s flight | 15 | 59 / 7 | 0.127 / 0.189 | 0.732 / 0.732 | 0.007 / 0.077 | 0.060 / 0.190 | 5.60 MB, 2,807 slots |
   | `gc_map.aja` | 1 | 9,883 / 157 | 0.004 / 0.150 | 1.650 / 2.221 | 0.002 / 0.066 | 0.035 / 0.374 | 18.7 MB, 1,858 slots |
   | `gc_map.aja` | 4 | 142 / 22 | 0.120 / 0.158 | 1.325 / 1.529 | 0.002 / 0.113 | 0.070 / 1.210 | 18.6 MB, 248 slots |
   | 2,000,000 closures and boxed structs | 1 | 10,211 / 45 | 0.001 / 0.019 | 0.002 / 0.004 | 0.002 / 0.035 | 0.002 / 0.039 | 65.6 kB, 392 slots |
   | 2,000,000 closures and boxed structs | 4 | 160 / 0 | 0.003 / 0.008 | — | 0.001 / 0.049 | 0.002 / 0.035 | 49.0 kB, 329 slots |
   | eight tasks each pushing 250,000 list elements | 1 | 18,471 / 14 | 0.001 / 0.097 | 2.591 / 2.591 | 0.003 / 0.063 | 0.021 / 0.168 | 72.7 MB, 12,538 slots |
   | eight tasks each pushing 250,000 list elements | 4 | 286 / 4 | 0.041 / 0.092 | 1.683 / 1.683 | 0.003 / 0.073 | 0.020 / 0.225 | 66.0 MB, 2,361 slots |

   Cube-game stopped re-marking its world: over the same 15 s flight
   its total mark time fell from 18.9 ms to 5.84 ms, median mark from
   0.160 to 0.070 ms, and p95 from 0.583 to 0.189 ms (the three runs'
   maximum marks were 0.279, 0.322 and 0.732 ms). The 59 minor marks
   never swept or marked the old chunks; the seven majors cost 1.8 ms
   in total. The list benchmark's total mark fell from 99.7 to 25.6 ms
   on one worker and 60.1 to 10.4 ms on four; its occasional major
   marks are the 2.6 ms and 1.7 ms maxima, while every minor stayed
   under 0.1 ms. The map's minor marks, after the map is built, stayed
   at p95 0.004 ms because the old map is not entered; building the map
   still triggered 157 majors on one worker (mark total 89.7 ms vs 61.2
   ms before), as dead old map versions stay in `old_bytes` until a
   major frees them. Peak live bytes rose for the same reason: the old
   generation keeps unreachable old objects until a major, up to about
   twice its size at the last major.
3. **Incremental major marking**, ✅ on the same barrier:
   - Slot flags are now one `AtomicU32` holding `old`, `remembered`,
     `cell-free`, and a 29-bit major colour (keeping slots at 48 bytes);
     nodes carry a matching major colour. While a major cycle is
     marking, the six writes darken the value overwritten (and, for
     safety, the value written) and objects made meanwhile are marked
     and queued. Major live bytes and slots are counted as objects are
     marked; node bytes are counted once as nodes are walked.
   - The cycle starts with a short stop that increments the major
     colour, clears the work queue and statistics, and marks the root
     handles: running and parked task registers, scheduler results and
     held handles, globals, and literals. A parked task's stack is in
     that root snapshot, and a task resumed later has its new values
     marked by the channel, result, or other write barrier that gave
     them to it.
   - Each minor collection runs a slice of the major work, sized by the
     bytes allocated since the previous collection (`allocated / 64`
     objects, clamped to 64..65,536). The cycle ends when the queue
     drains at a stop: all major-marked young are promoted, old bytes
     and slots come from the cycle's totals, the major threshold doubles,
     and lazy sweeping is back on the old generation (a slot is old and
     live while its major colour is current).
   - Minor collections go on during a major cycle. Before a minor mark,
     young slots already marked by the major cycle are added to its
     roots, and every young survivor promoted by the minor is marked
     for the major too, so its children are promoted and kept. While a
     major is active, old slots are not swept. Stress mode starts a
     major every 16th collection with a slice of 8 objects, so writes
     between allocations exercise the incremental barriers.
   - `Vm::collect_major` (the VM's explicit test collection) still
     drains a complete major cycle synchronously. The trace line ends
     with `minor` or `major`, and with `, major started` on the stop
     that begins a major cycle.

   After step 3, same workloads and release build, p95 / max in ms;
   cube-game is the best of three runs:

   | Workload | Workers | Colls (minor / major) | Mark p95 / max | Peak live |
   | --- | ---: | --- | --- | --- |
   | cube-game, 15 s flight | 15 | 66 (62 / 4) | 0.371 / 0.487 | 11.4 MB, 6,973 slots |
   | `gc_map.aja` | 1 | 10,040 (9,883 / 157) | 0.003 / 1.283 | 18.7 MB, 1,858 slots |
   | `gc_map.aja` | 4 | 164 (142 / 22) | 0.671 / 1.299 | 18.6 MB, 248 slots |
   | 2,000,000 closures and boxed structs | 1 | 10,256 (10,211 / 45) | 0.000 / 0.012 | 65.6 kB, 392 slots |
   | 2,000,000 closures and boxed structs | 4 | 160 (160 / 0) | 0.001 / 0.004 | 49.0 kB, 329 slots |
   | eight tasks each pushing 250,000 list elements | 1 | 18,485 (18,471 / 14) | 0.001 / 2.164 | 72.7 MB, 12,538 slots |
   | eight tasks each pushing 250,000 list elements | 4 | 290 (285 / 5) | 0.038 / 2.274 | 40.0 MB, 1,239 slots |

   Cube-game's median mark stayed 0.064 ms (0.070 before) and total
   mark time 6.0 ms (5.8 before), while its worst mark fell from 0.732
   to 0.487 ms; the four major stops now make up its p95 tail, so p95
   rose from 0.189 to 0.371 ms. The map's worst mark fell from 2.221 to
   1.283 ms and its total mark from 89.7 to 61.0 ms, and its peak used
   slots fell from 66,560 to 3,328 because old slots are swept by major
   colour between majors. The list benchmark's worst mark fell from
   2.591 to 2.164 ms on one worker; on four workers it rose from 1.683
   to 2.274 ms from the root snapshot and slice work. Lazy sweep and
   drop maxima stayed small (at most 0.1 ms sweep and 1.3 ms drop, the
   latter on the list benchmark).
4. **Task heaps** (m-n.md step 4), ✅ but for nodes becoming heap
   objects, which is left for its own step (see below):
   - *A `TaskHeap` per task*, kept in its fiber: its young list, its
     remembered set and buffer cards, and the cycle of its last minor
     collection, for nodes. A worker's view of the heap allocates into the
     heap of the task it runs, and into an old-only heap of its own outside
     a task (the literals and globals as the program loads). The VM, on
     one thread, keeps one young heap for every task, as before.
   - *Ownership*: a young slot holds its task heap's tag where the mark
     cycle used to be (minor marks are a slot flag now), so a stale handle
     in a young list, to a slot since promoted, freed, and used again by
     another task, is skipped. The lazy sweep frees only old slots; young
     garbage is freed by its own task.
   - *A minor collection runs on the task alone*, with no lock and no
     stop: it marks from the task's registers (and, until the first
     `spawn`, the globals), its remembered set, and during a major cycle
     the young objects that cycle marked; promotes what it marked; and
     frees the rest there and then, giving the slots to its worker's view.
     A task that finishes runs one with its result as the only root, so
     its whole heap but the result is freed at once.
   - *Promotion keeps the invariant* that nothing outside a task's heap
     points into it: the closure given to `spawn` and a value sent on a
     channel are walked and made old (the walk stops at old objects and at
     nodes born before the task's last minor collection), a task's result
     is promoted as it finishes, and the globals the first time a task is
     spawned. Scopes, tasks, and channels are made old from the start. So
     channel and result writes need only darken for the major cycle, and
     the remembered set holds only a task's own cells and buffers. With
     one young heap (the VM) channels are still remembered.
   - *Major work stops every worker*, as in step 3, but nothing else does:
     the stop that starts a cycle marks the roots and 64 objects; later
     stops, one per `min_threshold` bytes made, mark `allocated / 64`
     objects; the cycle ends at the stop that finds no work left.
     Objects made during a cycle are no longer marked as they are made: a
     young object stays out of the lazy sweep's reach, and is marked as it
     is promoted. `Vm::collect_major` starts a fresh cycle and drains it,
     leaving the remembered set out, so that a full collection keeps
     nothing a dead old object wrote.
   - *A view looks at whether major work is due* only as it counts what it
     made (every 16 KiB), not at each allocation, since every minor
     collection writes the old generation's size.
   - *The young budget* is 256 KiB per task. At 64 KiB each minor was
     shorter, but building the large map promoted each version of its
     spine, and every workload ran slower than at 256 KiB; at 1 MiB and
     4 MiB minor pauses passed 1 and 5 ms for little more throughput.
   - `AJA_GC=trace` prints a line per minor collection (mark, sweep, and
     drop times, what it promoted, the garbage it freed), one per stop for
     major work (`start`, `slice`, `end`, or `start and end`, its time, and
     the old generation's size), and one per lazy sweep.

   Measured on a different machine from the steps above (Windows x64), so
   against step 3 built on the same machine; release builds, wall time
   best of three, p95 / max in ms. Under step 3 every collection stops
   every worker; under step 4 only major work does, and a minor
   collection pauses only its own task.

   | Workload | Workers | Wall, step 3 → 4 | Step 3: stops p95 / max | Step 4: minor p95 / max | Step 4: major stops p95 / max |
   | --- | ---: | --- | --- | --- | --- |
   | `gc_map.aja` | 1 | 1.42 → 0.84 s | 0.010 / 3.8–4.2 | 0.196 / 0.33–0.64 | 2.4 / 3.4–3.6 |
   | `gc_map.aja` | 4 | 0.80 → 0.88 s | 1.8 / 3.5–5.0 | 0.197 / 0.45–0.62 | 4.1 / 4.4–5.6 |
   | 2,000,000 closures and boxed structs | 1 | 1.62 → 0.76 s | 0.001 / 0.03–0.45 | 0.15 / 0.55–0.77 | 0.009 (10 stops) |
   | 2,000,000 closures and boxed structs | 4 | 1.30 → 0.69 s | 0.005 / 0.02 | 0.14 / 0.29–0.73 | none |
   | eight tasks each pushing 250,000 list elements | 1 | 2.53 → 1.24 s | 0.002 / 9.6–11.2 | 0.07 / 0.50–0.79 | 6.0 / 10.4–11.1 |
   | eight tasks each pushing 250,000 list elements | 4 | 0.66 → 0.49 s | 0.07 / 3.7–7.5 | 0.08 / 0.50–0.59 | 5.4 / 5.2–5.6 |

   Every workload but the map on four workers ran faster: the eight list
   tasks 26% faster on four workers and twice as fast on one, as each task
   now collects and frees its own garbage on its own thread rather than
   one worker freeing everyone's. (The map is one task, which step 3 gave
   a 4 MiB young generation on several workers.) Minor collections never
   stop another worker, and stay under 0.8 ms. The long stops left are
   major slices that scan a whole list or map in one step, because its
   nodes are outside the table, `visit_major` walks them all as part of
   the object that holds them: a 250,000-element list costs 5–11 ms
   however small the slice. Step 3 had the same maxima from the same
   cause. Making nodes heap objects (below) splits that work like any
   other. Cube-game wasn't measured here: its scripted flight needs the
   Mac it was measured on.
4b. **Nodes become heap objects**, the rest of m-n.md step 4: list, map,
   and sorted-map nodes move from `Arc`s outside the table into slots, so
   that a major slice scans a node at a time, promotion and minor marking
   see one kind of object, and the atomic counts go.
5. **Concurrent major marking** (m-n.md step 5): the slices of step 3
   run on any idle worker, with the barrier made safe for a marker on
   another thread, and handshakes instead of the two short stops.

Steps 1 and 2 are independent of M:N and pay off on one worker; step 2
is where cube-game should stop re-marking its world. Step 3 matters once
a program's long-lived heap is large enough that a full mark is a
dropped frame, which step 0 will tell us.

## Open questions

- **How big the young generation is.** Step 4 settled on a fixed 256 KiB
  per task, which bounds the minor pause. Whether a task that keeps
  promoting a lot should get a bigger one (OCaml's is 256k words) is
  still open.
- **Whether lazy sweeping hurts locality.** Sweeping a run when taking
  slots reuses recently freed slots first, which today's sorted `taken`
  list also tries to do. Measure.
- **Prefetching while marking.** Every `Gc` is an index, so the slot to
  prefetch is known as soon as a handle is pushed. Cheap to try once
  step 0 can show the effect.
