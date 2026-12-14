# Game development roadmap

Use `cube-game` as a workload. Compare allocation counts and p95/p99 frame
times during the same flight, with the same render distance and frame cap.

1. **Unboxed values (done).** VM and AOT store a struct in one register
   when its fields fit in 192 bits. The compiler packs structs whose field
   types are known: narrow ints and bools take only their bits, and nested
   packed structs keep theirs together. Field reads compile to direct bit
   extraction, and compiled code builds packed structs without runtime calls.
   C struct arguments and results use the same layouts. On a vertex-and-color
   loop, compiled code is 2.2× faster with 4.5× fewer GC cycles.
2. **Contiguous storage (done).** `Buffer<T>` grows and changes in place,
   keeping ints, floats and packed structs unboxed. A buffer is task-local,
   like a `var`; spawning or sending one is an error. `freeze()` moves its
   storage into an immutable `Array<T>` in O(1), for handoff to other tasks.
   `Array<T>` arguments reach C as C arrays, and `raylib::MeshFromArrays`
   copies each vertex attribute to the GPU in one call. cube-game's mesher
   now fills buffers instead of growing a `List<Vertex>`, whose elements
   were each a heap object: meshing 64 chunks takes 49 ms instead of 72 ms.
   Upload time was already dominated by the driver and is unchanged.
   **Packed elements (done).** Packed structs were in fact kept as boxed
   32-byte values, which the GC walked one by one and which reached C one
   leaf at a time through the generic argument packer: retaining cube-game's
   ~840 chunk meshes caused 70–100 ms pauses every 1–4 s, and marshalling
   took ~3 ms of `MeshFromArrays`' 4.3 ms. A buffer of one packed shape now
   keeps each element as only the words its bits take (two for a
   `Vector3`, one for a `Color`), which the GC doesn't trace, and copies to
   C read each leaf straight from those bits. The C glue reads each leaf
   from a word (an `f32` from a double), so this is a flat conversion
   rather than no copy. Marshalling 27,000 `Vector3`s takes 0.15 ms instead
   of 1.85 ms (release, `foreign::tests::marshalling_a_mesh`).
3. **Task affinity (done).** In a program with C bindings, `main` is pinned
   to the process's main thread, which runs worker 0, and the tasks it
   spawns run on every worker. With every finished mesh uploaded each
   frame, cube-game loads its 841-chunk window in 1.9 s on 12 cores
   against 4.9 s on one.
   **Precise sleeps (done).** Idle workers waited for timers on a condition
   variable, whose timeout on Windows follows the 15.6 ms system tick, so a
   3 ms sleep woke 12.5 ms late. A timer thread now waits on a
   high-resolution waitable timer, woken early when a task starts to sleep:
   such a sleep wakes about 0.5 ms late, Windows' finest tick. cube-game
   paces frames with a plain `sleep_for` again, and at 240 FPS a third as
   many frames run late as with the old sleep.
4. **`f32` (done).** A value kind of its own, so it prints with its own
   shortest digits, with VM and AOT arithmetic rounded to single precision.
   Float literals take the float type they are used as. Packed structs
   give an `f32` 32 bits, buffers keep `f32`s unboxed, and C `float`s
   (scalars, struct fields and arrays) cross as `f32`. `std::raylib` now
   matches C's types, so `Vector4`, `Rectangle`, `Ray`, `BoundingBox` and
   `Camera2D` fit a register. A loop over a 4-float rectangle runs in 0.13 s
   instead of 0.28 s with no collections instead of 8,625. cube-game keeps
   world positions in `float` and converts offsets from the eye to `f32`
   for Raylib; its meshing time is unchanged, since a `Vector3` already
   packed. `Vertex` (288 bits), `RayCollision` (225) and `Camera3D` (352)
   still don't fit in 192.
5. **Operators.** Support trait-based arithmetic for vectors and matrices.
6. **GC latency.** Measure remaining pauses and evaluate incremental collection.
7. **SIMD.** Optimize numeric loops over contiguous data.
8. **Profiling.** Expose per-frame allocation, GC and timing diagnostics.
