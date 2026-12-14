# Game development roadmap

Use `cube-game` as a workload. Compare allocation counts and p95/p99 frame
times during the same flight, with the same render distance and frame cap.

1. **Unboxed values (done).** VM and AOT store a struct in one register
   when its fields fit in 192 bits. The compiler packs structs whose field
   types are known: narrow ints and bools take only their bits, and nested
   packed structs keep theirs together. Field reads compile to direct bit
   extraction, and compiled code builds packed structs without runtime calls.
   C struct arguments and results use the same layouts. On a vertex-and-color
   loop, compiled code is 2.2× faster with 4.5× fewer GC cycles. Raylib's
   `Vertex`, `Ray` and `Camera3D` stay boxed until `f32` (item 4) halves
   their floats.
2. **Contiguous storage (done).** `Buffer<T>` grows and changes in place,
   keeping ints, floats and packed structs unboxed. A buffer is task-local,
   like a `var`; spawning or sending one is an error. `freeze()` moves its
   storage into an immutable `Array<T>` in O(1), for handoff to other tasks.
   `Array<T>` arguments reach C as C arrays, and `raylib::MeshFromArrays`
   copies each vertex attribute to the GPU in one call. cube-game's mesher
   now fills buffers instead of growing a `List<Vertex>`, whose elements
   were each a heap object: meshing 64 chunks takes 49 ms instead of 72 ms.
   Upload time was already dominated by the driver and is unchanged.
3. **Task affinity.** Keep graphics calls on the main thread while compute
   tasks run on other cores.
4. **`f32`.** Add single-precision arithmetic, storage and C interop.
5. **Operators.** Support trait-based arithmetic for vectors and matrices.
6. **GC latency.** Measure remaining pauses and evaluate incremental collection.
7. **SIMD.** Optimize numeric loops over contiguous data.
8. **Profiling.** Expose per-frame allocation, GC and timing diagnostics.
