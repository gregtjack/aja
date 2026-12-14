# Game development roadmap

Use `cube-game` as a workload. Compare allocation counts and p95/p99 frame
times during the same flight, with the same render distance and frame cap.

1. **Unboxed values (in progress).** VM and AOT store structs with 1–3
   integer, float or bool fields in a single register. Next: specialize known
   layouts at compile time, then support packed and nested layouts.
2. **Contiguous storage.** Add typed mutable arrays and growable buffers with
   task-local mutation, immutable handoff and bulk mesh upload.
3. **Task affinity.** Keep graphics calls on the main thread while compute
   tasks run on other cores.
4. **`f32`.** Add single-precision arithmetic, storage and C interop.
5. **Operators.** Support trait-based arithmetic for vectors and matrices.
6. **GC latency.** Measure remaining pauses and evaluate incremental collection.
7. **SIMD.** Optimize numeric loops over contiguous data.
8. **Profiling.** Expose per-frame allocation, GC and timing diagnostics.
