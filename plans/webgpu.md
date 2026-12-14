# Plan: a WebGPU spike for cube-game

Draw cube-game's terrain through WebGPU instead of Raylib, using
[wgpu-native](https://github.com/gfx-rs/wgpu-native) (`brew install
wgpu-native`) for the GPU and [GLFW](https://www.glfw.org) (`brew install
glfw`) for the window. The spike answers one question: can Aja's C
bindings carry a demanding, modern graphics API through a thin C adapter,
with no compiler changes? It is not a port of the game.

Aja builds native programs, so this changes the graphics API, not where
the game runs: on macOS, wgpu draws through Metal. Running in a browser
would need a WebAssembly target, which this plan doesn't cover.

## Decisions

| Question | Decision |
|---|---|
| Implementation | **wgpu-native, not Dawn.** Both implement the same `webgpu.h`, but wgpu-native ships prebuilt libraries through Homebrew, and Dawn has to be built from source. Use only standard `webgpu.h` functions, plus `wgpuDevicePoll` from `wgpu.h` where the standard has no blocking wait, so that switching to Dawn later means replacing a few lines. |
| The C boundary | **A C adapter that owns every GPU object, like `aja_raylib.h`.** `webgpu.h` relies on callbacks, nested descriptor pointers, and chained structs, none of which Aja's bindings express. `aja_wgpu.h` keeps objects in a slot table and hands Aja `u64` keys, makes the async adapter and device requests blocking, and records errors for Aja to check. Aja sees only numbers, `bool`, `str`, structs of numbers, and `Array<T>`. |
| Window and input | **GLFW, called from the adapter.** WebGPU draws into a window but doesn't make one. The adapter makes the window and its surface. The spike needs only "should close" and the window's size. Input comes later. |
| Raylib | **Not linked, if possible.** Homebrew's Raylib builds GLFW in, which could clash with `libglfw`. `mesh.aja` imports `std::raylib` for `Color`, `Vector3`, `rgb`, and `ColorBrightness`. The spike's first task is to find out whether a program can import `std::raylib` without linking it. If it can't, move those helpers into a `cube-game/color.aja` written in Aja, so the mesher no longer depends on Raylib. |
| Vertex data | **`Array<T>`, uploaded with `wgpuQueueWriteBuffer`.** `Geometry::triangles` already returns a `Geometry` of arrays. The bridge copies each element into the C struct field by field. `std::raylib`'s `Vector3` and `Color` are `f32`s and `u8`s, as WebGPU's vertex formats `float32x3` and `unorm8x4` expect. Positions and colors go in separate vertex buffers, and normals are left out because the fog shader doesn't use them. |
| Camera | **Matrices computed in Aja.** Perspective × look-at, worked out in `float` and stored in a `Mat4` struct of 16 `f32`s, which is WGSL's `mat4x4<f32>`, passed by value to the adapter each frame. The bindings already allow this (fewer than 4096 scalar fields). |
| Shader | **WGSL, ported from `stream::fog`.** The same haze and sky gradient, with uniforms for `mvp`, the chunk's offset, and `horizon` in one uniform buffer. |
| Where it lives | **`cube-game/webgpu/`:** `main.aja` and `aja_wgpu.h`, reusing `../world.aja` and `../mesh.aja`. The Raylib game is untouched. |

## The adapter's interface

A first cut. Keys are `u64`, and 0 means failure.

```rust
extern "aja_wgpu.h" fn aw_open(width: i32, height: i32, title: str) -> bool;
extern "aja_wgpu.h" fn aw_should_close() -> bool;
extern "aja_wgpu.h" fn aw_size() -> Size;                 // framebuffer pixels
extern "aja_wgpu.h" fn aw_pipeline(wgsl: str) -> u64;      // 0 if WGSL fails to compile
extern "aja_wgpu.h" fn aw_mesh(n: int, positions: Array<Vector3>, colors: Array<Color>) -> u64;
extern "aja_wgpu.h" fn aw_begin(clear: Color) -> bool;     // false: skip this frame (minimized, surface lost)
extern "aja_wgpu.h" fn aw_draw(pipeline: u64, mesh: u64, u: Uniforms);
extern "aja_wgpu.h" fn aw_end();                           // submit and present
extern "aja_wgpu.h" fn aw_drop(key: u64);
extern "aja_wgpu.h" fn aw_errors() -> int;                 // validation errors so far; messages go to stderr
extern "aja_wgpu.h" fn aw_close();
```

Inside the adapter:

- `aw_open` initializes GLFW with `GLFW_NO_API`, creates the window, and
  then creates the instance, the surface, the adapter, the device (waiting
  on its callbacks), and the depth texture. On macOS the surface needs a
  `CAMetalLayer` on the window's content view. First check whether GLFW 3.5
  can create the WebGPU surface itself. If it can't, set the layer up with
  `objc_msgSend` from plain C, since the bridge is compiled as C, not
  Objective-C.
- `aw_begin` reconfigures the surface and the depth texture when the
  framebuffer size changes, gets the next surface texture, and opens a
  render pass that clears color and depth.
- `aw_draw` writes the uniforms into a ring of uniform buffers (one slot per
  draw in the frame, grown as needed), binds the pipeline and the mesh's
  buffers, and draws.
- The uncaptured-error callback counts errors and prints them, so Aja can
  check `aw_errors() == 0`.

## Tasks

1. **Toolchain.** Install wgpu-native and GLFW. Confirm that `aja run -I
   ... -lwgpu_native -lglfw` compiles a bridge against `webgpu.h` and
   `GLFW/glfw3.h` and links. Settle the Raylib question from the
   decisions table.
2. **A window and a clear color.** `aw_open`, `aw_begin`, `aw_end`, and
   `aw_close`, with resizing. This shows the surface, the device, and the
   frame loop work.
3. **One triangle.** A hard-coded WGSL pipeline and a three-vertex
   `aw_mesh`. This shows that `Array<Vector3>` and `Array<Color>` reach the
   GPU with the right layout.
4. **Terrain.** Generate a 3×3 block of chunks with `world::terrain` and
   `Geometry::triangles`, upload each one, and draw them with the fog shader
   from a camera orbiting the center, with a depth test.
5. **Wrap-up.** Write up what was easy, what needed adapter tricks, and
   anything the bindings should gain, such as a flag for macOS frameworks
   or callbacks.

## Done when

- `aja run -lwgpu_native -lglfw cube-game/webgpu/main.aja` opens a
  resizable window showing nine chunks with fog, orbiting, at the display's
  frame rate, and exits cleanly when closed.
- `aw_errors()` is 0 at exit: no validation errors.
- `aja build` makes a native executable that does the same.
- The compiler is unchanged. Anything the spike needed from Aja is listed
  as a follow-up.
- Frame time at the same view is compared with the Raylib build, for
  information only.

## Out of scope

Input and the moving player camera, chunk streaming, the 2D overlay (text,
the pause menu, the crosshair), Dawn, and other platforms. These are the
later milestones, in this order: input and camera, then streaming, then a
2D layer with a font atlas, then Dawn.

## Risks

- **The surface on macOS.** Creating a `CAMetalLayer` from C through the
  Objective-C runtime works, but it is fiddly. If QuartzCore isn't loaded
  through GLFW's Cocoa dependency, the link needs `-framework QuartzCore`,
  which `aja build` has no flag for yet.
- **Raylib's bundled GLFW.** See the decisions table: the fallback is a
  mesher that doesn't use Raylib.
- **`webgpu.h` changes.** The header changed shape across wgpu-native
  releases (callback info structs, string views). Pin the Homebrew version
  the spike was written against in the adapter's header comment.
