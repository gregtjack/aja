# Sunvale

A small first-person voxel sandbox written in Aja. Terrain, trees, clouds and
the block palette use geometry and solid colors. No texture files are needed.

With Raylib installed, run from the root of the Aja repository:

```sh
cargo run --release -p aja -- run -lraylib cube-game/main.aja
```

This builds the local compiler, including `std::math` and `Receiver.try_recv()`.
With an up-to-date Aja installation, `aja run -lraylib cube-game/main.aja`
also works.

| Input | Action |
| --- | --- |
| Mouse / WASD | Look / move |
| Space | Jump, or rise in flight |
| F | Toggle flight |
| G | Toggle the FPS graph below the counter |
| Left Shift | Descend in flight |
| Hold Left Ctrl | Fly 3× faster (24 blocks/second), including ascent and descent |
| Left / right mouse | Remove / place a block |
| 1–7 or scroll wheel | Select grass, clay, rock, sand, wood, pine or gold foliage |
| Esc | Pause: frees the cursor and opens a menu to resume or quit |

Aim at a block within eight units. The outline marks the target; placing adds
a block against the face you're pointing at. The bottom layer is permanent.
Edits survive unloading and revisiting a chunk, and last until you quit.

The top-right counter measures completed frames over roughly 0.2 seconds.
The graph shows the last 50 samples (about 10 seconds), newest on the right.
The top line marks 120 FPS; bars below 60 FPS turn amber.
The game uses a single 120 Hz deadline just before `EndDrawing`, with VSync
off. Rendering and chunk uploads use the frame budget before the timer waits.

## Terrain streaming

Walk or fly in any horizontal direction. `world.aja` generates 8 × 16 × 8
chunks from world coordinates. A one-block border samples neighboring terrain
and tree crowns so face culling and ambient occlusion agree across seams.
Each column packs 16 block IDs into one integer to reduce garbage collection
pauses. Only edited cells need to be remembered once a chunk leaves the active area.

`stream.aja` keeps a 21 × 21 window centered on the player's chunk. Adjust
`RADIUS` (currently 10) to trade draw distance for memory and rendering cost.
Only the nearest 5 × 5 chunks are required before play starts.

A scoped Aja task generates terrain and prepares triangles, including ambient
occlusion. Programs using C bindings run on one OS thread, so the frame timer
yields to the generator during the wait for the next frame. The render task
polls `try_recv()` and uploads at most one finished mesh per frame. Edits
take priority over new terrain, and stale results are discarded. Distant
meshes fade into the sky and their GPU resources are released on eviction.

`mesh.aja` uploads only exposed faces and bakes ambient occlusion into vertex
colors. Edits refresh affected chunks, including diagonal neighbors.
`player.aja` handles movement, collisions and grid ray traversal. `main.aja`
connects those pieces to Raylib and draws the HUD.

Run terrain and edit persistence tests without a graphical session:

```sh
target/release/aja test cube-game/world_test.aja
```
