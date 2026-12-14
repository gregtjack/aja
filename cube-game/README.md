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
| G | Cycle the FPS counter: off, FPS, FPS + graph (also in Settings) |
| Left Shift | Descend in flight |
| Hold Left Ctrl | Fly 3× faster, including ascent and descent |
| Left / right mouse | Remove / place a block |
| 1–7 or scroll wheel | Select grass, clay, rock, sand, wood, pine or gold foliage |
| Esc | Pause: frees the cursor and opens a menu to resume, change settings or quit |

Aim at a block within eight units. The outline marks the target; placing adds
a block against the face you're pointing at. The bottom layer is permanent.
Edits survive unloading and revisiting a chunk, and last until you quit.

The top-right counter, set under **FPS counter**, measures completed frames over roughly 0.2 seconds.
The graph shows the last 50 samples (about 10 seconds), newest on the right.
The top line marks the target frame rate; bars below half of it turn amber.
Under the graph, `drawn / loaded` counts the chunks drawn this frame after culling.
The game uses a single deadline at the Max FPS setting just before `EndDrawing`, with VSync
off. Rendering and chunk uploads use the frame budget before the timer waits.

## Settings

Pause with Esc and choose **Settings**. Changes apply immediately and last
until you quit; Esc or **Back** returns to the pause menu.

| Setting | Options | Default |
| --- | --- | --- |
| Time | Step the clock by whole hours | 08:00 |
| Render distance | 4–20 chunks around yours | 14 |
| Max FPS | 30, 60, 120, 144, 240, 360, 500 | 240 |
| Fog | On / Off | On |
| Flight speed | 4–32 blocks/second (Left Ctrl triples it) | 8 |
| Wireframe | On / Off: draw chunk meshes as triangle edges, for debugging | Off |
| FPS counter | Off, FPS, FPS + graph | FPS |

Lowering the render distance unloads the outer chunks at once; raising it
streams the new chunks in nearest first. With fog off, distant chunks keep
their full color and the edge of the loaded area is visible. Wireframe shows
the faces each chunk uploads and, with the FPS graph on, what culling skips.

## Day and night

A full day takes 20 real minutes: day runs from 06:00 to 18:00 and night
from 18:00 to 06:00, ten minutes each. Sunrise and sunset blend over the
game hour either side of 06:00 and 18:00, about 50 seconds each. The sky,
the fog it fades into and the terrain and clouds all follow the clock. The
sun crosses from east to west, the moon follows the opposite path, and the
block outline turns pale at night so it stays visible. The clock stops while
the game is paused, and **Time** in Settings sets it. `sky.aja` holds the
clock and colors. The sky's color depends on the height of the view direction,
not the position on screen, so the horizon glow stays on the horizon when you
look up or down. A large cube around the camera draws the background, and the
terrain's fog uses the same color function, so distant chunks fade into the
sky directly behind them. Both shaders get their colors from
uniforms each frame.

## Terrain streaming

Walk or fly in any horizontal direction. `world.aja` generates 8 × 16 × 8
chunks from world coordinates. A one-block border samples neighboring terrain
and tree crowns so face culling and ambient occlusion agree across seams.
Each column packs 16 block IDs into one integer to reduce garbage collection
pauses. Only edited cells need to be remembered once a chunk leaves the active area.

`stream.aja` keeps a window of chunks centered on the player's chunk: 29 × 29 at
the default render distance of 14. Lower it to trade draw distance for memory
and rendering cost.
Missing chunks load in order of distance from the player: to the nearest point
of each chunk, so the loaded area grows as a circle that matches the fog line
rather than as a square. The queue is re-sorted whenever the player enters
another chunk. Only the nearest 25 chunks are required before play starts.

A scoped Aja task generates terrain and prepares triangles, including ambient
occlusion. Programs using C bindings run on one OS thread, so the frame timer
yields to the generator during the wait for the next frame. The render task
polls `try_recv()` and uploads at most one finished mesh per frame. Edits
take priority over new terrain, and stale results are discarded. Distant
meshes fade into the sky and their GPU resources are released on eviction.

Each frame `stream::draw` skips chunks that the fog hides completely and
chunks whose bounding box lies wholly outside the view. `frustum.aja` builds
the four side planes and the near plane through the eye, so the boxes are
tested in the same player-relative coordinates the models are drawn in.

`mesh.aja` uploads only exposed faces and bakes ambient occlusion into vertex
colors. Edits refresh affected chunks, including diagonal neighbors.
`player.aja` handles movement, collisions and grid ray traversal. `main.aja`
connects those pieces to Raylib and draws the HUD.

Run terrain and edit persistence tests without a graphical session:

```sh
target/release/aja test cube-game/world_test.aja
target/release/aja test cube-game/frustum_test.aja
target/release/aja test cube-game/sky_test.aja
```
