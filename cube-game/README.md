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
a block against the face you're pointing at. The bottom layer at y −16 is
permanent. Edits survive unloading and revisiting a chunk, and last until you
quit.

The top-right counter, set under **FPS counter**, measures completed frames over roughly 0.2 seconds.
An average hides the slow frames that make motion stutter, so the line under it gives the slowest
frame and the 99th percentile of the last 512 frames (about two seconds), in milliseconds.
The graph shows the slowest frame of each of the last 50 samples (about 10 seconds), newest on the
right. The lower guide is the target frame time and the upper one twice it; bars more than 1.5 times
the target turn amber.
Under the graph, `drawn / loaded` counts the chunks drawn this frame after culling.
The game uses a single deadline at the Max FPS setting just before `EndDrawing`, with VSync
off. Rendering and chunk uploads use the frame budget before the loop sleeps until the deadline
with an ordinary Aja sleep, during which its thread can build chunks too.

## Settings

Pause with Esc and choose **Settings**. Changes apply immediately and last
until you quit; Esc or **Back** returns to the pause menu.

| Setting | Options | Default |
| --- | --- | --- |
| Time | Step the clock by whole hours | 08:00 |
| Sound volume | Off, 25%, 50%, 75%, 100% | 75% |
| Render distance | 4–20 chunks around yours | 14 |
| Max FPS | 30, 60, 120, 144, 240, 360, 500 | 240 |
| Fog | On / Off | On |
| Flight speed | 4–32 blocks/second (Left Ctrl triples it) | 8 |
| Wireframe | On / Off: draw chunk meshes as triangle edges, for debugging | Off |
| Chunk boundaries | On / Off: outline drawn chunks with boxes, for debugging | Off |
| FPS counter | Off, FPS, FPS + graph | FPS |

Lowering the render distance unloads the outer chunks at once; raising it
streams the new chunks in nearest first. With fog off, distant chunks keep
their full color and the edge of the loaded area is visible. Wireframe shows
the faces each chunk uploads and, with the FPS graph on, what culling skips.
The Chunk boundaries option draws a box around each chunk drawn this frame,
spanning its full 16 × 16 × 16 cube. It shows the seams between neighboring
chunks and stacked layers, and follows the same culling.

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

## Sound

`sounds.aja` synthesizes every effect at startup, so the game needs no
audio files. Digging plays a noise burst that sounds soft for soil, sand and
foliage, woody for wood and sharp for rock; placing plays a thud pitched by
material. Footsteps follow the block underfoot about every 1.7 blocks walked
(none while flying), and falls end in a thud that grows with their speed.
Birds call by day and crickets chirp at night, at random times and from
random directions; sunrise, sunset and the pause menu are quiet. Each effect
plays at a slightly random pitch so repeats don't sound identical. Without an
audio device the game runs silently.

## Terrain streaming

Walk or fly in any horizontal direction. `world.aja` generates 16 × 16 × 16
chunks from world coordinates. Chunks stack vertically: the surface layer
covers y 0..15, and a second layer underneath covers y −16..−1, extending the
stone down a full chunk. The bottom layer at y −16 is permanent. A one-block
border on every side samples neighboring terrain and tree crowns so face
culling and ambient occlusion agree across seams, including between vertically
stacked chunks. Each column, with its top and bottom apron, packs 18 block IDs
into one integer to reduce garbage collection pauses. Only edited cells need
to be remembered once a chunk leaves the active area.

`stream.aja` keeps a window of chunks centered on the player's chunk: 29 × 29
horizontally and two layers vertically at the default render distance of 14.
Lower it to trade draw distance for memory and rendering cost.
Missing chunks load in order of distance from the player: to the nearest point
of each chunk, so the loaded area grows as a circle that matches the fog line
rather than as a square. The queue is re-sorted whenever the player enters
another chunk. Only the nearest 25 chunks are required before play starts.

Each chunk is built by a task of its own, which generates terrain and
prepares triangles, including ambient occlusion. The builds run on the
other cores and call only Raylib's pure color math, while `main`, which
makes every window and GPU call, stays on the process's main thread. The render task keeps up to four builds in flight,
polls them with `poll()`, and uploads every finished mesh each frame. A
chunk edited while it is being built waits for that build, whose result is
discarded, so two builds of one chunk never race. Edits
take priority over new terrain, and stale results are discarded. Distant
meshes fade into the sky and their GPU resources are released on eviction.

Each frame `Scene::draw` skips chunks that the fog hides completely and
chunks whose bounding box lies wholly outside the view. A box spans
only the heights its faces cover, not the full chunk. `frustum.aja` builds
the four side planes and the near plane through the eye, so the boxes are
tested in the same player-relative coordinates the models are drawn in.

`mesh.aja` uploads only exposed faces and bakes ambient occlusion into vertex
colors. Vertices carry a position and a color only, 16 bytes each: the fog
shader needs no normals or texture coordinates, so none are stored or
uploaded.
Edits refresh affected chunks, including diagonal neighbors.
`player.aja` handles movement, collisions and grid ray traversal. `main.aja`
connects those pieces to Raylib and draws the HUD.

Run terrain and edit persistence tests without a graphical session:

```sh
target/release/aja test cube-game/world_test.aja
target/release/aja test cube-game/frustum_test.aja
target/release/aja test cube-game/sky_test.aja
target/release/aja test cube-game/frametime.aja
```
