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
| Hold left / click right | Mine the target block / place the block in hand |
| 1–9 or scroll wheel | Select a hotbar slot |
| E | Open or close the inventory screen |
| Esc | Pause: frees the cursor and opens a menu to resume, save or load a world, change settings, or save and quit to the title screen |
| Mouse | Title screen: Singleplayer opens the saved-world list and Quit Game exits |

Aim at a block within eight units. The outline marks the target; placing adds
a block against the face you're pointing at. The bottom layer at y −16 is
permanent. Edits survive unloading and revisiting a chunk, and saved worlds
survive quitting (see below).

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
block outline turns pale at night so it stays visible. Nights are dark: the
terrain gets only faint moonlight, so nearby ground is hard to make out
without a lamp, and underground is dark at any hour (see below), while the sky and clouds stay bright enough to show the
skyline. The clock stops while
the game is paused, and **Time** in Settings sets it. `sky.aja` holds the
clock and colors. The sky's color depends on the height of the view direction,
not the position on screen, so the horizon glow stays on the horizon when you
look up or down. A large cube around the camera draws the background, and the
terrain's fog uses the same color function, so distant chunks fade into the
sky directly behind them. Both shaders get their colors from
uniforms each frame.

## Light and lamps

`light.aja` floods two kinds of light through the air, each from level 15
down to 0. Both lose one level per step, so they reach 14 blocks. They spread
around corners and through doorways and stop at solid blocks.

- **Sky light** is full in every cell open to the sky straight above, so it
  falls down a shaft undimmed. From there it fades sideways and downwards,
  under overhangs and tree crowns and a few blocks into a tunnel. Deep
  underground, or in a sealed room, it is dark by day as well as by night.
  The time of day sets its color and strength.
- **Lamp light** is colored. Slots 8–11 hold a warm lamp and ruby, jade and
  azure lamps. Each glows in its own color and lights its surroundings in
  gently flickering light that is the same day and night, so it lights caves
  too. Red, green and blue each start at the lamp's own level for that color
  and spread on their own, and each cell takes the brightest of each. A
  color that starts lower dies out sooner, so the warm lamp's light reddens
  with distance, and where a ruby and an azure lamp meet, walls turn purple.
  A block's `glow` in `blocks.aja` sets its three levels.

The mesher averages the light of the open cells around each vertex, as it
does for ambient occlusion, so light fades smoothly across faces. Sky light
rides in the vertex color's alpha and lamp light's three colors in its
normal, which neither the opaque terrain nor the fog shader otherwise uses,
and the shader dims each by a fifth per level. Lamplight takes over, color
by color, wherever it is brighter than sky light, so lamps barely show in
daylight and light up the night and the ground below. Where neither
reaches, only the faintest glow remains.

Most chunks have no lamp within reach. The flood leaves their lamp channels
empty, and the mesher then skips lamp light, meshing about a fifth faster.
That only happens when no lamp lights any cell of the chunk or its apron,
so faces still match a lamplit neighbor's along the seam.

Light is part of each chunk's mesh, and each chunk is built with the blocks
of the chunks next to it, so light crosses seams and layers. Blocks generated
for an unloaded neighbor are kept for that neighbor's other neighbors, until
an edit could have changed them. Any edit can change light up to 14 blocks
away, so it rebuilds every chunk that close, starting with the chunk holding
the edit. Only edits place lamps, so the sparse edit maps already record
every one, including those in unloaded chunks.

## Saving and loading

The game opens on the title screen, which has **Singleplayer** and **Quit
Game**. **Singleplayer** lists saved worlds from `saves/`: click a world to
play it, click **Delete** beside a world to remove its save, or click
**New normal** or **New creative** to start a fresh world with a new seed.
**Back** returns to the title screen. The list scrolls with the mouse wheel
when there are more worlds than fit.

Pause with Esc and choose **Save** to write the current world to
`saves/world-N.sun`, or back to the file it was loaded from, and **Load** to
pick another saved world without returning to the title screen. **Save &
Quit** saves and returns to the title screen; a fresh world's first save
creates a new `world-N.sun` file, and later saves overwrite it. A failed save
stays paused and shows the error instead of losing the world.

A save holds the world's seed, every chunk's sparse block edits, every
player's position, the time of day, and the tick count. Terrain is never
saved: loading regenerates it from the seed and replays the edits. Blocks and
edits are written in a compact binary format (`codec.aja`), with the payload
run-length encoded, and read back through `Option`/`Result` so a truncated or
corrupt file fails cleanly. Each save goes first to a temporary file beside
the target and is renamed into place only when complete, so a crash mid-save
leaves the old save intact.

## Inventory, crafting, and game modes

The hotbar shows the first nine slots of the player's inventory with stack
counts. In **normal** worlds, digging a block adds its drop to the inventory
and placing a block uses one up; a new normal world starts empty. Coal ore
drops coal, while the other blocks drop themselves for now.

Press **E** to open the 36-slot inventory screen. Drag a stack to another
slot to move it, merge it with the same item, or swap two stacks; **E** or
**Esc** closes it. Hovering over an item in the inventory or hotbar shows its
name. Hand-crafting recipes sit to the right of the slots and scroll with the
mouse wheel: wood, rock, copper and iron axes, pickaxes and shovels (two of
their material); copper and iron ingots (ore plus coal); copper and iron
plates (two ingots); gears (an iron plate plus a copper plate); and lamps
(wood plus coal). Recipes whose inputs are missing are dimmed, and crafting
consumes inputs and adds outputs when the simulation applies the `Craft`
command.

## Tools and progression

Tools come in three types — axe, pickaxe and shovel — and four material tiers:
wood, rock, copper and iron. The **selected hotbar slot** decides what is
held: select a tool to use it, or select an empty slot or block for bare
hands. Tools in other inventory slots are not used, and tools aren't consumed.
In normal worlds, hold the left mouse button to mine: a progress bar fills
under the crosshair, releasing or aiming elsewhere resets the partial work,
and the block breaks when the bar completes. Faster tiers and the material's
optimal tool type shorten the time (higher tiers give more speed, and matching
the material's tool type adds a 3/2 bonus; e.g. an axe is faster on wood than
a pickaxe of the same tier). Creative worlds still break blocks immediately.

A held tool that is the wrong type for a material, or bare hands on something
that needs a tool, is **not effective**: the block takes much longer to break
and drops nothing. Only pickaxes are effective on rock; a pickaxe is not
effective on wood, an axe is not effective on rock (even if a pickaxe is in
another inventory slot), and bare hands are not effective on rock or ores.

- **Bare hand**: effective on wood logs and ungated blocks.
- **Axe**: effective on wood logs and leaves (pine needles, gold leaves).
- **Shovel**: effective on grass, clay and sand.
- **Pickaxe**: effective on rock and coal ore at wood tier or better; effective
  on copper and iron ore at rock tier or better.

So the progression is: bare hand gathers wood, wood makes wood tools, the wood
pickaxe mines rock, rock makes rock tools, the rock pickaxe mines copper and
iron ore, coal plus ore hands into ingots, and ingots make copper and iron
tools. Creative worlds start with every tool as well as every other item.

**Creative** worlds start with flight on and a full stack of every item in
the inventory (ore blocks and ingots included), and placing blocks doesn't use
them up. The game mode and every player's inventory are saved with the world.

Ore appears in stone as small pockets chosen by a seeded three-dimensional
hash: coal nearest the surface, copper below that, and iron deeper down.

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
stacked chunks. Each chunk is one `Array<u8>` of 18 × 18 × 18 padded cells,
one byte per block, so up to 256 kinds fit and indexing is a byte lookup.
`world::mask` still reads each column once to build the solidity bits the
light flood uses. Only edited cells need to be remembered once a chunk leaves
the active area.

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
colors. Vertices carry a position, a color with sky light in its alpha, and
lamp light's three colors in place of a normal, 28 bytes each: the fog
shader needs no normals or texture coordinates.
`player.aja` handles movement, collisions and grid ray traversal.

## Code layout

| File | Holds |
| --- | --- |
| `main.aja` | Opens the window and audio device and paces frames |
| `game.aja` | The game at this computer, `Game`, and each frame: `update` (input, movement, commands, ticks) then `draw` (world, HUD, menus) |
| `sim.aja` | The rules of the shared world: its state, the commands that change it, the 20 Hz `step`, and the events it reports |
| `codec.aja` | Binary `Writer` and `Reader` over `Buffer<u8>`/`Array<u8>`, varints, strings, cells, floats, and run-length encoding |
| `save.aja` | The save file format, encode/decode, atomic write, and the save directory list |
| `blocks.aja` | Every block kind: ID, name, color, solidity, light, sound, drop, effective tool type/tier and mining work |
| `tool_types.aja` | Tool kinds and material tiers shared by blocks and items |
| `item_ids.aja` | IDs of items that aren't blocks, shared by the block drops and item table |
| `items.aja` | Every item: blocks, ingots, plates, gears, tools, and their colors |
| `inventory.aja` | Inventory stacks, adding/removing, moving, and the creative starting inventory |
| `recipes.aja` | Hand-crafting recipes: tools and materials, inputs, outputs, and names |
| `world.aja` | Seeded terrain and ore generation, byte-per-cell chunk storage and edits |
| `stream.aja` | Which chunks are loaded, building them in tasks, uploading and drawing them |
| `light.aja` | Sky and lamp light flooding |
| `mesh.aja` | Chunk triangles, ambient occlusion and per-vertex light |
| `player.aja` | Movement, collision and picking the block under the crosshair |
| `hud.aja` | Crosshair, hotbar, controls and the FPS panel |
| `menu.aja` | The title, pause, world list, inventory and settings screens |
| `icons.aja` | Item icons for the hotbar and inventory: detailed blocks, coal lumps, ingots, plates and gears |
| `tooltip.aja` | Mouse-following item name tooltips |
| `sky.aja`, `sounds.aja`, `frustum.aja`, `frametime.aja` | Day and night, sound, view culling, frame timing |
| `test.aja`, `tests/` | The test runner and every module of tests |

### Adding a block

Give it the next ID in `blocks.aja` (up to 255), add its row to `all()` with
its `drop` (the block kind it gives when dug for now, or `NO_DROP` for none),
and add it to `hotbar()` to let the player place it. That's all: meshing,
collision, light, sound and the HUD read the table. A block with `glow`
(red, green and blue levels, up to 15) lights its surroundings in that
color, like a lamp. Only edits may place glowing blocks,
since `Grid::lights` finds them in the edit maps. To have terrain generate a
block, add it in `world.aja`'s `kind_at` or `tree`.

### Adding to the game

The world changes only through the simulation in `sim.aja`. Input never
edits it directly: `Game::interact` turns a click into a `Command` (dig,
place, set the time), and `Game::tick` runs `sim::step` 20 times a second,
whatever the frame rate, with the commands queued since the last tick.
`step` checks each against the rules (reach, height, an empty cell, no
player in the way), changes the state, and reports `Event`s. `Game::react`
then remeshes chunks through `Scene::edit` and plays sounds. A command the
rules refuse changes nothing and reports nothing. Paused, ticks still apply
commands, so the settings can change the time of day, but time stands
still.

So a new way of changing the world is a new `Action` and its rule in
`sim::apply`, and a new kind of change a new `Event` that `Game::react`
shows. The simulation reads no input and draws nothing, so its rules are
tested with `aja test` (see `tests/sim_test.aja`). This is what multiplayer will
build on: other players' commands will reach the same `step`, and their
events will travel back. See `plans/factory-game.md`.

Moving the player stays in `Game::walk`, at the frame rate, and the
simulation is told where the player is at the start of every tick. New
per-frame behavior that isn't the world's, such as the camera or HUD, goes
in `Game::update` as a step that takes and returns a `Game`. New overlays go
in `hud.aja`, drawn from `Game::draw`.

Run all tests without a graphical session:

```sh
target/release/aja test cube-game/test.aja
```

The test modules live in `cube-game/tests/`, and `test.aja` imports them
all; a filter runs just the matching ones, as `target/release/aja test
cube-game/test.aja light`.
