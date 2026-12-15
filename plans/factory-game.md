# Plan: Sunvale as a factory game

Grow `cube-game` (Sunvale) from a voxel sandbox into a progression-based
automation game with multiplayer: mine resources, build machines that
process them, connect machines with conveyors, research better machines,
and do it together with friends on one world.

Each phase ends with the game playable and its tests passing. Multiplayer
comes last, but phase 1 shapes everything for it, since it is far harder
to add once game logic is spread through the client.

## Where it stands

| Piece | State |
|---|---|
| World | Chunks of 16×16×16 in two layers, generated from a seed. Player changes are sparse edit maps per chunk (`world::Grid`). Blocks are four-bit IDs, packed nine to an int: at most 16 kinds, and 12 are used. |
| Lighting | Sky light and colored lamp light flood per chunk in builder tasks. Lamps are found in the edit maps, so only edits may place glowing blocks. |
| Blocks | One table (`blocks.aja`): name, color, solidity, glow, sound. Meshing, collision, light, sound and the HUD read it. |
| Game loop | `game.aja` holds a `Game` value with modes (playing, paused, settings), `update` and `draw`. Input becomes commands for `sim.aja`, which applies them at 20 ticks a second and reports events that the scene and sounds follow (phase 1). |
| Aja | TCP sends and receives any bytes (`write_bytes`, `read_bytes`, `read_to_end`). `Buffer<u8>` and `Array<u8>` keep one byte per value. Arrays can go to any task. There is no compression in the standard library. |

## Decisions

| Question | Decision |
|---|---|
| Who decides what happens | **The host's simulation.** One player hosts (or a headless server runs) the only simulation that changes the world. Others send it commands and receive what changed. Lockstep, where every machine runs the full simulation, uses less bandwidth but needs bit-for-bit determinism across machines and desyncs on any difference; at this game's scale the host's deltas are small. |
| How the world changes | **Only through commands.** Input becomes a command (`Place`, `Dig`, `Configure`, `Craft`, …), and only the simulation applies it. Single player sends commands straight to a local simulation; multiplayer sends the same ones over the network. Save files and replays fall out of this. |
| Simulation rate | **A fixed 20 ticks a second**, apart from the frame rate. Machines and belts advance per tick, so their speed doesn't depend on frame rate. Rendering interpolates between ticks where motion shows (items on belts). |
| Player movement | **Each client moves its own player**, and sends its position about 15 times a second. The host checks only that moves are plausible. Walking feels instant, and cheating isn't a concern for a co-op game. |
| Terrain over the network | **Never sent.** Clients generate terrain from the seed, as now, so a joining player receives only the seed and the edits. |
| Wire format | **Length-prefixed binary messages** over TCP: a `u32` length, a `u8` message type, then the payload. Encoded and decoded with one shared codec module, in `Buffer<u8>`s frozen into `Array<u8>`s, so the game loop can build a message and hand it to each connection's task. |
| Block storage | **One byte per block, in an `Array<u8>`**, now that `u8` arrays are compact. A padded chunk is 18³ = 5,832 bytes. 256 kinds leave room for ores, machines and belts, and indexing a byte array is simpler than the current bit packing. |
| Machine state | **Kept by the simulation, keyed by cell**, beside the block that marks where the machine is. The block says what is drawn and what is solid; the state says what it holds and what it is doing. |

## Phases

### 1. Split the simulation from the client (done)

Move everything that changes the world into a `sim` module that knows
nothing of rendering, sound or input.

- `sim::State`: the grid's edits, the players, the tick count. Later, the
  machines and inventories.
- `sim::Command`: an enum, starting with `Place { at, kind }` and
  `Dig { at }`, each tagged with the player who sent it.
- `sim::step(state, commands) -> (State, List<Event>)`: applies the tick's
  commands, then advances everything that runs on its own. Events say what
  changed (`Placed`, `Dug`), for the client to remesh chunks, play sounds
  and, later, send to other players.
- `game.aja` turns input into commands, runs `step` at 20 Hz from an
  accumulator, and reacts to events. `stream.aja` remeshes from `Placed`
  and `Dug` events instead of being told by `interact`.
- The simulation is pure, so it is tested without a window: command
  sequences in, state and events out.

Done when the game plays as it does now, and `sim_test.aja` covers placing,
digging and a sequence replayed to the same state.

### 2. Bytes: codec and saves

- `codec.aja`: a `Writer` over a `Buffer<u8>` (`u8`, `u16`, `u32`,
  varints, signed varints, strings, cells) and a `Reader` over an
  `Array<u8>` that gives `Option`s, so a short or corrupt input fails
  cleanly. Tests round-trip every type and reject truncated input.
- Save file: a magic number and format version, the seed, each chunk's
  edits as varint-encoded (index, kind) pairs, and the players' positions.
  Written through a temporary file and renamed, so a crash mid-save
  doesn't lose the old one.
- Compression: edits are sparse and repetitive, so a small run-length or
  delta encoding in `codec.aja` may be enough at first. A real compressor
  (LZ4 or deflate) belongs in the standard library as `std::compress`, in
  Rust beside `std::net`, taking and giving `Array<u8>`. Decide once saves
  of real worlds can be measured.
- Menu: save, load, and a world list.

### 3. More block kinds

- Store chunks as one `Array<u8>` each, a byte per cell, replacing the
  four-bit packing. `world::mask` builds each column's solidity mask from
  the bytes. Measure the light flood and mesher before and after, as they
  read blocks in their hottest loops.
- Keep the block table as the one place a kind is described, and add a
  field for what a block drops when dug.

### 4. Resources and inventory

- An item table, like the block table: every block is an item, and some
  items aren't blocks (ingots, plates, gears).
- Terrain generation places ores in rock by depth and noise: coal near the
  surface, then copper, then iron deeper down, with others later.
- Each player has an inventory. Digging gives the block's drop. Placing
  takes from the inventory. The hotbar shows inventory slots and counts.
- An inventory screen, and hand crafting of a few basic recipes.
- New commands: `MoveItem`, `Craft`.

### 5. Machines and logistics

- A machine is a block plus state in `sim::State`: which way it faces,
  its input and output slots, its progress, and later its power.
  Machines advance each tick, in a fixed order, so a world replays the
  same way.
- A recipe table, like the block table: inputs, outputs, time, and which
  machine makes it.
- First machines: a drill (mines the ore below it), a furnace (ore to
  ingots), an assembler (ingots to parts), a chest.
- Conveyors: a belt moves items toward its facing at a fixed speed, and
  machines take from and give to the belts beside them. Items on belts are
  drawn as small cubes, interpolated between ticks.
- Inserters, or machines that push and pull from neighbors, so belts are
  optional for simple builds.
- Glowing machines (a lit furnace, a powered lamp) reuse colored lamp
  light. They are placed by players, so `Grid::lights` finds them as now.
- Later: power (generators, wires, consumers that slow down when power is
  short), and fluids.

### 6. Progression

- Research: a tree of technologies, each paid for in crafted items, that
  unlocks recipes and machines.
- Early game by hand, then automation by necessity: later research costs
  grow until only factories can pay for it.
- Goals that give a sense of direction, shown in the HUD.

### 7. Multiplayer

- Host: a listener task accepts connections. Each connection gets a reader
  task, which decodes commands and sends them to the simulation's task on
  a channel, and a writer task, which takes encoded messages from a
  channel and writes them. The simulation task owns `sim::State` and never
  waits on the network.
- Joining: the client sends its name and protocol version. The host
  answers with the seed, every chunk's edits, the machines and the
  inventories, compressed. The client then generates terrain as it does
  now.
- Each tick the host sends the events of that tick to every client, and
  player positions at about 15 Hz. Machines change often, so their state
  is sent only for machines near each player, and their progress only as
  it matters to what is drawn.
- The client applies events to its own copy of the state, for rendering,
  and predicts its own placing and digging, undoing a prediction the host
  rejects.
- Other players are drawn as simple figures with name tags, interpolated
  between position updates.
- A headless server mode: the same simulation and host code, with no
  window.

## Testing

- The simulation is pure, so most game logic is tested with `aja test`:
  commands in, state and events out.
- Determinism: a recorded command log replays to the same state, which
  also guards save and load.
- The codec round-trips every message type, and rejects truncated and
  corrupt input.
- Networking runs in tests over `127.0.0.1`, with a host and clients as
  tasks in one program, as `std::net`'s own tests do.
- Performance is measured as the game grows: tick time with many
  machines, light flood and mesh time per chunk, memory, and bytes sent
  per second per player.

## Open questions

- **Compression.** Is a hand-written run-length encoding enough for saves
  and joins, or should `std::compress` come first? Measure a large world.
- **Belt simulation cost.** Per-item updates are simple but scale with item
  count. Factorio-style belt segments that move as a unit scale far
  better. Start simple and measure.
- **Chunks without players.** Should machines in unloaded chunks keep
  running? Running everything is simplest and what players expect of a
  factory game; it limits world size by tick time.
- **World height.** Two layers of 16 make for shallow mining. More layers
  cost light flood and memory; decide before ores are placed by depth.
- **Art direction.** Machines need to read clearly as flat-colored cubes,
  or the renderer needs textures or custom models for them.
