
# Aja

Aja is a small, expression-oriented programming language written in Rust. The
goal is the language that is easiest for humans and agents to write correctly:
statically typed with inference, garbage collected, with green-thread
concurrency, running on a bytecode VM during development and compiled ahead
of time to native code through Cranelift. See [DESIGN.md](DESIGN.md) for the
principles, non-goals, and roadmap.

Today, Aja is **statically type-checked** with type inference, and runs on a
**register-based bytecode VM** with a REPL. `aja build` compiles programs
to **native executables** (see [plans/aot.md](plans/aot.md)).

```rust
fn fact(n: int) -> int {
    if n == 0 { return 1; }
    n * fact(n - 1)
}

fn main() -> int {
    let start = clock();
    let add = fn(a: int, b: int) -> int { a + b };

    var i = 0;
    while i < 3 {
        print("i =", i, "\n");
        i = i + 1;
    }

    print("took", clock() - start, "ms\n");
    add(fact(5), 1)
}
```

## Getting started

Requires a Rust toolchain. A Nix flake (`flake.nix`, with `.envrc` for direnv)
provides a dev shell with Rust and `rust-analyzer`.

```bash
cargo build
```

On Windows, use the MSVC Rust toolchain (`x86_64-pc-windows-msvc`, which
needs Visual Studio's C++ build tools). `aja build` and `aja run` link
with the `cl` that Visual Studio installed, found as Rust finds its
linker, so it needn't be on `PATH`; set `CC` to use another. There, `-l`
names a `.lib` file (`-lraylib` links `raylib.lib`), and `-lm` is ignored,
since the maths functions are in the C runtime. Raylib has to be built with
MSVC too (the installer's `libraylib.a` is MinGW's), and needs the system
libraries it calls:

```powershell
aja run -I C:/raylib/raylib/src -L C:/raylib/msvc -lraylib -lwinmm -lgdi32 -luser32 -lshell32 cube-game/main.aja
```

The `aja` tool has a command for each thing you do with a program
(`cargo run --` stands in for `aja` here):

| Command | What it does |
|---|---|
| `aja run main.aja [args]` | Compiles the program to a native executable, runs it with `args`, and removes the executable afterwards. Needs a C compiler, `cc`, to link (on Windows, MSVC's `cl`; see below). |
| `aja profile [--html PATH] main.aja [args]` | Runs the program on the bytecode interpreter and writes a [runtime profile](#profiling) to stderr or an HTML file. |
| `aja build main.aja [-o out]` | Compiles the program to a native executable and keeps it. Needs `cc` too. |
| `aja check main.aja` | Type-checks the program and the modules it imports, and prints the errors. Runs nothing; prints nothing if there are none. |
| `aja test main.aja [filter]` | Runs the `test` blocks in the program and the modules it imports (see [Tests](#tests)), or only those whose names contain `filter`, on the bytecode interpreter. A test that starts tasks runs in many schedules. |
| `aja repl` | Starts an interactive session on the bytecode interpreter. |
| `aja lsp` | Starts the language server, for an editor to run (see [Editors](#editors)). |
| `aja main.aja [args]` | Runs the program on the bytecode interpreter, without compiling it to native code. |

```bash
cargo run -- run examples/hello.aja
cargo run -- check examples/hello.aja
cargo run -- test examples/testing.aja
cargo run -- build examples/hello.aja -o hello && ./hello
cargo run -- repl
```

[`examples/`](examples) has programs that show off the language, plus
some that fail on purpose to show the error messages. See [Calling C](#calling-c)
for a [Raylib example](examples/raylib/main.aja).

The REPL accepts single-line statements or expressions; `help` lists
commands and `exit` / `quit` leaves. `aja` with no arguments starts it too.

Run the tests:

```bash
cargo test
```

### Profiling

```bash
cargo run --release -- profile examples/tasks.aja
```

`aja profile` lists functions and closures across all tasks, busiest first.
**Self ms** is wall time in that function, excluding calls to other Aja
functions. **Self %** is its share of the whole run. Native operations and
garbage collection count toward the calling function; time the scheduler
spends waiting for work is shown separately. Compilation is excluded.

Use **calls** (including tail calls) and **instructions** (bytecode operations
executed) to distinguish repeated calls from expensive loops. Each location
points to the function's first instruction. Timings include profiler overhead
and describe the interpreter, not the native executable built by `aja build`.

By default the report goes to stderr. To write a standalone HTML report
instead, put `--html` before the program name:

```bash
aja profile --html profile.html examples/tasks.aja
```

Open `profile.html` in a browser to explore the flamegraph offline. Read it
from the top down: each frame sits below its caller, and its width includes
time spent in callees. Tasks start at the root, and tail calls replace their
caller. The graph groups repeated paths rather than showing a timeline.
Use the mouse wheel over the graph to zoom around the pointer, drag to pan,
or click a frame to fit its width. Shift-scroll to move through deep stacks.
Press Escape or click **Reset zoom** to see the full run again.
Drag the divider to resize the panes. Filter the table by function or file,
click a column to sort, or select a function name to highlight its frames.
The graph shows up to 128 stack levels; the table includes every level.

Both formats preserve program output and include work up to a runtime error.

The [report UI](crates/aja/profile-ui) uses Svelte. Cargo embeds the checked-in
`bundle.js`, so Node is only needed to edit the UI. After changing the Svelte
components or JavaScript, run `npm ci` and `npm run build` in
`crates/aja/profile-ui`, then rebuild Aja. Include the regenerated bundle
with your changes.

### Editors

[`editors/vscode`](editors/vscode) is a VS Code extension with syntax
highlighting and the language server; its README says how to install it.

`aja lsp` is a language server: an editor starts it and talks to it over
standard input and output. Point your editor's LSP client at the command
`aja lsp` for `.aja` files. It gives:

- **Diagnostics as you type**: every error `aja check` would report, with its
  help and notes, including those in imported modules you haven't opened.
- **Hover**: the type of the expression or variable under the cursor, a
  function's signature (`fn add(a: int, b: int) -> int`), or what a type is.
- **Go to definition and find references**, for variables, functions, types,
  fields, variants, and methods. Definitions in the standard library and the
  prelude open as read-only copies.
- **Completion** of the fields and methods of the value before a `.`; of
  the `pub` functions and types of an imported module after its name and
  `::` (`io::` offers `stdout`, `stdin`, ...); of a type's variants and
  associated functions after `Shape::`; and of module paths and items in an
  `import` (`import geo::` offers the modules in `geo/`, and
  `import geo::shapes::{` what `geo::shapes` makes `pub`).
- **The file's outline**: its functions, tests, types, and methods.

It checks each open file as the program that starts there, using the
editor's unsaved text for every file it has open. A module in a directory
below the program's root (`geo/shapes.aja`, importing `geo::util`) is checked
from the nearest directory where its imports are found. There is no
formatting yet: that comes with the formatter.

## The language today

### Programs

A program is a sequence of top-level `fn`, `struct`, `enum`, and `impl`
definitions and `test` blocks, in any order, after any `import`s (see
[Modules](#modules) and [Tests](#tests)).
Execution starts at `fn main` in the file being run, which takes no
parameters. Its return value is not printed; use `println` for output.

### Types and values

| Type    | Literal examples        | Notes                                |
|---------|-------------------------|--------------------------------------|
| `int`   | `42`, `-7`, `1_000`     | 64-bit signed integer                |
| `u8`, `u16`, `u32`, `u64`, `i8`, `i16`, `i32` | `255`, `-128` | Sized integers. A literal is the integer type it is used as (`let b: u8 = 200;`), and an `int` otherwise. Convert with `n.to_u8()` (stops the program if it doesn't fit), `n.try_to_u8()` (an `Option`), or `n.wrap_to_u8()` (the low bits); `wrapping_add`, `wrapping_sub`, and `wrapping_mul` wrap around instead of overflowing |
| `float` | `3.14`, `-0.5`          | 64-bit float                         |
| `f32`   | `let x: f32 = 0.5;`     | 32-bit float, C's `float`. A float literal is whichever float type it is used as, and a `float` otherwise. Convert with `x.to_f32()` and `y.to_float()`; arithmetic rounds each result to an `f32` |
| `bool`  | `true`, `false`         |                                      |
| `str`   | `"hi\n"`, `"x is {x}"` | UTF-8; see [Strings](#strings). Escapes: `\n`, `\t`, `\r`, `\\`, `\"`, `\{`, `\}` |
| `void`  | `void`                  | No value: what statements and functions without `-> T` give; `Ok(void)` for a `Result<void, E>` |
| `(int, str) -> bool` | `fn(x: int) -> int { x + 1 }` | First-class; closures capture their scope |
| `List<T>` | `[1, 2, 3]`, `[]`        | Immutable; see [Lists](#lists)       |
| `Buffer<T>`, `Array<T>` | `Buffer::new()`, `b.freeze()` | Contiguous; a buffer changes in place, an array never changes; see [Buffers and arrays](#buffers-and-arrays) |
| structs and enums | `Point { x: 1, y: 2 }`, `Shape::Circle(p, 3)` | Defined at the top level; see below |

### Strings

A string can hold expressions in braces. Each one is turned into a string
and put in its place, so there's no need to join pieces with `+`:

```rust
let name = "Ada";
println("{name} is {age + 1} next year");   // Ada is 37 next year
println("a literal \{brace}");               // a literal {brace}
```

- **What can go in a template:** a value of any type that implements the
  prelude's trait `Show` (see [Traits](#traits)), whose `to_str` the
  template calls. `str`, `int`, `float`, `bool`, and `time::Duration` do,
  and so can a type of your own: `impl Show for Point { fn to_str(self) ->
  str { "({self.x}, {self.y})" } }`. Lists, functions, and values of a type
  parameter can't yet; call a method that makes the string you want. (A
  list could show itself if its items can, which needs traits as bounds.)
- Any expression works, including calls and other strings:
  `"{user.name.to_upper()} has {xs.len()} items"`.
- `\{` and `\}` write braces. A `}` with no `{` before it is just text.
- Templates can't be `match` patterns, since their value isn't known until
  the program runs.

Strings have methods (defined in the prelude):

| Method | Gives |
|--------|-------|
| `len()`, `byte_len()`, `is_empty()` | The number of characters, or of UTF-8 bytes |
| `contains(s)`, `starts_with(s)`, `ends_with(s)` | `bool` |
| `find(s)` | `Option<int>`: the position of the first `s` |
| `slice(start, end)` | The characters from `start` up to `end`; stops the program if out of range |
| `chars()`, `split(sep)`, `lines()`, `words()` | `List<str>` |
| `trim()`, `trim_start()`, `trim_end()`, `to_upper()`, `to_lower()` | A new string |
| `replace(from, to)`, `repeat(n)` | A new string |
| `sep.join(parts)` | The strings in `parts`, with `sep` between each two |
| `parse_int()`, `parse_float()` | `Option<int>`, `Option<float>` |
| `bytes()`, `str::from_utf8(bytes)` | `Array<u8>`, its UTF-8 encoding; `Option<str>` from one |
| `to_str()` | Itself |

**Building a long string a piece at a time:** push the pieces onto a list
and `join` them once. `s = s + piece` in a loop copies all of `s` each
time, so it takes time in the square of the length (20,000 short pieces:
about 400 ms, against 40 ms for a list and `join`).

```rust
var parts = [];
for line in lines { parts = parts.push(line.trim()); }
let text = "\n".join(parts);
```

**Bytes:** `s.bytes()` is a string's UTF-8 encoding as an `Array<u8>`, and
`str::from_utf8(bytes)` turns one back, giving `None` if the bytes aren't
UTF-8; bytes gathered in a `Buffer<u8>` are decoded with
`str::from_utf8(buffer.freeze())`. Library bytes are arrays, side by side
in memory, as `TcpStream`'s are too. `n.to_char()` is the character with
code point `n` as a string
(`233.to_char()` is `Some("é")`), or `None`.

**Positions count characters** (Unicode code points), not bytes:
`"héllo".len()` is 5 and `"héllo".slice(1, 2)` is `"é"`. Finding a
position takes time in proportion to it, so to go through a string a
character at a time, loop over `chars()`.

Numbers and bools have methods too: `n.to_str()`, `n.to_char()`, `n.to_float()`, `n.abs()`,
`n.min(m)`, `n.max(m)`, `n.clamp(lo, hi)`, and `n.pow(e)` for `int`; `x.to_str()`,
`x.to_int()` (rounding towards zero), `floor`, `ceil`, `round`, `sqrt`,
`abs`, `min`, `max`, `is_nan`, and `to_f32` for `float`, and the same for `f32`
with `to_float` in place of `to_f32`; and `b.to_str()` for `bool`. Every
integer type has `to_float()` and `to_f32()`.
`3.min(4)` is a method call; `3.5` is a float.

### Structs, enums, and `match`

```rust
struct Point { x: int, y: int }

enum Shape {
    Circle(Point, int),
    Rect(Point, Point),
    Empty,
}

fn area(s: Shape) -> int {
    match s {
        Shape::Circle(_, r) => 3 * r * r,
        Shape::Rect(a, b) => (b.x - a.x) * (b.y - a.y),
        Shape::Empty => 0,
    }
}
```

- **Structs** have named fields: build one with `Point { x: 1, y: 2 }` (or
  `Point { x, y }` when variables have the fields' names) and read a field
  with `p.x`. Fields can't be assigned; make a new value instead, copying
  the fields you don't give from another with `Point { y: 5, ..p }`.
- **Enums** have variants that hold values by position, or none:
  `Shape::Circle(p, 3)`, `Shape::Empty`. Variants are written with their
  enum's name, except the prelude's `Some`, `None`, `Ok`, and `Err` (see
  [Option, Result, and `?`](#option-result-and-)). Types can be recursive (`enum List { Nil, Cons(int, List) }`)
  and can refer to each other in any order.
- **`match`** tries its arms in order: `pattern => value,` or
  `pattern if guard => value,`, where a value can be a block. Patterns are
  `_`, a name (which binds the value), int, bool, and string literals, variant
  patterns `Shape::Circle(center, r)`, and struct patterns
  `Point { x: 0, y }` (end with `..` to skip the other fields). They nest.
  **`a | b`** matches what either does: `4 | 6 | 9 | 11 => 30`, or
  `Shape::Circle(r) | Shape::Square(r) => r`, where each alternative must
  bind the same names to values of the same type. `|` works inside other
  patterns too: `Some(0 | 1)`.
  A `match` is an expression, and its arms are tail positions. An arm
  can leave instead of giving a value: `None => return Err(e),`,
  `_ => break,`, or `_ => continue,`.
- **`match` is exhaustive.** Leaving a case out is a compile error that names
  the missing cases (`Shape::Empty` not covered), so adding a variant
  points you at every `match` to update. An arm that can never match, because
  earlier arms cover it, is an error too. Guarded arms don't count toward
  covering a case.
- **`==`** compares structs and enums field by field, as long as everything
  in them can be compared (no functions).
- In the head of an `if`, `while`, or `match`, a struct literal needs
  parentheses: `if p == (Point { x: 0, y: 0 }) { ... }`, as in Rust.

The checker for these lives in `crates/frontend/src/check/data.rs`. Both the VM
and compiled programs store a struct inline, in one 32-byte value, when its
fields fit in 192 bits. A field takes the bits its type needs: 64 for an
`int`, `u64` or `float`, 32 for an `f32` or `u32`, 8 for a `u8`, 1 for a `bool`, and its own bits for
a struct that is stored inline. A `Point { x, y, z }` of floats, a
`Color { r, g, b, a }` of `u8`s, and a struct holding two colors and a float
all fit, including in a list, without a separate heap object. Code that
knows the struct reads a field straight from its bits. A generic struct is
stored inline when it holds one to three integers, floats or booleans.
Other structs and enums use immutable heap objects.

### Generics

Functions, structs, and enums can take type parameters, written in angle
brackets after the name:

```rust
struct Pair<A, B> { first: A, second: B }
enum List<T> { Nil, Cons(T, List<T>) }

fn swap<A, B>(p: Pair<A, B>) -> Pair<B, A> {
    Pair { first: p.second, second: p.first }
}

fn map<T, U>(xs: List<T>, f: (T) -> U) -> List<U> {
    match xs {
        List::Nil => List::Nil,
        List::Cons(x, rest) => List::Cons(f(x), map(rest, f)),
    }
}
```

- **Type arguments are inferred where code is used.** `Some(1)` is an
  `Option<int>`, `swap(Pair { first: 1, second: "a" })` is a
  `Pair<str, int>`, and each use of a generic function gets its own types,
  even when it's passed around as a value. When nothing decides one, as in
  `let x = None;` with `x` never used, the checker asks for an
  annotation (`x: Option<int>`). There is no syntax for writing type
  arguments at a call; an annotation does the same job.
- **Types written out always give their arguments:** `Option<int>`, never
  plain `Option`.
- **A generic body works for every type.** Inside `fn f<T>`, `T` is equal
  only to itself, so the body can pass values of type `T` around but can't
  add them, compare them, or read their fields, unless a bound says it can
  (see below). A type parameter must be used in its function's
  signature, or in its type's fields, since that's the only way to know what
  it is.
- **Bounds** ask more of a type parameter: `fn contains<T: Eq>(xs: List<T>,
  x: T) -> bool` can use `==` on its `T`s, and only gets called with types
  that support it. Three traits are built in, and a type has them by its
  shape; they can't be implemented by hand, and the traits a program
  defines (see [Traits](#traits)) can't be bounds yet:

  | Trait  | Types that have it | Gives |
  |--------|--------------------|-------|
  | `Eq`   | int, float, bool, str, and structs, enums, tuples, and lists made of them | `==`, `!=` |
  | `Hash` | the same, without float (NaN isn't equal to itself) | `==`, `!=`; for map keys |
  | `Ord`  | int, bool, str, and structs, enums, tuples, and lists made of them | `==`, `!=`, `<`, `<=`, `>`, `>=`, `a.compare(b)`; for sorting |

  `Hash` and `Ord` each imply `Eq`. Combine bounds with `+`:
  `<K: Hash + Ord>`. Structs and enums can have bounds too
  (`struct Index<K: Hash> { ... }`), and every type written with them must
  meet them, so `fn f<K>(i: Index<K>)` is an error until it says `K: Hash`.
  An impl repeats its type's bounds (`impl<K: Hash> Index<K>`), and may ask
  for more, which every value its methods are called on must then meet.
  When a type falls short, the error says why: `P isn't Hash, because its
  field 'x' is float`.
- **What `Ord` means.** Values are ordered by their shape: strings by code
  point, `false` before `true`, a struct's fields and a tuple's parts in
  turn, an enum's variants in the order they are declared (then their
  values), and lists value by value, with a list before any longer list it
  starts. So `None < Some(0)`, `(1, "b") < (1, "c")`, and `[1, 2] < [1, 2, 0]`.
  `a.compare(b)` gives an `Ordering` (`Less`, `Equal`, or `Greater`, from
  the prelude) for any `Ord` values, unless their type has a `compare`
  method of its own; `o.reverse()` flips one, and `o.then(p)` breaks ties:
  `a.age.compare(b.age).then(a.name.compare(b.name))`.
- **`==` on a generic type** works when its contents can be compared:
  `Option<int>` can, `Option<(int) -> int>` can't.
- Generic code compiles once: every value has the same representation in the
  VM whatever its type, so nothing is copied per type.

### Option, Result, and `?`

Aja has no null and no exceptions. A value that may be missing is an
`Option`, and something that can fail returns a `Result`. Both are defined
in the prelude ([`crates/frontend/src/prelude.aja`](src/prelude.aja)), which every program
can use without importing it:

```rust
enum Option<T> { None, Some(T) }   // None first, so None < Some(x)
enum Result<T, E> { Ok(T), Err(E) }
```

Their variants are written by themselves: `Some(1)`, `None`, `Ok(x)`,
`Err("bad input")`, in expressions and patterns. Writing `Option::Some(1)`
works too, since `Option` is an ordinary enum. Because the bare names always
mean the variants, they can't be used for variables, parameters, or
functions, and the prelude's types can't be redefined.

`expr?` takes the value out of an `Ok` or `Some`. On an `Err` or `None`, it
returns that from the enclosing function (or closure) right away:

```rust
fn sum(a: str, b: str) -> Result<int, str> {
    Ok(parse(a)? + parse(b)?)
}
```

- `?` on a `Result` needs the function to return a `Result` with the **same
  error type**, and `?` on an `Option` needs it to return an `Option`.
  Nothing is converted automatically: not one error type into another, and
  not a `None` into an error. Do it explicitly, with `match` or the
  prelude's methods: `parse(s).map_err(fn(e) { 404 })?`,
  `find(x).ok_or("not found")?`.
- `main` returns nothing, so it can't use `?`; it handles errors with
  `match`.
- A closure's return type is inferred from its `?`:
  `fn(s) { let n = parse(s)?; Ok(n * 2) }` returns a `Result<int, str>`.

The prelude gives both types methods:

| `Option<T>` | `Result<T, E>` |
|-------------|----------------|
| `is_some()`, `is_none()` | `is_ok()`, `is_err()` |
| `unwrap_or(default)` | `unwrap_or(default)` |
| `map(f)`, `and_then(f)` | `map(f)`, `and_then(f)`, `map_err(f)` |
| `or(other)`, `ok_or(error)` | `ok()` |

### Lists

```rust
let primes = [2, 3, 5, 7];
let more = primes.push(11).set(0, 1);   // [1, 3, 5, 7, 11]; primes is unchanged
println(primes[2], primes.get(10), primes.len());   // 5 None 4

var squares = [];
for i in 0..10 {
    squares = squares.push(i * i);
}
```

- **A list never changes.** `push`, `set`, `drop_last`, `concat`, and
  `slice` give a new list and leave the old one as it was, like a struct
  update. A `var` holding a list can be given the new one:
  `xs = xs.push(x)`. There is no `xs[i] = v`; write `xs = xs.set(i, v)`.
- **That's cheap.** A list is a persistent vector (as in Clojure): a tree
  with 32 values per node, which a new list shares almost all of. Reading,
  replacing, or adding a value takes a handful of steps whatever the
  length, so building a list a value at a time is fast.
- **`xs[i]`** is the value at index `i`, from 0. Out of range, it stops the
  program, like a division by zero: an index that might be out of range is
  what `xs.get(i)`, which returns an `Option`, is for.
- **Methods:** `len`, `is_empty`, `get`, `first`, `last`, `push`, `set`,
  `drop_last`, `concat`, `slice`, `reverse`, `map`, `filter`, `fold`,
  `find`, `any`, `all`, `iter`, `sort_by`, and `List::repeat(value, count)`.
  `iter.collect()` makes a list from an `Iter`.
- **Methods that need more of the values** (see [Bounds](#generics)):
  `contains`, `index_of`, and `dedup` (which drops values equal to the one
  before) for `Eq` values; `sort`, `min`, `max`, and `binary_search` for
  `Ord` values. A list of floats can't call `sort`, since NaN has no place
  in the order; `xs.sort_by(cmp)` sorts any list by a function returning an
  `Ordering`, such as `fn(a, b) { b.compare(a) }` for largest first. Both
  sorts are stable: equal values keep their order.
- `for x in xs` goes over a list's values (directly, without making an
  `Iter`). Lists compare with `==` value by value, and print as `[1, 2, 3]`.
- Every value in a list has the same type. An empty `[]` gets its type from
  how it is used, or from an annotation: `let xs: List<str> = [];`.

### Buffers and arrays

When a list's sharing costs more than it saves, as for the vertices of a
mesh built and thrown away each frame, use a buffer: values side by side in
memory that change in place.

```rust
let points: Buffer<Vector3> = Buffer::with_capacity(1024);
for i in 0..100 {
    points.push(vec3(i.to_float(), 0.0, 0.0));
}
points.set(0, vec3(-1.0, 0.0, 0.0));
let frozen: Array<Vector3> = points.freeze();   // points is now empty
println(frozen[0], frozen.len());                // Vector3 { x: -1.0, ... } 100
```

- **A buffer changes in place.** `push`, `set`, `pop`, `truncate`, `clear`,
  `extend`, and `append` change the buffer itself, and every name for it
  sees the change. `b[i]` and `b.get(i)` read it as for a list. Ints,
  floats, and [packed structs](#structs-enums-and-match) take no heap
  objects of their own, so a buffer of a million `Vector3`s is one block of
  memory. `b.append(array)` copies a whole array onto the end at once.
- **A buffer belongs to its task.** Like a `var`, it can't be given to a
  spawned task or sent on a channel, even inside a list or struct: the
  program stops with an error saying so.
- **`b.freeze()` makes an `Array`,** which never changes, so it can go to
  any task, like a list. The values move rather than being copied, so
  freezing takes the same time however many there are, and leaves the
  buffer empty for reuse. `a.to_buffer()` copies an array into a new buffer.
- Arrays compare, order and hash value by value, like lists. A buffer is
  `==` only to itself, since what it holds changes, and can't be a map key.
- An `Array` can be passed to [C](#calling-c) as a C array.
- **Methods:** `Buffer::new()`, `Buffer::with_capacity(n)`,
  `Buffer::filled(v, n)`, `Buffer::from(list)`, `len`, `is_empty`, `get`,
  `push`, `set`, `pop`, `truncate`, `clear`, `extend(list)`, `append(array)`,
  `freeze`, `to_list`; `Array::from(list)`, `len`, `is_empty`, `get`,
  `to_list`, `to_buffer`. `for x in b` goes over either.

### Loops and iterators

```rust
for i in 0..10 {                 // 0, 1, ..., 9
    if i % 2 == 0 { continue; }
    if i > 7 { break; }
    println(i);
}

let squares = (1..11).map(fn(n) { n * n });
println(squares.filter(fn(n) { n % 2 == 0 }).fold(0, fn(a, b) { a + b }));
```

- **`for x in values { ... }`** runs its body once for each value. `values`
  is an **`Iter<T>`**, from the prelude, or a value whose type implements
  the prelude's trait **`IntoIter<T>`**, whose `iter(self) -> Iter<T>` the
  loop calls: that is how lists, maps, sets, `Option`, channels, and types
  of your own are looped over. `x` is immutable, and a new
  variable for each value, so closures made in the loop each keep their own.
- **`a..b`** is the `Iter<int>` from `a` up to, but not including, `b`
  (`Iter::range(a, b)`). `b` is evaluated once. A `for` loop over a range
  counts directly, without making an `Iter`.
- **An `Iter`** wraps a function that gives the next value, or `None` when
  there are no more: `Iter::new(fn() -> Option<T> { ... })`, keeping its
  place in a captured `var`. Its methods are `next`, `map`, `filter`,
  `take`, `skip`, `chain`, `fold`, `count`, `last`, `find`, `any`, and `all`,
  and `Iter::empty()` and `Iter::once(x)` make small ones. The methods that
  make a new `Iter` are lazy, so an endless `Iter` is fine as long as
  something stops it. An `Iter` is used up as it goes, and a copy of it
  shares its position.
- In the head of a `for`, as of an `if` or `while`, a struct literal needs
  parentheses: `for p in (Path { ... }) { ... }`.

`Iter<T>` is a struct around a closure rather than a trait: values are
immutable, so an iterator's state lives in the `var`s its closure captures.
`IntoIter<T>` is how a type says it can be turned into one.

### `defer`

```rust
fn shout(conn: net::TcpStream) -> Result<void, io::Error> {
    defer conn.close();
    for line in conn.lines() {
        conn.write_line(line?.to_upper())?;   // `?` closes it too
    }
    Ok(void)
}
```

- **`defer expr;` or `defer { ... }`** puts code off until the block it is
  in is left, by reaching its end, `return`, `?`, `break`, or `continue`.
  Cleanup sits next to what it cleans up after, and runs on every way out.
- **Last first:** several in one block run in the reverse of the order
  they were written, after the block's value is worked out. Leaving several
  blocks at once (a `return` from inside a loop) runs the innermost block's
  first.
- **Block by block:** in a loop body, a `defer` runs at the end of each
  iteration, not of the function.
- **Names as at the `defer`:** the deferred code sees what was in scope
  where it is written, even if a later `let` shadows a name, and reads a
  `var` when it runs.
- **It can't leave by itself:** no `return` or `?`, and no `break` or
  `continue` out of it, since it runs while its block is already being left.
  A loop or closure inside it is fine.
- **Not on a runtime error:** a runtime error stops the whole program, and
  deferred code doesn't run then. It does run when a task is cancelled
  (see [`std::task`](#stdtask)), and deferred code that is running when
  the cancel comes runs to its end first.
- A call returned while code is deferred isn't a tail call, since the
  deferred code runs after it (see [Tail calls](#architecture)).

### Methods

An `impl` block gives a struct or enum functions. One whose first parameter
is `self` is a **method**, called on a value with `.`; one without `self` is
an **associated function**, called through the type with `::`:

```rust
struct Vec2 { x: float, y: float }

impl Vec2 {
    fn new(x: float, y: float) -> Vec2 { Vec2 { x, y } }
    fn plus(self, other: Vec2) -> Vec2 { Vec2::new(self.x + other.x, self.y + other.y) }
    fn dot(self, other: Vec2) -> float { self.x * other.x + self.y * other.y }
}

let v = Vec2::new(1.0, 2.0).plus(Vec2::new(3.0, 4.0));
v.dot(v)
```

- **`self` has no annotation**: its type is the impl's type. Like any
  parameter, it can't be assigned to.
- **One way to call each.** A method is only called on a value
  (`v.dot(w)`, never `Vec2::dot(v, w)`), and an associated function only
  through its type. To pass a method around, wrap it in a closure:
  `fn(v) { v.dot(v) }`. An associated function is a value already:
  `let make = Vec2::new;`.
- **Generic types** declare their type parameters on the impl and give them
  as the type's arguments, `impl<T> Stack<T> { ... }`, for every `T` at
  once (there's no `impl Stack<int>`). Methods can add their own:
  `fn map<U>(self, f: (T) -> U) -> Stack<U>`.
- **A type's methods live next to it.** An `impl` must be in the same
  program as its type, so the prelude's types get their methods only in
  the prelude. A method can't share its name with one of its struct's
  fields or its enum's variants. A field that holds a function is still
  called as `s.f(x)`.
- The receiver's type must be known where a method is called, as for a
  field: in `fn(p) { p.norm() }`, annotate `p`.
- Built-in types (`int`, `float`, `bool`, `str`) get their methods from the
  prelude's `impl str { ... }` and so on (see [Strings](#strings)); a
  program can't add more.
- A method compiles to an ordinary function named like `Vec2::plus`, with
  `self` as its first argument, so tail calls and error traces work the
  same way.
- In an impl, **`Self`** names the impl's type: `fn new(x: float, y: float)
  -> Self`.

### Traits

A trait lists methods that a type can have. `impl Trait for Type` gives
them, and they are then the type's methods, called with `.` (see
[`examples/traits.aja`](examples/traits.aja)):

```rust
trait Shape {
    fn area(self) -> float;
    fn scaled(self, k: float) -> Self;
}

impl Shape for Circle {
    fn area(self) -> float { 3.14159 * self.r * self.r }
    fn scaled(self, k: float) -> Self { Circle { r: self.r * k } }
}
```

- **`Self`** in a trait is the type that implements it. A method's
  signature in an impl must be the trait's, with `Self` and the trait's
  type parameters replaced; the error for one that isn't shows what to
  write.
- **A trait can require others**, `trait Labelled: Shape { ... }`, and
  **take type parameters**, `trait Into<T>`, which each impl gives:
  `impl Into<float> for int`. A type has at most one impl of a trait,
  whatever its arguments.
- **An impl lives with the trait or with the type**: in the module that
  defines one of them, so there are two places to look for it. The module
  that defines a trait can implement it for any type, built-in ones too.
- **A type has one method of each name**, whether its own or from a trait.
  Its methods from a trait are public when the trait is `pub`, so they
  aren't marked `pub` themselves.
- **Two traits are in the prelude**: `Show`, for template strings (see
  [Strings](#strings)), and `IntoIter<T>`, for `for` loops (see
  [Loops and iterators](#loops-and-iterators)).
- **Not yet** (see [the plan](plans/traits.md)): traits as bounds
  (`fn f<T: Show>`), and default methods, with a body in the trait. `Eq`,
  `Hash`, and `Ord` can't be implemented by hand, so `==` and `<` never run
  code you can't see. There are no trait objects: a trait isn't a type.

### Modules

A file is a module, and the directory tree is the module tree: from the
directory of the file being run, `geo/shapes.aja` is the module
`geo::shapes`. There are no `mod` declarations.

```rust
// geo/shapes.aja
pub struct Point { pub x: int, pub y: int }
pub enum Shape { Circle(Point, int), Rect(Point, Point) }
pub fn area(s: Shape) -> int { ... }
fn helper() -> int { ... }      // private: only this file can use it

// main.aja
import geo::shapes;             // shapes::area, shapes::Shape::Circle, ...
import geo::shapes::{Point};    // Point by itself
import geo::shapes::area;       // so is a single item without braces

fn main() {
    let s = shapes::Shape::Circle(Point { x: 0, y: 0 }, 2);
    println(area(s));
}
```

- **`import a::b;`** makes module `a::b`'s items available through its last
  name, `b::item`; **`import a::b::{X, y};`** brings in those names by
  themselves, and **`import a::b::X;`** brings in just `X`. A path
  without braces names a module if there is one (`a/b/X.aja`), and
  otherwise an item of the module before it. There are no
  glob imports, so every name in a file is defined there, in the prelude, or
  in an import. Imports come before any definition.
- **Private by default.** Functions, structs, enums, methods, and struct
  fields are visible only inside their file unless marked `pub`. A struct
  with private fields can't be built outside its module (provide a function
  that makes one), and a pattern for it there must end in `..`. An enum's
  variants are as visible as the enum. The standard library is the one
  exception: it is written as one package, so its modules can use each
  other's private items (programs still can't).
- **No import cycles.** A cycle is an error that names every module in it.
  The file being run can't be imported (that would always be a cycle).
- **Methods live with their type**: an `impl` must be in the module that
  defines its type.
- The REPL has no imports yet.

[examples/modules](examples/modules) is a program in several files.

### Calling C

Declare the C function by its name in the header, ending the signature
with `;`. Use `pub extern` to export a binding from an Aja module.

```rust
extern "math.h" fn sqrt(x: float) -> float;
extern "string.h" fn strlen(s: str) -> u64;

fn main() {
    println(sqrt(2.25));     // 1.5
    println(strlen("café")); // 5 UTF-8 bytes
}
```

`aja check` checks Aja types without needing the library. `aja run` and
`aja build` compile a small C bridge against the actual headers with `cc -O2`.
The C compiler handles calling conventions and conversions such as passing
an Aja `float` (double precision) to a C `float` parameter. Declare a C
`float` as `f32` and a C `double` as `float` to keep exactly the C value,
in structs too. Match the header's types and ranges: C can silently narrow
numbers.

When the compiler knows the target, Cranelift calls a typed bridge directly,
passing numbers and struct fields as native arguments. Calls through unknown
function values and signatures with more than 32 flattened input or output
values use the general bridge. Both paths use the same C declarations.

The bundled [`std::raylib`](#stdraylib) module supplies the declarations for
2D and 3D graphics and input. Install Raylib's headers and shared library
(`brew install raylib` on macOS), then try the examples:

```sh
aja run -lraylib examples/raylib/main.aja
aja run -lraylib examples/raylib/scene3d.aja
aja run -lraylib examples/raylib/models.aja
aja run -lraylib examples/raylib/audio.aja
aja build -lraylib examples/raylib/main.aja -o bounce
```

Use `-I` for header directories, `-L` for library directories and `-l`
for library names. Each can be repeated. Put them before the source file
so `aja run` doesn't pass them to the program. On macOS, Aja searches the
Homebrew prefix automatically. To select a specific installation instead:

```sh
rl=$(brew --prefix raylib)
aja run -I "$rl/include" -L "$rl/lib" -lraylib examples/raylib/main.aja
```

- Arguments and results can be numbers or `bool`. Use `i32` for a typical
  C `int`; Aja `int` is signed 64-bit. Omit the result for C `void`.
- A `str` argument is borrowed as a NUL-terminated `const char *`, valid only
  during the call. Embedded NUL bytes are a runtime error.
- An `Array<T>` argument, where `T` is a number, `bool`, or such a struct, is
  passed as a pointer to a C array of `T` (declare it `const T *`), valid
  only during the call. Its elements are copied into the array field by
  field, as struct arguments are. Pass its length as another argument:
  `extern "lib.h" fn total(n: int, xs: Array<float>) -> float;` for
  `double total(int64_t n, const double *xs)`.
- Structs can be passed and returned by value. Match the C typedef and
  field names. The bridge copies fields by name in both directions, so
  order and padding don't matter. Fields can be numbers, `bool`, or other
  such structs. Recursive, generic and opaque structs aren't supported.
  A value can be up to 64 structs deep and contain up to 4096 nodes
  (structs and scalar fields counted after expanding nested types).
- Raw pointers, callbacks, variadic bindings and string results
  aren't supported. Use a fixed-signature C wrapper for these APIs. C code
  is trusted and runs in the same process.
- To support window systems that require the main thread, native programs
  declaring C functions run `main` on the process's main thread alone, on
  every turn. The tasks it spawns run on any thread, as in other programs, so
  make C calls that need the main thread from `main` itself. A blocking C
  call pauses only the tasks of the thread it runs on. The bytecode interpreter
  (including `aja test` and `aja profile`) reports an error if it reaches a C call.

### Tests

A test is a block at the top level of a file, named by a string, beside
the code it checks. `aja test` runs every test in the file it's given and
in the modules that file imports, one at a time, each on a fresh VM:

```rust
import std::testing::{assert_eq};

// `x`, kept between `low` and `high`.
fn clamp(x: int, low: int, high: int) -> int {
    if x < low { low } else if x > high { low } else { x }
}

test "clamp keeps a number in range" {
    assert_eq(clamp(5, 0, 10), 5);
}

test "clamp raises a number below" {
    assert_eq(clamp(-5, 0, 10), 0);
}

test "clamp lowers a number above" {
    assert_eq(clamp(15, 0, 10), 10);
}

// With a `Result` return type, `?` works, and an `Err` fails the test.
test "clamp a number read from text" -> Result<void, str> {
    let n = "7".parse_int().ok_or("not a number")?;
    assert_eq(clamp(n, 0, 10), 7);
    Ok(void)
}
```

```
$ aja test main.aja
pass "clamp keeps a number in range"
pass "clamp raises a number below"
FAIL "clamp lowers a number above"
error: assertion failed: the values are not equal
  expected: 10
     found: 0
  --> main.aja:17:5
   |
17 |     assert_eq(clamp(15, 0, 10), 10);
   |     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
   = note: in test "clamp lowers a number above"

pass "clamp a number read from text"

3 passed, 1 failed (0.00s)
failed:
    "clamp lowers a number above"
```

- **A test passes if it runs to its end.** It fails at the first assertion
  that fails, at any runtime error that would stop a program (with the
  same call trace), or by returning an `Err`.
- **Its name is what a failure is reported by**, so it says what the test
  checks. It is plain text (no `{expressions}`), and the names in a file
  differ. `aja test main.aja roman` runs only the tests whose names contain
  `roman`. A test in an imported module is shown with the module's name:
  `geo::shapes: "area of a circle"`.
- **A test is in its module**, so it can use the module's private
  functions, types, and fields. Nothing can call a test, and it takes no
  parameters.
- **Tests are checked, but only run by `aja test`.** `aja run`, `aja
  build`, and `aja check` report errors in tests too, so tests can't rot,
  but leave them out of what they run or build. `aja test` doesn't need a
  `main`.
- **It fails when nothing ran.** With no tests, or a filter that matches
  none, `aja test` exits with an error, so a typo isn't taken for a pass.
- **Output isn't captured.** What a test prints appears as it runs, before
  its `pass` or `FAIL` line.
- **A test that starts tasks runs in many schedules.** First its tasks
  take turns, as in a program; then `aja test` runs it again in the
  schedules of up to 50 seeds (`--seeds N`), each an order in which its
  tasks could run (see [Tests that start tasks](#tests-that-start-tasks)).

#### Tests that start tasks

A test that passes when its tasks take turns may still depend on the
order they happen to run in. Tasks share no mutable memory, so the only
thing that can differ between two runs of a test is the order in which
its tasks reach their waits (`join`, `send`, `recv`, `sleep`) and
safepoints. `aja test` tries other orders: a test that starts a task is
run again in the two schedules of each of up to 50 seeds, chosen at
random, for up to five seconds. In one, each task gets a random
priority and the highest that can run always does; in the other, the
running task's priority also drops below every other's at one or two
random steps. This is Probabilistic Concurrency Testing (Burckhardt et
al., ASPLOS 2010), which finds an ordering bug that needs `d` things to
happen in a certain order with a known chance in each schedule, where
tasks taking turns might never find it.

```rust
test "first come, first served" {
    let (tx, rx) = channel::new(2);
    task::scope(fn(s) {
        s.spawn(fn() { tx.send("a"); });
        s.spawn(fn() { tx.send("b"); });
    });
    assert_eq(rx.recv(), Some("a"));
}
```

```
$ aja test main.aja
FAIL "first come, first served"
error: assertion failed: the values are not equal
  expected: Some("a")
     found: Some("b")
  ...
   = note: in a schedule of seed 1426990, where tasks ran in another order than they take turns in; to run it again: aja test main.aja "first come, first served" --seed 1426990
```

- **A failure is named by its seed**, and `--seed` runs the test in that
  seed's schedules again, failing the same way every time.
- **In these schedules time is the scheduler's.** It passes a little with
  each step, and jumps ahead to when the next task wakes when none can
  run, so `sleep(1000)` takes no time, and a run depends on its seed
  alone. `std::time::Instant::now()` still reads the system's clock.
- **What a test prints** in these schedules is kept, and shown only for
  the schedule that fails.
- **A test that uses the network** (or watches files) runs once, with its
  tasks taking turns, since what happens on a socket depends on more than
  the schedule.
- **`--seeds 0`** runs every test once, with its tasks taking turns.

The assertions are in [`std::testing`](#stdtesting), with `assert` in the
prelude. `test` is a keyword only at the top level, where a definition
could start, so it can still be a name.

### Type checking

Every program is type-checked before it runs, and every type error is
reported (all of them, not just the first) without running anything. There
is no `any` type: every value has one static type.

- **Signatures are written out.** Top-level functions annotate every
  parameter. A function with no `-> T` returns `void`. Function types are
  written without `fn`, as the parameter types in parentheses and the
  return type, which is always given: `(int, str) -> bool`, or
  `(int) -> void` for one that returns nothing. Leaving out `fn` keeps a
  type from looking like a closure. Higher-order functions are declared
  with them:
  `fn apply(f: (int) -> int, x: int) -> int { f(x) }`.
- **Everything inside a body is inferred.** `let` bindings, closure
  parameters, and closure return types need no annotations; their types come
  from how they're used:

  ```rust
  let twice = fn(f, x) { f(f(x)) };       // f: (int) -> int, x: int
  twice(fn(y) { y * 2 }, 3)
  ```

- **One type per binding.** A closure has a single type, fixed by its uses,
  so `let id = fn(x) { x }; id(1); id(true);` is an error. A function
  that works at many types is declared generic in its signature instead:
  `fn id<T>(x: T) -> T { x }` (see [Generics](#generics)).
- If a type can't be worked out (e.g. a closure parameter that's never
  used), the checker asks for an annotation rather than guessing.

The checker lives in `crates/frontend/src/check/`. It is unification-based, the core of
Hindley–Milner inference, without let-polymorphism. Operators that accept
several types (`+` on int, float, or str; `==` on int, float, bool, or str) keep
an unresolved type restricted until it's known, much like Rust's `{integer}`.

```
error: mismatched types: function 'one' has no return type, so it returns void, but this is int
 --> main.aja:1:12
  |
1 | fn one() { 1 }
  |            ^
  = help: add a return type after the parameters: `-> int`
```

### Syntax

- **Variables:** `let name: type = expr;` declares an immutable variable;
  `var name: type = expr;` declares a mutable one, which `name = expr`
  assigns. Assigning to a `let`, a parameter, or a name bound by a pattern is
  a type error; to change a parameter, copy it first (`var n = n;`). Blocks
  introduce a new lexical scope, and a later `let` or `var` with the same
  name shadows the earlier one.
- **Functions:** `fn name(a: int, b: str) -> int { ... }`. Parameters must be
  annotated; omitting `-> T` means the function returns `void`.
- **Closures:** an anonymous `fn` with the same syntax as a named function,
  minus the name: `fn(a, b) { a + b }`, `fn(x: int) -> int { x * 2 }`,
  `fn() { ... }`. The body is always a block, and annotations are optional.
  Closures capture their
  enclosing environment and can mutate its `var`s (e.g. counters). A closure
  bound with `let` or `var` can call itself by that name:
  `let fact = fn(n: int) { if n == 0 { 1 } else { n * fact(n - 1) } };`.
  Other values don't see the name they are bound to, so `let a = a + 1;`
  uses an earlier `a`.
- **Blocks are expressions:** the final expression without a trailing `;` is
  the block's value. `return expr;` exits a function early.
- **`if`:** `if cond { ... } else { ... }` is an expression; `if` without
  `else` is a statement. Chain conditions with `else if`:
  `if n < 0 { "negative" } else if n == 0 { "zero" } else { "positive" }`.
  An `if` used as a value needs a final `else`, and can be an operand
  like any other value: `text + if done { "" } else { "\n" }`.
- **`while`:** `while cond { ... }`.
- **`for`:** `for x in values { ... }` (see [Loops and iterators](#loops-and-iterators)).
  `break` leaves the innermost `while` or `for` loop, and `continue` starts
  its next iteration.
- **`defer`:** `defer expr;` or `defer { ... }` runs code when its block is
  left (see [`defer`](#defer)).
- **Operators** (lowest to highest precedence):
  `=` → `..` → `||` → `&&` → `==` `!=` → `<` `<=` `>` `>=` → `|` → `^` →
  `&` → `<<` `>>` → `+` `-` → `*` `/` `%`
  → unary `!` `-` `~` → calls `f(x)(y)`, field access `p.x`, indexing `xs[i]`,
  and `?`. As in C and Rust, `a == b && c < d` means
  `(a == b) && (c < d)`. `&&` and `||` short-circuit. Integer division or modulo by zero is a
  runtime error.
  The bitwise operators `&`, `|`, `^` (exclusive or), `~` (each bit
  flipped: `~0` is `-1`), `<<`, and `>>` work on ints. As in Rust
  (and unlike C) they bind tighter than comparisons, so `x & 1 == 0` means
  `(x & 1) == 0`. `>>` keeps the sign (`-16 >> 2` is `-4`), and `<<` loses
  the bits moved past the top. A shift by less than 0 or more than 63 bits
  is a runtime error. On bools, use `&&`, `||`, and `!`.
  Arithmetic requires both operands to be the same numeric type (no
  implicit int/float conversion). `<`, `<=`, `>`, and `>=` work on two ints,
  two floats, or two values of any `Ord` type, such as strings (see
  [Generics](#generics)).
- **Comments:** `// to end of line`.

### Built-in functions

| Function         | Description                                      |
|------------------|--------------------------------------------------|
| `print(a, b, …)` | Prints its arguments separated by spaces (no trailing newline) |
| `println(a, b, …)` | Like `print`, followed by a newline            |
| `clock()`        | Current time in milliseconds, as an `int`        |
| `sleep(ms)`      | Sleeps for `ms` milliseconds                     |
| `assert(cond)`   | Stops execution with an error if `cond` is false |

To add a built-in, declare its name and signature in `BUILTINS`
(`crates/frontend/src/builtins.rs`), which the type checker reads, and implement it in each
backend (for the VM, `crates/runtime/src/native.rs`). A built-in without an
implementation fails the tests and stops the VM at startup. Built-ins named
`std::native::...` are the standard library's intrinsics (see below).

### The standard library

The standard library is written in Aja (`crates/frontend/src/stdlib/`), built into the
binary, and imported like any module, by paths starting with `std`. So far
it has `std::channel`, `std::collections`, `std::env`, `std::io`, `std::fs`, `std::http`, `std::math`, `std::net`, `std::random`, `std::raylib`, `std::task`, `std::testing`, and `std::time`.

#### `std::channel`

```rust
import std::channel;
import std::task;

fn main() {
    let (tx, rx) = channel::new(16);
    task::scope(fn(s) {
        s.spawn(fn() {
            for i in 0..5 {
                let _ = tx.send(i * i);
            }
            tx.close();
        });
        for n in rx {
            println("{n}");      // 0 1 4 9 16
        }
    });
}
```

| `std::channel` | Does |
|----------------|------|
| `new(capacity)` | `(Sender<T>, Receiver<T>)`: a channel holding up to `capacity` values |
| `tx.send(value)` | `Result<void, Closed<T>>`: waits while the channel is full; fails, giving the value back in `Closed { value }`, if it is closed |
| `rx.recv()` | `Option<T>`: the oldest value, waiting for one; `None` once the channel is closed and empty |
| `rx.try_recv()` | `Option<T>`: the oldest ready value, or `None` immediately if empty, even if still open |
| `for v in rx` | Each value as it arrives, until the channel is closed and empty |
| `tx.close()` | Nothing more will be sent; receivers get what is left, then `None` |

- **Waiting blocks only the task that waits.** With capacity 0, a channel
  holds nothing: `send` waits until a receiver has taken the value, so the
  two tasks meet.
- **Any number of tasks can use either end.** Each value goes to one
  receiver, in the order sent.
- **Closing is explicit**, and the sender's job. A receiver of a channel
  that nobody closes waits for good; if every task ends up waiting like
  that, the program stops with a deadlock that says where each task waits.
- **A value sent can't reach a `var` of the sender**, as with a task's
  function: a compile error where the code shows it, an error when sent
  otherwise. Values that never change are shared, not copied, however big.
- Sometimes the type of the values can't be told from the first use; then
  write it: `let (tx, rx): (channel::Sender<str>, channel::Receiver<str>) = channel::new(8);`.

#### `std::env`

```rust
import std::env;

fn main() {
    // aja serve.aja 9000  ->  port 9000
    let port = env::args().first().and_then(fn(a) { a.parse_int() }).unwrap_or(8080);
    let host = env::get("HOST").unwrap_or("127.0.0.1");
    println("{host}:{port}");
}
```

| `std::env` | Does |
|------------|------|
| `args()` | `List<str>`: the arguments after the file being run; `aja serve.aja 9000 -v` gives `["9000", "-v"]` |
| `get(name)` | `Option<str>`: the environment variable `name`, or `None` if it isn't set or isn't UTF-8 |

- Everything after the file belongs to the program, flags included, so
  `aja` never reads them as its own.
- It's `get`, not `var`, since `var` is a keyword.

#### `std::collections`

```rust
import std::collections::{Map, Set};

fn main() {
    var counts = Map::new();
    for w in "a b a c a".words() {
        counts = counts.update(w, fn(n) { Some(n.unwrap_or(0) + 1) });
    }
    println(counts.get("a"));              // Some(3)
    for (word, n) in counts { println("{word}: {n}"); }

    let seen = Set::from([3, 1, 3]);
    println(seen.contains(1), seen.len());  // true 2
}
```

| `Map<K: Hash, V>` | Does |
|-------------------|------|
| `Map::new()`, `Map::from(pairs)` | An empty map, or one of a list of `(key, value)` pairs (a repeated key gets its last value) |
| `len()`, `is_empty()`, `contains_key(k)` | |
| `get(k)` | `Option<V>` |
| `insert(k, v)`, `remove(k)` | A new map, with `k` given `v`, or without `k` |
| `update(k, f)` | A new map where `f(get(k))` decides: `Some(v)` stores `v`, `None` removes `k` |
| `keys()`, `values()`, `to_list()` | `List<K>`, `List<V>`, `List<(K, V)>`, in the map's order |
| `iter()` | `Iter<(K, V)>`, so `for (k, v) in m` works |
| `map_values(f)`, `filter(f)`, `merge(other)` | A new map; `merge` takes `other`'s value for a key both have |

| `Set<T: Hash>` | Does |
|----------------|------|
| `Set::new()`, `Set::from(values)` | |
| `len()`, `is_empty()`, `contains(v)` | |
| `insert(v)`, `remove(v)` | A new set |
| `union(other)`, `intersection(other)`, `difference(other)`, `is_subset(other)` | |
| `to_list()`, `iter()` | The values, in the set's order |

`SortedMap<K: Ord, V>` and `SortedSet<T: Ord>` have the same methods, keep
their keys in order (so they go over them, and print them, from smallest to
largest), and add:

| `SortedMap` / `SortedSet` | Does |
|---------------------------|------|
| `first()`, `last()` | The entry (or value) with the smallest or largest key, as an `Option` |
| `range(start, end)` | The entries (or values) with keys from `start` up to, but not including, `end`, in order, as a `List` |

```rust
let by_time = SortedMap::from([(30, "c"), (10, "a"), (20, "b")]);
println(by_time.first());                       // Some((10, "a"))
for (t, e) in by_time.range(15, 35) { ... }     // 20 b, then 30 c
```

- **Maps and sets never change**, like lists: `m = m.insert(k, v)` on a
  `var`. Each is a hash array mapped trie (`crates/runtime/src/hamt.rs`), so a new
  version shares all but a handful of nodes with the old one, and
  inserting, removing, and looking up take a few steps whatever the size.
- **Keys must be `Hash`** (see [Bounds](#generics)): ints, strings, bools,
  and structs, enums, tuples, lists, maps, and sets made of them, but not
  floats or functions. `Map<float, int>` is a compile error that says why.
- **There is no `m[k]`**: a missing key is an ordinary thing, not a bug, so
  `get` returns an `Option`.
- **Order:** entries come in an order decided by their keys' hashes, the
  same on every run, but not one to rely on; `m.keys().sort()` when order
  matters. Maps and sets print as `{"a": 1, "b": 2}` and `{1, 2}`.
- **`==` compares contents**: maps with the same keys and values are equal
  however they were built, and hash the same, so a `Set<Set<int>>` holds
  each set once. Maps and sets aren't `Ord`; sorted maps and sets are,
  entry by entry in key order, as lists of pairs would be.
- **Use `Map` and `Set` unless order matters.** The sorted ones are
  weight-balanced binary trees (`crates/runtime/src/sorted.rs`), whose steps take
  about log₂ n comparisons, and need `Ord` keys rather than `Hash` ones.

#### `std::io`


```rust
import std::io;

fn main() -> Result<void, io::Error> {
    let out = io::stdout();
    out.write("What's your name? ")?;
    match io::stdin().read_line()? {
        Some(name) => out.write_line("Hello, " + name + "!"),
        None => out.write_line("Goodbye!"),
    }
}
```

| `std::io`                          | Does |
|------------------------------------|------|
| `stdin()`, `stdout()`, `stderr()`  | A `Reader` or `Writer` for the standard streams |
| `reader.read_line()`               | `Result<Option<str>, Error>`: the next line without its `\n` or `\r\n`, or `None` at the end of input |
| `reader.lines()`                   | `Iter<Result<str, Error>>`: each line left, for a `for` loop; a failed read is the last value |
| `reader.read_to_string()`          | `Result<str, Error>`: everything left |
| `writer.write(text)`, `writer.write_line(text)` | `Result<void, Error>` |
| `writer.flush()`                   | Write out buffered output now |
| `Error { kind, message }`, `ErrorKind` | Why an operation failed: `NotFound`, `PermissionDenied`, `InvalidData`, `BrokenPipe`, `AlreadyExists`, `NotADirectory`, `IsADirectory`, `DirectoryNotEmpty`, `InvalidInput`, the network's kinds (see [`std::net`](#stdnet)), or `Other` |

- Everything that can fail returns a `Result`. **`main` can return a
  `Result`**, so `?` works there: if it returns an `Err`, the program prints
  `error: main returned an error: ...` and exits with a failure status.
- `stdout()` shares its buffer with `print` and `println`, so output comes
  out in order. Reading standard input flushes standard output first, so a
  prompt written without a newline shows before the program waits.
- I/O blocks. There will be no separate asynchronous API; concurrency is to
  come from green threads.

#### `std::fs`

```rust
import std::fs;
import std::io;

fn main() -> Result<void, io::Error> {
    fs::write("notes.txt", "one\ntwo\n")?;
    for line in fs::read_lines("notes.txt")? {
        println(line);
    }
    fs::remove_file("notes.txt")
}
```

| `std::fs`                                  | Does |
|--------------------------------------------|------|
| `read_to_string(path)`                     | `Result<str, io::Error>`: the whole file, which must be UTF-8 |
| `read_lines(path)`                         | `Result<List<str>, io::Error>`: its lines, without `\n` or `\r\n` |
| `write(path, text)`, `append(path, text)`  | Replace or add to a file's text, creating it if needed |
| `copy(from, to)`, `rename(from, to)`       | Copy a file; move a file or directory |
| `remove_file(path)`                        | Delete a file |
| `read_dir(path)`                           | `Result<List<str>, io::Error>`: the names in a directory, sorted |
| `create_dir(path)`, `create_dir_all(path)` | Make a directory (and, with `_all`, its missing parents) |
| `remove_dir(path)`, `remove_dir_all(path)` | Delete an empty directory, or one and everything in it |
| `exists(path)`, `is_file(path)`, `is_dir(path)` | `bool`, never failing |
| `size(path)`                               | `Result<int, io::Error>`: a file's size in bytes |
| `watch(path)`                              | `Result<Watcher, io::Error>`: a watcher of a file, or of a directory and everything under it |
| `watcher.next()`                           | `Option<List<Change>>`: what changed since the last call, waiting until something has; `None` once closed |
| `for changes in watcher`, `watcher.close()` | Each batch of changes, until the watcher is closed |

- Paths are `str`s, relative to the working directory. Errors are
  `io::Error`s whose message names the path: `could not read 'notes.txt':
  no such file or directory`.
- Each function opens and closes the file itself, so there are no file
  handles to close. Reading a file a piece at a time can come with
  handles once there's a way to be sure they get closed.
- **Watching:** a `Change` is a `path`, starting with the watched path,
  and a `kind`: `ChangeKind::Created`, `Modified`, or `Removed`; it shows
  as `modified docs/index.md`. Each path comes once in a batch, its changes
  since the last one made into one. Waiting in `next` blocks only its task,
  so a server can watch its files in a task of its own:

  ```rust
  for changes in fs::watch("docs")? {
      for c in changes { println("{c}"); }
  }
  ```

  A watcher has a thread that looks over its files every 200 ms, comparing
  each one's modification time and size, so a change takes up to that long
  to be seen, and watching a large tree costs a look at every file in it
  that often. (The operating systems' own change notifications can replace
  this later without changing the API.) See
  [examples/fs/watch.aja](examples/fs/watch.aja).
- Underneath, the library calls a few **intrinsics** in the module
  `std::native` (`read_line`, `write`, `flush`, ...), in
  `crates/frontend/src/stdlib/native.aja`. Only the standard library can import it.
  Intrinsics take and return only `int`, `float`, `bool`, `str`, `void`,
  and lists of those, so a backend implements them without knowing Aja's
  types; one
  that can fail records a status, which the library turns into a `Result`.
- **Native code is declared in Aja.** The prelude and standard library can
  declare `native fn len(self) -> int;` (a function with no body, which each
  backend implements, in `crates/runtime/src/native.rs` for the VM, under the name it
  is compiled as, such as `List::len`) and `native struct List<T>;` (a type
  whose values only native functions make). A test checks that the VM
  implements every one. Programs can't declare either.
- To add a module, write `crates/frontend/src/stdlib/<name>.aja` and list it in `MODULES`
  in `crates/frontend/src/stdlib/mod.rs`.

#### `std::http`

```rust
import std::http::{Request, Response};
import std::http;
import std::io;
import std::net;

fn main() -> Result<void, io::Error> {
    let listener = net::listen("127.0.0.1:8080")?;
    http::serve(listener, fn(req: Request) -> Response {
        match (req.method, req.path) {
            ("GET", "/hello") => {
                let name = req.query.get("name").unwrap_or("stranger");
                Response::text(200, "Hello, {name}!\n")
            }
            ("POST", "/echo") => Response::text(200, req.body),
            _ => Response::text(404, "no page at {req.path}\n"),
        }
    });
    Ok(void)
}
```

| `std::http` | Does |
|-------------|------|
| `serve(listener, handler)` | Answer each request with `handler: (Request) -> Response`, a task per connection; returns once the listener is closed |
| `serve_with(listener, options, handler)` | The same, with `Options { timeout, max_body }` (`Options::default()`: 10 seconds, 1 MB) |
| `Request { method, path, query, version, headers, body, peer }` | `path` and `query` are decoded; `headers` is a `Map` by lower-case name; `req.header(name)` matches any case |
| `Response::text(status, body)`, `html(status, body)`, `new(status, body)`, `redirect(to)` | A response; `res.with_header(name, value)` adds a header, `res.header(name)` reads one |
| `get(url)`, `post(url, content_type, body)`, `send(method, url, headers, body)` | `Result<Response, io::Error>`: a request to an `http://` URL, whatever the status |
| `reason(status)` | `"Not Found"` for 404 |
| `percent_encode(s)`, `percent_decode(s)`, `parse_query(q)`, `encode_query(pairs)` | URL encoding, for queries, paths, and posted forms |

- **The handler runs in each connection's task**, so, as for any task, it
  can't use a `var` of the code that called `serve`. To share state, one
  task owns it and the handler sends it requests over a channel (see
  [examples/net/http_server.aja](examples/net/http_server.aja)).
- **The server handles the protocol:** keep-alive and pipelined requests,
  `Content-Length` and chunked bodies, `Expect: 100-continue`, and `HEAD`
  (the handler sees `"HEAD"`, and the body it gives isn't sent). It
  answers requests it can't read itself: 400 for malformed ones and text
  that isn't UTF-8, 408 when a read takes longer than the timeout, 413
  past `max_body`, 431, 501 for transfer encodings other than chunked,
  and 505 for versions other than 1.0 and 1.1. A connection that sends
  nothing for the timeout is closed without one.
- **It sets `Content-Length` and `Connection`**, ignoring them among the
  handler's headers, and turns line breaks in header names and values
  into spaces, so a value can't add a header.
- **To stop a server**, close its listener from another task: `serve`
  stops accepting, cancels the connections still open, and returns.
- **The client** sends `Connection: close` and reads the response to its
  end, with 30 seconds for each read and write. It doesn't follow
  redirects. A URL it can't use fails with `InvalidInput`, and a response
  it can't read with `InvalidData`. There is no TLS, so no `https://`.
- Bodies are text, which must be UTF-8, until there is a bytes type.

#### `std::math`

Floating-point functions and constants. Angles are in radians. No C headers
or extra linker flags are needed.

```aja
import std::math;

fn main() {
    let angle = math::radians(30.0);
    let x = 10.0 * math::cos(angle);
    let y = 10.0 * math::sin(angle);
    println(math::hypot(x, y));              // radius
    println(math::degrees(math::atan2(y, x))); // angle in degrees
}
```

| `std::math` | Names |
|---|---|
| Constants | `PI`, `TAU` (2π), `E`, `SQRT_2` |
| Angles | `radians(degrees)`, `degrees(radians)` |
| Trigonometry | `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2(y, x)`, `sinh`, `cosh`, `tanh` |
| Roots and powers | `sqrt`, `cbrt`, `hypot(x, y)`, `pow(base, exponent)`, `exp` |
| Logarithms | `ln`, `log(x, base)`, `log2`, `log10` |
| Magnitude and rounding | `abs`, `floor`, `ceil`, `round` (halves away from zero), `trunc` (toward zero) |
| Bounds | `min(a, b)`, `max(a, b)`, `clamp(x, low, high)` |
| Linear interpolation | `lerp(a, b, t)` gives `a` at 0, `b` at 1, and extrapolates outside that interval |

#### `std::net`

```rust
import std::io;
import std::net;
import std::task;

fn echo(conn: net::TcpStream) -> Result<void, io::Error> {
    defer conn.close();
    for line in conn.lines() {
        conn.write_line(line?)?;
    }
    Ok(void)
}

fn main() -> Result<void, io::Error> {
    let listener = net::listen("127.0.0.1:7000")?;
    task::scope(fn(s) {
        while true {
            match listener.accept() {
                Ok(conn) => { s.spawn(fn() { echo(conn) }); }
                Err(e) => println(e.message),
            }
        }
    });
    Ok(void)
}
```

| `std::net` | Does |
|------------|------|
| `listen(addr)` | `Result<TcpListener, io::Error>`; port 0 picks a free port |
| `connect(addr)` | `Result<TcpStream, io::Error>`, looking up a name first if there is one |
| `listener.accept()` | `Result<TcpStream, io::Error>`, waiting for the next connection |
| `stream.read_line()`, `stream.lines()`, `stream.read_to_string()` | As on `io::Reader`; the end is when the other end finishes sending |
| `stream.read(n)` | `Result<str, io::Error>`: the next `n` bytes, waiting for all of them (fewer only if the other end finishes, `""` at the end), for a length known in advance such as an HTTP `Content-Length` |
| `stream.read_bytes(n)` | `Result<Array<u8>, io::Error>`: the same, as bytes, for binary data or data that may cut a character in two (HTTP's chunked bodies: `append` the pieces to a `Buffer<u8>`, then decode the whole) |
| `stream.read_to_end()` | `Result<Array<u8>, io::Error>`: everything until the other end finishes, as bytes (none once everything is read) |
| `stream.write(text)`, `stream.write_line(text)` | `Result<void, io::Error>`, returning once all of it is sent |
| `stream.write_bytes(bytes)` | `Result<void, io::Error>`: sends an `Array<u8>`, any bytes at all, returning once all of them are sent; `freeze()` a `Buffer<u8>` to send what was built in it, without copying |
| `stream.close_write()` | Tell the other end nothing more is coming, while still reading |
| `set_timeout(Option<Duration>)` | On both: the longest each accept, read, or write may wait; past it, it fails with `TimedOut` |
| `local_addr()`, `stream.peer_addr()`, `close()` | On both; addresses are `str`s like `"127.0.0.1:7000"` |

- **Each operation blocks only its task.** Sockets are non-blocking
  underneath: one that isn't ready parks its task with a poller (epoll,
  kqueue, or IOCP, through the `polling` crate), and the other tasks run.
  So a server gives each connection a task, written as plain code.
  Connecting runs on a thread of its own, since it can't be done without
  blocking.
- **Streams carry text**, which must be UTF-8. Reads are buffered, so a
  line or character that arrives in pieces comes out whole. Text that
  isn't UTF-8 fails with `InvalidData`, but is taken off the stream all
  the same, so the connection can still be used (to answer with an
  error, say). `read_bytes` and `read_to_end` read bytes, and
  `write_bytes` sends them, as an `Array<u8>`, for binary data. Text and
  bytes share the stream's buffers, so they can be mixed and keep their
  order. TCP keeps no boundaries between writes: a protocol of binary
  messages sends each one's length first, and the reader reads that many.
- Errors are `io::Error`s naming the address, with the kinds
  `ConnectionRefused`, `ConnectionReset`, `AddrInUse`, `AddrNotAvailable`,
  `NotConnected` (a closed socket), and `TimedOut`. Closing a socket wakes
  any task waiting on it, with `NotConnected`.
- **Timeouts:** `s.set_timeout(Some(Duration::from_secs(10)))` limits how
  long each accept, read, or write on `s` may take (`None` removes the
  limit). The limit is on the whole call, so a `read_line` must have its
  whole line in time, and a client sending a byte at a time can't keep it
  waiting forever. A call that takes longer fails with `TimedOut`; what
  did arrive stays to be read. Connecting has no timeout yet.
- Sockets stay open until closed, or until the program ends. See
  [plans/net.md](plans/net.md) for what comes next.

#### `std::random`

```aja
import std::random;

fn main() {
    random::seed(42);  // omit for a different sequence on each run
    let die = random::int(1, 7);
    let deck = random::shuffle(["ace", "king", "queen"]);
    println(die, deck, random::choice(deck));
}
```

| `std::random` | Does |
|---|---|
| `seed(value: int)` | Restart the program's pseudorandom sequence. |
| `int(low: int, high: int) -> int` | Choose uniformly from `low..high`, **excluding** `high`. Stops the program if `low >= high`. |
| `float() -> float` | A value from 0.0 inclusive to 1.0 exclusive. |
| `bool() -> bool` | Equally likely to be `true` or `false`. |
| `choice<T>(items: List<T>) -> Option<T>` | Choose a position uniformly, or return `None` for an empty list. |
| `shuffle<T>(items: List<T>) -> List<T>` | Return a shuffled list, leaving the original intact. |

The VM and compiled programs use SplitMix64. The same seed and call order
give the same sequence. Tasks share one stream, so scheduling can affect
which task gets each draw. Use it for games and simulations, not secrets.

#### `std::raylib`

Import the [Raylib bindings](crates/frontend/src/stdlib/raylib.aja) and link
with `aja run -lraylib main.aja` or `aja build -lraylib main.aja`. Only programs
that import the module need Raylib. See [Calling C](#calling-c) for setup.

```rust
import std::raylib;

fn main() {
    raylib::InitWindow(640, 360, "Follow the mouse");
    defer raylib::CloseWindow();
    raylib::SetTargetFPS(60);
    while !raylib::WindowShouldClose() {
        let point = raylib::GetMousePosition();
        let down = raylib::IsMouseButtonDown(raylib::MOUSE_BUTTON_LEFT);
        raylib::BeginDrawing();
        raylib::ClearBackground(raylib::RAYWHITE);
        raylib::DrawCircleV(point, 24.0, if down { raylib::RED } else { raylib::BLUE });
        raylib::EndDrawing();
    }
}
```

Functions and constants keep their Raylib names, so you can also write
`import std::raylib::{DrawText, GOLD};`. Coordinates for `DrawCircle` and
other integer APIs are `i32`. Like Raylib's C API, the floating-point
arguments, results and struct fields are `f32`, except `GetTime` and
`WaitTime`, which are `double`s in C and `float`s here. Float literals become
`f32`s where one is expected; convert a `float` with `x.to_f32()`. Use
`vec2(x, y)` and `rect(x, y, width, height)` for `Vector2` and `Rectangle`
arguments. In `f32`, `Vector2`, `Vector3`, `Vector4`, `Rectangle`, `Ray`,
`BoundingBox` and `Camera2D` are small enough to be stored inline. `GetMousePosition()`
returns a `Vector2` directly. `rgb` and `rgba`
make a `Color` from `u8` channels.

The module covers window management, frame timing, 2D shapes, curves,
text, blending, clipping, collision tests, random numbers, keyboard,
mouse, touch and gamepad input, 2D and 3D cameras, textures, offscreen
drawing and audio. A [bundled C adapter](crates/frontend/src/stdlib/aja_raylib.h)
keeps the pointers in meshes, models, shaders, animation clips, sounds and music on the C
side. It uses `raylib.h` and `rlgl.h` from the same installation. The bindings
have been tested with Raylib 5.5 and 6.2.

The [render texture example](examples/raylib/texture.aja) uses a `Camera2D`
containing two `Vector2` values and a returned `RenderTexture2D` with nested
texture handles. Load textures after `InitWindow`. Pair `LoadTexture` with
`defer raylib::UnloadTexture(texture);` and `LoadRenderTexture` with
`defer raylib::UnloadRenderTexture(target);` before closing the window.
Copies refer to the same GPU resource. Unload it once, and don't unload
the render target's `texture` or `depth` attachments separately.

**3D scenes.** `camera3d(position, target, fovy)` makes a perspective camera
with Y up and a vertical field of view in degrees. For orthographic projection,
set `projection: raylib::CAMERA_ORTHOGRAPHIC` in a `Camera3D` and use `fovy`
for the view height in world units. Draw 3D primitives and billboards between
`BeginMode3D` and `EndMode3D`, then draw screen-space labels and controls.

```rust
import std::raylib;
import std::raylib::vec3;

fn main() {
    raylib::InitWindow(800, 600, "Aja 3D");
    defer raylib::CloseWindow();
    raylib::SetTargetFPS(60);
    let center = vec3(0.0, 1.0, 0.0);
    let camera = raylib::camera3d(vec3(5.0, 4.0, 5.0), center, 45.0);
    while !raylib::WindowShouldClose() {
        raylib::BeginDrawing();
        raylib::ClearBackground(raylib::RAYWHITE);
        raylib::BeginMode3D(camera);
        raylib::DrawGrid(10, 1.0);
        raylib::DrawCube(center, 2.0, 2.0, 2.0, raylib::SKYBLUE);
        raylib::DrawCubeWires(center, 2.0, 2.0, 2.0, raylib::DARKBLUE);
        raylib::EndMode3D();
        raylib::EndDrawing();
    }
}
```

The [interactive ripple field](examples/raylib/scene3d.aja) uses
`GetScreenToWorldRay` and `GetRayCollisionBox` to highlight the nearest
column under the pointer. Drag to orbit, scroll to zoom, and press Space
to pause. Use `GetWorldToScreen` for the opposite direction, for example
to position a text label above a 3D object.

**Models, meshes, shaders and animation.** Run the [Flutter example](examples/raylib/models.aja)
from the repository root so Raylib can find the [skinned glTF model](examples/raylib/butterfly.gltf)
and [fragment shader](examples/raylib/glow.fs). Press Space to pause the wings.

```sh
aja run -lraylib examples/raylib/models.aja
```

Load resources after `InitWindow` and `defer CloseWindow()` so their `defer`s
run first. Copies of a `Model`, `Mesh`, `Shader` or `ModelAnimations` share
one handle. Unloading invalidates all copies. Repeated unloads are harmless;
`CloseWindow` releases any remaining handles. Use `IsModelValid`, `IsMeshValid`,
`IsShaderValid` and `GetAnimationCount` to check for load failures.

```rust
// Inside main, after opening the window:
let path = "examples/raylib/butterfly.gltf";
let model = raylib::LoadModel(path);
defer raylib::UnloadModel(model);
let clips = raylib::LoadModelAnimations(path);
defer raylib::UnloadModelAnimations(clips);
assert(raylib::IsModelAnimationValid(model, clips, 0));
let frames = raylib::GetAnimationFrameCount(clips, 0);

// In the drawing loop, between BeginMode3D and EndMode3D:
let t = raylib::GetTime();
let frame = ((t - t.floor()) * frames.to_float()).to_int().to_i32();   // GetTime is a double
assert(raylib::UpdateModelAnimation(model, clips, 0, frame));
raylib::DrawModel(model, raylib::vec3(0.0, 0.0, 0.0), 1.0, raylib::WHITE);
```

- **Models:** `LoadModel(path)` uses the formats enabled in your Raylib build.
  `DrawModelEx` adds a rotation axis, angle in degrees and per-axis scale.
  `DrawModelWires` and `DrawModelWiresEx` draw wireframes. Use
  `GetModelBoundingBox` for the bounds in model space.
- **Meshes:** use `GenMeshCube`, `GenMeshPlane`, `GenMeshSphere`, or pass a
  `List<Vertex>` to `MeshFromTriangles`. Each vertex has `position`, `normal`,
  `uv` and `color`. Supply three vertices per triangle, counterclockwise as
  seen from the front. Empty or incomplete triangle lists give an invalid mesh.
  `MeshFromArrays(positions, normals, texcoords, colors)` takes each attribute
  as an [`Array`](#buffers-and-arrays) and uploads it in one copy; any but the
  positions can be empty. An empty attribute takes no memory, and shaders
  that read it see Raylib's defaults: normals of (0, 0, 1), zero texture
  coordinates and white vertices. Build them in `Buffer`s and `freeze` them, on another task
  if you like.
  `LoadModelFromMesh(mesh)` **transfers ownership**: unload the returned model,
  or use `UnloadMesh` if you never transfer the mesh.
- **Shaders:** `LoadShader(vs, fs)` reads files; `LoadShaderFromMemory(vs, fs)`
  accepts GLSL strings. Pass `""` for one stage to use Raylib's default.
  Use `BeginShaderMode`/`EndShaderMode` for drawing or `SetModelShader` to
  assign a shader to all of a model's materials. Unloading the shader restores
  those materials to the default shader. Look up a uniform once with
  `GetShaderLocation` (`-1` if missing), then use `SetShaderFloat`, `SetShaderInt`,
  `SetShaderVec2`, `SetShaderVec3`, `SetShaderVec4`, `SetShaderValueMatrix` or
  `SetShaderValueTexture` with its GLSL type.
- **Skeletal animation:** a `ModelAnimations` handle owns all clips loaded
  from a file. Clip and frame indices are zero-based `i32` values. Query the
  frame count at runtime: Raylib versions can sample the same clip at different
  rates. `UpdateModelAnimation` returns `false` for incompatible skeletons,
  invalid handles or out-of-range indices. The example loops its one-second clip.

**Audio.** Call `InitAudioDevice()` after `InitWindow` (or without a window)
and `defer raylib::CloseAudioDevice();` before loading anything. Closing the
device unloads every sound and music stream still loaded. Without a device,
loading returns an invalid handle and playing it does nothing.

- **Sounds** are short effects held in memory. `LoadSound(path)` reads a WAV,
  OGG, MP3, FLAC or QOA file. `LoadSoundFromSamples(samples, sample_rate)`
  builds one from an `Array<f32>` of mono samples between -1 and 1, so a game
  can synthesize its effects with no audio files. Use `PlaySound`, `StopSound`,
  `PauseSound`, `ResumeSound` and `IsSoundPlaying`. Playing a sound that is
  already playing restarts it.
- **Music** streams from its file: `LoadMusicStream(path)`, then
  `PlayMusicStream` and `UpdateMusicStream` once per frame. Streams loop unless
  `SetMusicLooping(music, false)`. `SeekMusicStream`, `GetMusicTimeLength` and
  `GetMusicTimePlayed` work in seconds.
- **Controls:** `SetSoundVolume`/`SetMusicVolume` take 0 to 1,
  `SetSoundPitch`/`SetMusicPitch` a positive speed factor (1 is normal), and
  `SetSoundPan`/`SetMusicPan` -1 (left) to 1 (right) with 0 centered on both
  Raylib 5.5 and 6.2. `SetMasterVolume` scales everything.

Sounds and music use the same handles as meshes: copies share one, and
unloading it invalidates every copy. The [audio example](examples/raylib/audio.aja)
plays a synthesized scale and noise bursts. With an audio device, run its
test with `cargo test -p aja --test aot raylib_audio -- --ignored`.

With Raylib installed and a graphical session available, run the native resource
test with `cargo test -p aja --test aot raylib_resources -- --ignored`.

#### `std::task`

```rust
import std::task;

fn main() {
    let total = task::scope(fn(s) {
        let a = s.spawn(fn() { fib(30) });
        let b = s.spawn(fn() { fib(31) });
        a.join() + b.join()
    });
    println("{total}");
}
```

| `std::task` | Does |
|-------------|------|
| `scope(fn(s) { ... })` | Run the function with a new `Scope`, then wait for every task spawned in it; gives what the function returned |
| `s.spawn(f)` | Start `f` as a task in the scope, giving a `Task<T>` |
| `t.join()`, `t.try_join()` | Wait for the task, and give its value; `try_join` gives an `Option`, `None` if it was cancelled |
| `s.cancel()` | Stop every task in the scope, and in the scopes they opened |

- **Tasks are green threads** that the runtime switches between on its
  own. A compiled program (`aja build`, `aja run`) runs them on one OS
  thread per core, so tasks run in parallel (`AJA_THREADS` sets how
  many threads); the VM (`aja FILE`, `aja test`) runs them all on one,
  in an order that is the same every run. Waiting (`join`, `sleep`, a socket) blocks only the
  task that waits. Tasks running at once print in whatever order they
  get there.
- **No task outlives its scope:** `scope` returns only once every task in
  it has finished, so nothing a task does happens after the code that
  started it has moved on.
- **A `var` belongs to one task.** A spawned function can't use a `var` of
  the task spawning it, or a function that does, so no two tasks can ever
  change one at once. Give a task copies with `let`, and get results back
  from `join`, or send them over a [channel](#stdchannel):

  ```rust
  var total = 0;
  task::scope(fn(s) {
      s.spawn(fn() { total = total + 1; });   // error: 'total' is a `var`
  });
  let parts = task::scope(fn(s) {
      [1, 2, 3].map(fn(n) { s.spawn(fn() { n * n }) }).map(fn(t) { t.join() })
  });
  ```

  What the checker can see is a compile error. A function that reaches a
  `var` some other way (passed in as a parameter, say) stops the program
  when it is spawned. Immutable values, however big, are shared freely,
  and a task's own `var`s are its to use, and to give back once it has
  finished. To share state, one task owns it and the others send it
  requests (see [examples/channels.aja](examples/channels.aja)).
- **Cancelling** stops each task at its next call, loop iteration, or
  wait. On the way out it runs the code it deferred with `defer`, so
  connections and the like get closed:

  ```rust
  task::scope(fn(server) {
      server.spawn(fn() { accept_forever(listener, server) });
      wait_for_shutdown();
      server.cancel();   // every connection's `defer conn.close()` runs
  });
  ```

  Deferred code that is already running when the cancel comes runs to its
  end first. The code that called `scope` isn't one of its tasks, so it
  carries on. A cancelled task has no value: `join` on it stops the
  program, so use `try_join` where a task might have been cancelled. Tasks
  spawned in a cancelled scope never start.
- **A runtime error in a task stops the program**, like one anywhere else,
  with the chain of `spawn` calls that led to the task in its trace. A
  deadlock (every task waiting on another) stops it too, saying what each
  task waits for and where.

#### `std::testing`

Assertions for [tests](#tests). Each failure points at the assertion, not
at the library, and shows the values it compared.

```rust
import std::testing::{assert_eq, assert_ne, fail};

test "parsing" {
    assert_eq("42".parse_int(), Some(42));
    assert_ne("4 2".parse_int(), Some(42));
    match "x".parse_int() {
        Some(n) => fail("parsed 'x' as {n}"),
        None => {}
    }
}
```

| Function | What it does |
|---|---|
| `assert_eq(actual, expected)` | Fails unless the two are equal (`==`), showing both: `expected: 4` / `found: 5`. Takes any `Eq` type. |
| `assert_ne(actual, unexpected)` | Fails if the two are equal, showing the value. |
| `fail(message)` | Fails with `message`: for a branch a test reaches only when what it checks is wrong. |

They work outside tests too: in a program, a failed assertion stops it
with the same error.

#### `std::time`

```rust
import std::time::{Duration, Instant};
import std::time;

fn main() {
    let start = Instant::now();
    time::sleep_for(Duration::from_millis(250));
    println("took {start.elapsed()}");    // took 250.1ms
}
```

| `std::time` | Does |
|-------------|------|
| `Duration::from_nanos(n)`, `from_micros`, `from_millis`, `from_secs`, `from_secs_float(1.5)`, `zero()` | A span of time |
| `d.as_nanos()`, `as_micros()`, `as_millis()`, `as_secs()` | `int`, rounded towards zero; `as_secs_float()` gives a `float` |
| `d.add(other)`, `sub(other)`, `mul(n)`, `div(n)`, `abs()` | A new `Duration` |
| `d.is_zero()`, `d.is_negative()` | |
| `Instant::now()` | The moment it is now, on a clock that only goes forward |
| `i.elapsed()`, `i.since(earlier)` | The `Duration` from then until now, or from `earlier` until `i` |
| `i.add(d)`, `i.sub(d)` | The `Instant` `d` later or earlier |
| `sleep_for(d)`, `sleep_until(instant)` | Pause the calling task (only it), while other tasks run |

- A `Duration` is a whole number of nanoseconds in an `int`, so it reaches
  about 292 years, and can be negative (`a.since(b)` when `a` came first).
  Sleeping for a negative duration, or until a moment that has passed,
  returns straight away.
- Durations and instants compare with `<`, `==`, and the rest. Durations
  show in the largest unit they have one of, with up to three decimals:
  `1.5s`, `250ms`, `12.345µs`, `800ns`.
- An `Instant` means nothing on its own, only next to another from the same
  run. There is no calendar time yet; `clock()` still gives milliseconds
  since 1970.
- `sleep_for` isn't `sleep` because the built-in `sleep(ms)` has that name.

## Architecture

```
files ──► Loader ──► Lexer ──► Parser ──► Resolver ──► AST ──► Type checker ──► Compiler ──┬─► Bytecode VM
          module/    lexer.rs  parse.rs   module/      ast/    check/           vm/compile.rs │   vm/mod.rs
                                                                                              └─► Cranelift ──► native executable
                                                                                                  aot/codegen.rs
```

| Path                  | Role |
|-----------------------|------|
| `crates/aja/src/main.rs`         | CLI (clap): `run`, `build`, `check`, `repl` |
| `crates/frontend/src/token.rs`        | Token definitions |
| `crates/frontend/src/lexer.rs`        | Hand-written lexer; tracks line/column for errors |
| `crates/frontend/src/parse.rs`        | Recursive-descent parser (plus unit tests) |
| `crates/frontend/src/ast/`            | AST nodes (`Definition`, `Statement`, `Expression`) and `Type` |
| `crates/frontend/src/module/`         | Modules: the loader reads the file being run and every module it imports, rejecting cycles; `resolve.rs` gives each definition a module-qualified name (`geo::shapes::area`), rewrites every use to it, and checks that items used across modules are `pub`. The result is one program for the checker and backends |
| `crates/frontend/src/check/`          | Static type checker with local type inference; `data.rs` checks structs, enums, and `match` exhaustiveness, and `methods.rs` checks `impl` blocks and method calls |
| `crates/frontend/src/builtins.rs`     | Built-in function signatures, shared by the checker and backends, including the standard library's intrinsics (`std::native`) |
| `crates/frontend/src/stdlib/`         | The standard library, written in Aja and built into the binary (`io.aja` is `std::io`, `fs.aja` is `std::fs`) |
| `crates/frontend/src/prelude.aja`, `crates/frontend/src/prelude.rs` | The prelude (`Option`, `Result`, and their methods), written in Aja and built into the binary. Locations in it are marked as the prelude's, so errors in code it calls point at the right file |
| `crates/runtime/src/bytecode.rs`  | The instruction set and compiled functions (`Proto`) |
| `crates/aja/src/vm/compile.rs`   | Compiles the type-checked AST to bytecode |
| `crates/aja/src/vm/mod.rs`       | The VM: call frames, the dispatch loop, runtime errors |
| `crates/runtime/src/value.rs`     | Runtime values |
| `crates/runtime/src/heap.rs`      | Garbage-collected heap for closures, cells, strings, struct and enum values, and lists |
| `crates/runtime/src/scheduler.rs` | Tasks: the run queue, switching, timers, and waiting on sockets |
| `crates/runtime/src/net.rs`       | TCP for `std::net`: the socket table and the poller |
| `crates/runtime/src/list.rs`      | Lists: persistent vectors that share structure between versions |
| `crates/runtime/src/hamt.rs`      | Maps and sets: hash array mapped tries that share structure between versions |
| `crates/runtime/src/sorted.rs`    | Sorted maps and sets: weight-balanced trees that share structure between versions |
| `crates/runtime/src/native.rs`    | Built-in implementations |
| `crates/aja/src/aot/codegen.rs`  | Compiles bytecode to native code with Cranelift, for `aja run` and `aja build` |
| `crates/runtime/src/rt.rs`   | The runtime of a native program: tasks' stacks, and what compiled code calls |
| `crates/diagnostic/src/lib.rs`   | Error rendering (source snippets, carets, help, color), and the source files each location can point into |

The VM is register-based. Each call gets a window of registers holding its
parameters, locals, and temporaries, and instructions name registers
directly. Instructions are typed: the type checker records whether each
operator works on ints, floats, bools, or strings, and the compiler emits,
say, `AddI` or `AddF` accordingly, so the VM never inspects operand types to
decide what to do and has no runtime type checks.

Calls are guaranteed to be tail calls when they're in tail position: the
final expression of a function (including both branches of a final
`if`/`else`) or the value of a `return`, unless code deferred with `defer`
is waiting to run after it. A tail call reuses the current
frame, so tail recursion runs in constant space, like a loop. Other calls
keep their frame until they return. Frames are kept in a growable array, not
on the Rust stack, so deep recursion can't crash the VM. The call stack may
use up to 256 MB (about 1.5 million simple non-tail calls); beyond that the
program stops with a stack overflow error. Error traces list a tail call
like any other call, without mentioning tail calls; the caller it replaced
is no longer on the stack, so it isn't listed.

A closure copies the variables it captures when it is made, which is all an
immutable variable needs. A `var` that a closure captures is stored in a
shared cell instead, and closures copy the cell, so the function and its
closures see each other's assignments. The compiler finds these variables in
a pass over each function before compiling it. A closure that calls itself
through its `let` captures itself, filled in as soon as it is made.

Closures, cells, boxed structs, enums, and strings live on a garbage-collected heap (`crates/runtime/src/heap.rs`). The
collector is generational and non-moving: a minor collection starts from the
registers in use, the globals, the call frames, and the old objects that have
changed since the last collection, marks the young objects reachable from
them, promotes those that survive, and frees the rest at once. A compiled
program gives each task a young heap of its own, which the task collects
alone without stopping any other thread; values that cross to another task
(at `spawn`, `send`, or `join`) are promoted to the old generation first.
Major marking starts when the old generation has doubled since the last
major, with a short stop marking roots; write barriers darken overwritten
values, while slices of the mark run at later stops until one finds no
work left, so cycles (such as a closure that calls itself through
a variable it captures) are freed too. A new version of a list counts only
the nodes it doesn't share with the one it came from, a minor doesn't enter
nodes made before the last collection, and the collector visits a node that
versions share once, so building a list a value at a time stays linear.
String literals are put on the heap once, when the code using them is
loaded, and kept as roots; strings built with `+` are freed once
unreachable. A string may be at most `i32::MAX` bytes; building a longer
one is a runtime error. The VM tests run with the collector in stress mode,
collecting before every allocation, so any value the VM forgets to keep
reachable or remember is caught. With `AJA_GC=trace`, each minor
collection prints its mark, sweep, and drop times, what it promoted, and the
garbage it freed to standard error, each stop for major work its time and
the old generation's size, and each lazy sweep its sweep and drop times.

## Status

**Working:** ints, floats, bools, strings; immutable `let` and mutable
`var` with lexical scoping; functions and first-class closures; `if`/`else` expressions;
`while` loops; `return`; `defer`; recursion, with guaranteed tail calls; arithmetic, comparison, and logical operators;
`for` loops over iterators, ranges, `break` and `continue`; immutable lists
with indexing;
structs, enums with data, and exhaustive `match`; generic functions, structs, and enums,
with `Eq`, `Hash`, and `Ord` bounds; ordering with `<` and `compare` on any `Ord` type; `Option`,
`Result`, and `Ordering` in the prelude, and `?`; methods and associated functions in `impl` blocks;
sorting and searching lists;
modules, with `import` and `pub`; `test` blocks, run by `aja test`; a language server (`aja lsp`); the start of the standard library
(`std::channel`, `std::collections`, `std::env`, `std::io`, `std::fs`, `std::http`, `std::math`, `std::net`, `std::random`, `std::raylib`, `std::task`, `std::testing`, `std::time`); template strings, and methods on strings and
numbers; static type checking with inference inside function bodies; built-ins (`print`, `clock`, `sleep`,
`assert`); a REPL; parser, type checker, and VM unit tests.

**Reserved or partially present, not yet usable:**
- `<-` is lexed but has no grammar.

**Errors:** errors are reported in a rustc-like format and exit with a
non-zero status. Syntax and parse errors point at the offending source:

```
error: expected ';', found 'x'
 --> main.aja:2:12
  |
2 |   let x = 1
  |            ^
  = help: add ';' at the end of the statement
```

Type errors (see [Type checking](#type-checking)) point at the offending
expression, say what was expected and what was found, and suggest close
matches for misspelled names.

Runtime errors, such as division by zero or a failed `assert`, point at the
expression that failed and list the calls that led there (repeated
recursive calls are collapsed):

```
error: division by zero
 --> main.aja:1:23
  |
1 | fn c(x: int) -> int { 100 / x }
  |                       ^^^^^^^
  = note: in function 'c', called at line 2, column 23
  = note: in function 'b', called at line 3, column 20
```

Every AST expression carries a `Span` (`ast::Expr { kind, span }`), and the
compiler records the span each instruction came from, which is how runtime
errors know their location. In the REPL, each input counts as a
new line of the session, so errors in code from an earlier input still point
at that input.

Output is colored when stderr is a terminal; set `NO_COLOR` to disable.
`crates/diagnostic/src/lib.rs` holds the shared renderer.

**Known limitations:**
- The REPL handles one line at a time and can't define top-level functions, structs, or enums.
- There is no `else if`; nest an `if` inside the `else` block instead.
- Only `//` line comments are supported.
- `==` and `!=` bind more loosely than `&&` and `||`, so write
  `(a == b) && (c == d)`.
