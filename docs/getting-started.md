---
order: 1
description: Install Aja, write your first program, and run it.
---

# Getting started

## Install Aja

Aja is built from source with Rust (install it from
[rustup.rs](https://rustup.rs)). In a clone of the repository, run:

```bash
cargo build --release
```

This builds `target/release/aja`. Add its directory to your `PATH`:

```bash
export PATH="$PWD/target/release:$PATH"
```

Compiling programs to executables also needs a C compiler, `cc`, for
linking. On macOS, install the Xcode command line tools
(`xcode-select --install`); on Linux, install `gcc` or `clang`.

With Nix, `nix develop` (or direnv, using the `.envrc`) gives you a
shell with Rust and the other tools needed.

## Your first program

Make a file called `hello.aja`:

```aja
fn main() {
    let name = "world";
    println("Hello, {name}!");
}
```

and run it:

```bash
aja run hello.aja
```

```text
Hello, world!
```

A program starts at its `main` function. `let` names a value, and
`{name}` inside a string inserts it.

`aja run` compiles the program to native code and runs it.
`aja hello.aja`, without `run`, runs it on the interpreter instead, which
starts a little sooner. The program behaves the same either way.

## A longer example

This program reads text from standard input and prints its five most
common words:

```aja
import std::collections::{Map};
import std::io;

// How many times each word appears in `text`.
fn count_words(text: str) -> Map<str, int> {
    var counts = Map::new();
    for word in text.to_lower().words() {
        counts = counts.update(word, fn(n) { Some(n.unwrap_or(0) + 1) });
    }
    counts
}

fn main() -> Result<void, io::Error> {
    let text = io::stdin().read_to_string()?;
    let counts = count_words(text);
    // Most common first, and alphabetically when the counts are equal.
    let ranked = counts.to_list().sort_by(fn(a, b) {
        b.1.compare(a.1).then(a.0.compare(b.0))
    });
    for (word, n) in ranked.slice(0, ranked.len().min(5)) {
        println("{n}  {word}");
    }
    Ok(void)
}
```

```bash
echo "the cat and the hat and the bat" | aja run words.aja
```

```text
3  the
2  and
1  bat
1  cat
1  hat
```

[The language](language/index.md) pages explain each part of it.

## When something's wrong

Aja checks the whole program before running it, and reports every error
it finds:

```aja
fn main() {
    let count = 3;
    println(cuont + 1);
    let name = "ada";
    println(name.to_uper());
}
```

```text
error: cannot find variable 'cuont' in this scope
 --> main.aja:3:13
  |
3 |     println(cuont + 1);
  |             ^^^^^
  = help: declare it first with `let cuont = ...;`

error: str has no method 'to_uper'
 --> main.aja:5:18
  |
5 |     println(name.to_uper());
  |                  ^^^^^^^
  = help: a method with a similar name exists: 'to_upper'

2 errors found
```

`aja check main.aja` checks a program without running it.

## Where next

- [The language](language/index.md)
- [The standard library](library/index.md)
- [Tools](tools/index.md): the `aja` command, editors, and the REPL.
