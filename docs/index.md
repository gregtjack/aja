---
title: Aja
description: Aja is a small, statically typed, expression-oriented programming language.
---

# Aja

Aja is a small, expression-oriented programming language. The goal is the
language that is easiest for humans and agents to write correctly:
**statically typed with inference**, garbage collected, with **green-thread
concurrency**, running on a bytecode VM during development and compiled
ahead of time to native code through Cranelift.

```aja
fn fact(n: int) -> int {
    if n == 0 { return 1; }
    n * fact(n - 1)
}

fn main() {
    let add = fn(a: int, b: int) -> int { a + b };
    for i in 0..3 {
        println("i = {i}");
    }
    println("5! + 1 = {add(fact(5), 1)}");
}
```

## What it's like

- **Every value has one static type**, worked out for you inside function
  bodies. There is no `any`, no null, and no exceptions: a value that may be
  missing is an `Option`, and something that can fail returns a `Result`.
- **Values don't change.** Lists, maps, and sets are persistent: `push` and
  `insert` give a new one that shares almost everything with the old.
  Mutable state is a `var`, and a `var` belongs to one task.
- **`match` is exhaustive**, so adding a variant points you at every place
  that has to handle it.
- **Errors say what to do.** Compile errors point at the code, say what was
  expected and what was found, and suggest a fix.

## Where to go next

1. [Get started](getting-started.md): build Aja and run a program.
2. Read about [the basics](language/basics.md) of the language, then
   [structs, enums, and `match`](language/data.md).
3. See how [errors](language/errors.md) work, with `Option`, `Result`,
   and `?`.

> These pages are built from Markdown by [ajapress](tools/ajapress.md), a
> static site generator written in Aja.
