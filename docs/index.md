---
title: Aja
description: Aja is a small, statically typed programming language.
---

# Aja

Aja is a small, statically typed programming language. Types are checked
before a program runs and inferred inside function bodies. Values are
immutable, missing values and failures are expressed with `Option` and
`Result`, and programs compile to native executables.

```aja
import std::collections::{Map};

struct Order { customer: str, total: int }

fn main() {
    let orders = [
        Order { customer: "Ada", total: 30 },
        Order { customer: "Grace", total: 45 },
        Order { customer: "Ada", total: 12 },
    ];

    var spent = Map::new();
    for o in orders {
        spent = spent.update(o.customer, fn(t) { Some(t.unwrap_or(0) + o.total) });
    }

    for name in spent.keys().sort() {
        println("{name} spent {spent.get(name).unwrap_or(0)}");
    }
}
```

The standard library covers files, collections, time, TCP, HTTP, and
testing. Concurrency uses lightweight tasks and channels.

## Documentation

- [Getting started](getting-started.md): installing Aja and running a
  program.
- [The language](language/index.md): the language, one topic per page.
- [The standard library](library/index.md): a reference for each module.
- [Tools](tools/index.md): the `aja` command, editor support, and the
  REPL.
