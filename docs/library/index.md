---
title: Standard library
order: 2
---

# The standard library

## The prelude

The prelude needs no import. It contains:

- the types `Option`, `Result`, `Ordering`, `List`, and `Iter`;
- the methods on strings, numbers, and lists;
- the traits `Show` and `IntoIter`;
- the built-in functions `print`, `println`, `assert`, `clock`, and
  `sleep`.

See [The prelude](prelude.md) for all of it.

## Modules

Other modules are imported by name. Import a module and refer to its
items through it, or import items directly:

```aja
import std::fs;                        // fs::read_to_string(...)
import std::collections::{Map, Set};   // Map::new()
```

| Module | For |
|--------|-----|
| [`std::collections`](collections.md) | Maps and sets, plain and sorted |
| [`std::io`](io.md) | Reading input and writing output |
| [`std::fs`](fs.md) | Files and directories, and watching them for changes |
| [`std::env`](env.md) | The program's arguments and environment variables |
| [`std::time`](time.md) | Durations, measuring time, and waiting |
| [`std::task`](task.md) | Running tasks at the same time |
| [`std::channel`](channel.md) | Sending values between tasks |
| [`std::net`](net.md) | TCP connections |
| [`std::http`](http.md) | HTTP servers and clients |
| [`std::testing`](testing.md) | Assertions for tests |

## Errors and blocking

Functions that can fail return a `Result` (see
[Errors](../language/errors.md)). I/O, file, and network operations fail
with an `io::Error`, whose `message` names the file or address involved.

Network I/O, sleeping, channels, and file watchers block only the calling
task (see [Tasks and channels](../language/concurrency.md)).
