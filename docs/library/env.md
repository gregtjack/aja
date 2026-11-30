---
title: std::env
order: 5
---

# `std::env`

The arguments a program was started with, and its environment variables.

```aja
import std::env;

fn main() {
    // aja run serve.aja 9000  ->  port 9000
    let port = env::args().first().and_then(fn(a) { a.parse_int() }).unwrap_or(8080);
    let host = env::get("HOST").unwrap_or("127.0.0.1");
    println("{host}:{port}");
}
```

| Function | Gives |
|----------|-------|
| `args()` | `List<str>`: the arguments after the program's file. `aja run serve.aja 9000 -v` gives `["9000", "-v"]` |
| `get(name)` | `Option<str>`: the environment variable `name`, or `None` if it isn't set |

All arguments after the program's file, including flags, go to the
program. Compiled programs receive their arguments the same way.
