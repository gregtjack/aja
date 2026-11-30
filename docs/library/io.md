---
title: std::io
order: 3
---

# `std::io`

Reading from standard input, and writing to standard output and standard
error.

```aja
import std::io;

fn main() -> Result<void, io::Error> {
    let out = io::stdout();
    out.write("What's your name? ")?;
    match io::stdin().read_line()? {
        Some(name) => out.write_line("Hello, {name}!"),
        None => out.write_line("Goodbye!"),
    }
}
```

| Function or method | Gives |
|--------------------|-------|
| `stdin()` | A `Reader` for standard input |
| `stdout()`, `stderr()` | A `Writer` for standard output or standard error |
| `reader.read_line()` | `Result<Option<str>, Error>`: the next line, without its line ending, or `None` at the end of the input |
| `reader.lines()` | Each line left, for a `for` loop; a read that fails gives its error as the last value |
| `reader.read_to_string()` | `Result<str, Error>`: everything left |
| `writer.write(text)` | Writes `text` |
| `writer.write_line(text)` | Writes `text` and a new line |
| `writer.flush()` | Writes out anything waiting in the buffer now |

Reading every line of input:

```aja
import std::io;

fn main() -> Result<void, io::Error> {
    var total = 0;
    for line in io::stdin().lines() {
        total = total + line?.len();
    }
    println("{total} characters");
    Ok(void)
}
```

`stdout()` shares its buffer with `print` and `println`. Reading from
standard input flushes standard output first, so a prompt without a
newline appears before the program waits.

## Errors

Everything that can fail returns a `Result` with an `io::Error`:

```aja
pub struct Error {
    pub kind: ErrorKind,
    pub message: str,
}
```

`message` describes the failure and names the file or address:
`could not read 'notes.txt': no such file or directory`. `kind` can be
matched to handle specific errors:

```aja
match fs::read_to_string("config.txt") {
    Ok(text) => text,
    Err(e) if e.kind == io::ErrorKind::NotFound => "",
    Err(e) => return Err(e),
}
```

The kinds are `NotFound`, `PermissionDenied`, `AlreadyExists`,
`InvalidData`, `InvalidInput`, `BrokenPipe`, `NotADirectory`,
`IsADirectory`, `DirectoryNotEmpty`, `TimedOut`, the network's kinds
(`ConnectionRefused`, `ConnectionReset`, `AddrInUse`,
`AddrNotAvailable`, `NotConnected`), and `Other`.
