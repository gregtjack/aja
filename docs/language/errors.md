---
title: Errors
order: 9
---

# Errors: `Option`, `Result`, and `?`

Aja has no `null` and no exceptions. A value that may be absent is an
`Option`, and an operation that can fail returns a `Result`.

## `Option`: a value that might be missing

```aja
enum Option<T> { None, Some(T) }
```

Map lookups, list searches, and parsing return `Option`s.

```aja
match "42".parse_int() {
    Some(n) => println("got {n}"),
    None => println("that's not a number"),
}
```

`unwrap_or` supplies a default:

```aja
let port = "8o80".parse_int().unwrap_or(8080);
```

## `Result`: an operation that might fail

```aja
enum Result<T, E> { Ok(T), Err(E) }
```

Reading a file, for example, returns a `Result<str, io::Error>`:

```aja
match fs::read_to_string("notes.txt") {
    Ok(text) => println(text),
    Err(e) => println("couldn't read it: {e.message}"),
}
```

The error can be any type; a `str` message is common. The variants are
written without a prefix: `Some`, not `Option::Some`.

## `?`

`?` unwraps an `Ok` or `Some`. On an `Err` or `None`, it returns that from
the current function:

```aja
fn parse_point(text: str) -> Result<(int, int), str> {
    let parts = text.split(",");
    if parts.len() != 2 {
        return Err("expected two numbers, found '{text}'");
    }
    let (a, b) = (parts[0].trim(), parts[1].trim());
    let x = a.parse_int().ok_or("'{a}' isn't a number")?;
    let y = b.parse_int().ok_or("'{b}' isn't a number")?;
    Ok((x, y))
}

fn main() {
    println(parse_point("3, 4"));     // Ok((3, 4))
    println(parse_point("3, four"));  // Err("'four' isn't a number")
}
```

`?` on a `Result` requires the function to return a `Result` with the
same error type, and `?` on an `Option` requires it to return an
`Option`. Errors aren't converted automatically; these methods convert
them:

- `option.ok_or(error)` turns `None` into `Err(error)`, as above.
- `result.map_err(f)` changes the error.
- `result.ok()` turns a `Result` into an `Option`, dropping the error.

## Methods

| On `Option<T>` | On `Result<T, E>` | Does |
|----------------|-------------------|------|
| `is_some()`, `is_none()` | `is_ok()`, `is_err()` | Which one it is |
| `unwrap_or(default)` | `unwrap_or(default)` | The value, or `default` |
| `map(f)` | `map(f)` | Change the value inside, if there is one |
| `and_then(f)` | `and_then(f)` | Follow with another step that might fail |
| `or(other)` | | This, or else `other` |
| `ok_or(error)` | `map_err(f)`, `ok()` | Convert between them |

There is no `unwrap()`. Use `match`, `unwrap_or`, or `?`.

## Errors in `main`

`main` can return a `Result`, so `?` works there too. If it returns an
`Err`, the program prints the error and exits with a failure status:

```aja
import std::fs;
import std::io;

fn main() -> Result<void, io::Error> {
    let text = fs::read_to_string("config.txt")?;
    println("{text.lines().len()} lines");
    Ok(void)
}
```

## Runtime errors

These stop the program with an error message and a call trace:

- dividing an `int` by zero, or an `int` overflowing;
- `xs[i]` or `s.slice(a, b)` out of range;
- an `assert` that fails.

```text
error: division by zero
 --> main.aja:1:27
  |
1 | fn ratio(x: int) -> int { 100 / x }
  |                           ^^^^^^^
  = note: in function 'ratio', called at line 4, column 13
```

Where a value may be out of range, use the methods that return an
`Option`, like `xs.get(i)`.
