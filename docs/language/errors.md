---
title: Errors
order: 3
---

# Errors: `Option`, `Result`, and `?`

Aja has no null and no exceptions. A value that may be missing is an
`Option`, and something that can fail returns a `Result`. Both are in the
prelude, which every program can use without importing it:

```aja
enum Option<T> { None, Some(T) }
enum Result<T, E> { Ok(T), Err(E) }
```

Their variants are written by themselves: `Some(1)`, `None`, `Ok(x)`,
`Err("bad input")`.

## The `?` operator

`expr?` takes the value out of an `Ok` or `Some`. On an `Err` or `None`, it
returns that from the enclosing function right away:

```aja
fn sum(a: str, b: str) -> Result<int, str> {
    let x = a.parse_int().ok_or("'{a}' isn't a number")?;
    let y = b.parse_int().ok_or("'{b}' isn't a number")?;
    Ok(x + y)
}
```

Nothing is converted automatically: `?` on a `Result` needs the function to
return a `Result` with the same error type. Convert explicitly, with
`map_err` or `ok_or`.

## Methods

| `Option<T>` | `Result<T, E>` |
|-------------|----------------|
| `is_some()`, `is_none()` | `is_ok()`, `is_err()` |
| `unwrap_or(default)` | `unwrap_or(default)` |
| `map(f)`, `and_then(f)` | `map(f)`, `and_then(f)`, `map_err(f)` |
| `or(other)`, `ok_or(error)` | `ok()` |

## In `main`

`main` can return a `Result`, so `?` works there too. If it returns an
`Err`, the program prints the error and exits with a failure status.
