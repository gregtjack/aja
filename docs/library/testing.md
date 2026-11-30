---
title: std::testing
order: 11
---

# `std::testing`

Assertions for [tests](../language/testing.md). A failure report points
at the assertion and shows the compared values.

```aja
import std::testing::{assert_eq, assert_ne, fail};

test "parsing numbers" {
    assert_eq("42".parse_int(), Some(42));
    assert_ne("4 2".parse_int(), Some(42));
    match "x".parse_int() {
        Some(n) => fail("parsed 'x' as {n}"),
        None => {}
    }
}
```

| Function | Fails |
|----------|-------|
| `assert_eq(actual, expected)` | Unless the two are equal, showing `expected:` and `found:` |
| `assert_ne(actual, unexpected)` | If the two are equal, showing the value |
| `fail(message)` | Always, with `message`: for a branch that should never be reached |

They accept any `Eq` values. Outside tests, a failed assertion stops the
program.

The built-in `assert(condition)` needs no import.
