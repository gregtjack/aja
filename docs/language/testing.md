---
title: Tests
order: 11
---

# Tests

Tests are `test` blocks, written alongside the code they check:

```aja
import std::testing::{assert_eq};

// `x`, kept between `low` and `high`.
fn clamp(x: int, low: int, high: int) -> int {
    if x < low { low } else if x > high { high } else { x }
}

test "clamp keeps a number in range" {
    assert_eq(clamp(5, 0, 10), 5);
}

test "clamp raises a number below the range" {
    assert_eq(clamp(-5, 0, 10), 0);
}

test "clamp lowers a number above the range" {
    assert_eq(clamp(15, 0, 10), 10);
}
```

`aja test` runs them:

```bash
aja test main.aja
```

```text
pass "clamp keeps a number in range"
pass "clamp raises a number below the range"
pass "clamp lowers a number above the range"

3 passed, 0 failed (0.00s)
```

It runs every test in the file and the modules it imports, each in
isolation.

## When a test fails

A test passes if it reaches its end. It fails at the first failed
assertion, at a runtime error, or by returning an `Err`. If `clamp`
returned `low` for numbers above the range, the report would be:

```text
FAIL "clamp lowers a number above the range"
error: assertion failed: the values are not equal
  expected: 10
     found: 0
  --> main.aja:17:5
   |
17 |     assert_eq(clamp(15, 0, 10), 10);
   |     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
   = note: in test "clamp lowers a number above the range"

2 passed, 1 failed (0.00s)
failed:
    "clamp lowers a number above the range"
```

## Assertions

| Function | Fails unless |
|----------|--------------|
| `assert(condition)` | `condition` is true. Always available. |
| `assert_eq(actual, expected)` | The two are equal, showing both if not |
| `assert_ne(actual, other)` | The two are different |
| `fail(message)` | Never passes: for a branch that should never be reached |

The last three are in `std::testing`. In ordinary code, a failed
assertion stops the program.

## Tests that use `?`

A test with a `Result` return type can use `?`; an `Err` fails it:

```aja
test "reading a number" -> Result<void, str> {
    let n = "7".parse_int().ok_or("not a number")?;
    assert_eq(n * 2, 14);
    Ok(void)
}
```

## Running only some tests

A filter runs only the tests whose names contain it:

```bash
aja test main.aja clamp
```

If no test matches, `aja test` fails.

## Other details

- Test names appear in reports, and must be unique within a file.
- Tests can use their module's private items.
- `aja run`, `aja build`, and `aja check` type-check tests but don't run
  them or include them in executables.
- Output from a test isn't captured; it appears before the test's `pass`
  or `FAIL` line.
