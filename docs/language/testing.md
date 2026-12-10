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

## Tests that start tasks

A test that passes when its tasks take turns may still depend on the
order they happen to run in:

```rust
test "first come, first served" {
    let (tx, rx) = channel::new(2);
    task::scope(fn(s) {
        s.spawn(fn() { tx.send("a"); });
        s.spawn(fn() { tx.send("b"); });
    });
    assert_eq(rx.recv(), Some("a"));
}
```

Tasks share no mutable memory, so the only thing that can differ between
two runs is the order in which tasks reach their waits and safepoints.
So `aja test` runs a test that starts a task again in the schedules of up
to 50 seeds, each an order in which its tasks could have run, and reports
the first that fails:

```
FAIL "first come, first served"
error: assertion failed: the values are not equal
  expected: Some("a")
     found: Some("b")
  ...
   = note: in a schedule of seed 1426990, where tasks ran in another order than they take turns in; to run it again: aja test main.aja "first come, first served" --seed 1426990
```

`--seed` runs the test in that seed's schedules again, and it fails the
same way every time. `--seeds N` tries `N` seeds instead of 50, and
`--seeds 0` runs every test once, with its tasks taking turns.

In these schedules, time passes as the scheduler says: `sleep(1000)`
takes no time, and a run depends on its seed alone. What a test prints
in them is shown only for the one that fails. A test that uses the
network runs once, since what happens on a socket depends on more than
the schedule.

## Other details

- Test names appear in reports, and must be unique within a file.
- Tests can use their module's private items.
- `aja run`, `aja build`, and `aja check` type-check tests but don't run
  them or include them in executables.
- Output from a test isn't captured; it appears before the test's `pass`
  or `FAIL` line. (In the extra schedules of a test that starts tasks,
  it is kept, and shown only for one that fails.)
