---
title: std::time
order: 6
---

# `std::time`

Spans of time, measuring how long things take, and waiting.

```aja
import std::time::{Duration, Instant};
import std::time;

fn main() {
    let start = Instant::now();
    time::sleep_for(Duration::from_millis(250));
    println("took {start.elapsed()}");    // took 250.1ms
}
```

## `Duration`

A span of time.

| Function or method | Gives |
|--------------------|-------|
| `Duration::from_secs(n)`, `from_millis`, `from_micros`, `from_nanos` | A duration of `n` of that unit |
| `Duration::from_secs_float(1.5)` | A duration from a number of seconds with a fraction |
| `Duration::zero()` | No time at all |
| `d.as_secs()`, `as_millis()`, `as_micros()`, `as_nanos()` | It as a whole number of that unit, rounded towards zero |
| `d.as_secs_float()` | It in seconds, as a `float` |
| `d.add(other)`, `d.sub(other)` | The sum or difference |
| `d.mul(n)`, `d.div(n)` | It multiplied or divided by an `int` |
| `d.abs()`, `d.is_zero()`, `d.is_negative()` | |

Durations can be negative, compare with `<` and `==`, and display in the
largest unit that fits: `1.5s`, `250ms`, `12.345µs`, `800ns`.

## `Instant`

A point on a monotonic clock, for measuring elapsed time. It's only
meaningful relative to another `Instant`.

| Function or method | Gives |
|--------------------|-------|
| `Instant::now()` | The moment it is now |
| `i.elapsed()` | The `Duration` from `i` until now |
| `i.since(earlier)` | The `Duration` from `earlier` until `i` |
| `i.add(d)`, `i.sub(d)` | The moment `d` later or earlier |

## Waiting

| Function | Does |
|----------|------|
| `sleep_for(d)` | Pauses the current task for the duration `d` |
| `sleep_until(instant)` | Pauses the current task until that moment |

Sleeping blocks only the calling task. A negative duration or past
instant returns immediately.

`sleep_until` keeps a steady rate without accumulating drift:

```aja
let start = Instant::now();
for tick in 1..6 {
    time::sleep_until(start.add(Duration::from_millis(100).mul(tick)));
    println("tick {tick}");
}
```

There's no calendar time yet. `clock()` returns milliseconds since
1970.
