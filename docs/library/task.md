---
title: std::task
order: 7
---

# `std::task`

Concurrent tasks. See [Tasks and channels](../language/concurrency.md)
for an introduction.

```aja
import std::task;

fn fib(n: int) -> int {
    if n < 2 { n } else { fib(n - 1) + fib(n - 2) }
}

fn main() {
    let total = task::scope(fn(s) {
        let a = s.spawn(fn() { fib(25) });
        let b = s.spawn(fn() { fib(26) });
        a.join() + b.join()
    });
    println(total);
}
```

| Function or method | Does |
|--------------------|------|
| `scope(f)` | Runs `f` with a new `Scope`, then waits for every task started in it, and gives what `f` returned |
| `s.spawn(f)` | Starts `f` as a task in scope `s`, giving a `Task<T>` |
| `t.join()` | Waits for task `t` to finish, and gives its result |
| `t.try_join()` | The same, as an `Option`: `None` if the task was cancelled |
| `t.done()` | Whether `t` has finished, by returning or being cancelled, without waiting |
| `t.poll()` | `t`'s result if it has returned, without waiting: `None` while it runs, or if it was cancelled |
| `s.cancel()` | Stops every task in the scope, and in the scopes they started |

## Behavior

- `scope` returns only once every task in it has finished, joined or not.
- A task can't use a `var` of the task that spawned it. Pass values with
  `let`, return them through `join`, or use a [channel](channel.md).
- Cancellation stops each task at its next call, loop iteration, or wait,
  and runs its deferred code. Tasks spawned in a cancelled scope never
  start. `join` on a cancelled task is an error; use `try_join`.
- A runtime error in a task stops the program; the report includes the
  `spawn` calls that led to it.
- A `Scope` is only valid inside the `scope` call that created it.
