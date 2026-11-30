---
title: Tasks and channels
order: 12
---

# Tasks and channels

A task is a function that runs concurrently with the rest of the
program. Tasks are lightweight: a server typically uses one per
connection. Blocking operations (network I/O, sleeping, channels, file
watchers, joining) block only the calling task.

## Starting tasks

Tasks are spawned inside a scope created by `task::scope`, which returns
only after every task spawned in it has finished.

```aja
import std::task;

fn slow_square(n: int) -> int {
    sleep(100);
    n * n
}

fn main() {
    let total = task::scope(fn(s) {
        let a = s.spawn(fn() { slow_square(3) });
        let b = s.spawn(fn() { slow_square(4) });
        a.join() + b.join()
    });
    println(total);   // 25, after about 100ms rather than 200
}
```

`s.spawn(f)` starts `f` as a task and returns a `Task`; `t.join()` waits
for it and returns its result. `task::scope` returns what its function
returns.

## Tasks don't share `var`s

A `var` belongs to one task. A spawned task can't use a `var` of the
task that spawned it:

```aja
var total = 0;
task::scope(fn(s) {
    s.spawn(fn() { total = total + 1; });   // error: 'total' is a `var`
});
```

This prevents data races. Pass values in with `let` (immutable values
are shared without copying), return results through `join`, or use a
channel.

## Channels

`channel::new(n)` creates a channel that buffers up to `n` values, and
returns its sending and receiving ends:

```aja
import std::channel;
import std::task;

fn main() {
    let (tx, rx) = channel::new(16);
    task::scope(fn(s) {
        s.spawn(fn() {
            for i in 1..6 {
                let _ = tx.send(i * i);
            }
            tx.close();
        });
        for n in rx {
            println(n);   // 1 4 9 16 25
        }
    });
}
```

- `tx.send(value)` sends a value, waiting if the channel is full.
- `rx.recv()` takes the next value, waiting for one. It gives `None` once
  the channel is closed and empty, and a `for` loop over `rx` stops then.
- `tx.close()` says nothing more is coming. Closing is the sender's job.

Any number of tasks can use either end; each value goes to one
receiver. With capacity `0`, `send` waits until a receiver takes the
value.

### Sharing state

To share mutable state, give it to one task that owns it in its own
`var`s, and have other tasks send it requests over a channel. A request
can include a channel for the reply.

## Stopping tasks

`s.cancel()` stops every task in a scope. Each stops at its next call,
loop iteration, or wait, running its `defer`red code on the way out:

```aja
task::scope(fn(server) {
    server.spawn(fn() { accept_connections(listener) });
    wait_for_shutdown();
    server.cancel();
});
```

A cancelled task has no result; `t.try_join()` returns `None` for one.

## Errors and deadlocks

A runtime error in any task stops the program, and the report includes
the `spawn` calls that led to the task. If every task is blocked waiting
on another, the program stops and reports what each task is waiting for.

## Sleeping

`sleep(ms)` pauses the current task. `std::time` has `sleep_for` and
`sleep_until` for finer control.

See [`std::task`](../library/task.md) and
[`std::channel`](../library/channel.md) for every function.
