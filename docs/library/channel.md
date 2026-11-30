---
title: std::channel
order: 8
---

# `std::channel`

Channels between tasks. See [Tasks and
channels](../language/concurrency.md) for an introduction.

```aja
import std::channel;
import std::task;

fn main() {
    let (tx, rx) = channel::new(16);
    task::scope(fn(s) {
        s.spawn(fn() {
            for i in 0..5 {
                let _ = tx.send(i * i);
            }
            tx.close();
        });
        for n in rx {
            println(n);      // 0 1 4 9 16
        }
    });
}
```

| Function or method | Does |
|--------------------|------|
| `new(capacity)` | Makes a channel holding up to `capacity` values, and gives its two ends: `(Sender<T>, Receiver<T>)` |
| `tx.send(value)` | Sends `value`, waiting while the channel is full. Gives `Err(Closed { value })`, with the value back, if the channel is closed |
| `rx.recv()` | `Option<T>`: the oldest value, waiting for one; `None` once the channel is closed and empty |
| `for v in rx` | Each value as it arrives, until the channel is closed and empty |
| `tx.close()` | Says nothing more will be sent; receivers get what's left, then `None` |

## Behavior

- `send` and `recv` block only the calling task.
- Any number of tasks can use either end. Each value goes to one
  receiver, in the order sent.
- With capacity `0`, `send` waits until a receiver takes the value.
- The sender must close the channel. A receiver of an unclosed channel
  waits forever; if every task is waiting, the program reports a
  deadlock.
- A sent value can't contain a `var` of the sending task.
- If the element type can't be inferred, annotate it:
  `let (tx, rx): (channel::Sender<str>, channel::Receiver<str>) = channel::new(8);`
