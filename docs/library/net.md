---
title: std::net
order: 9
---

# `std::net`

TCP servers and clients. For HTTP, use [`std::http`](http.md).

An echo server with a task per connection:

```aja
import std::io;
import std::net;
import std::task;

fn echo(conn: net::TcpStream) -> Result<void, io::Error> {
    defer conn.close();
    for line in conn.lines() {
        conn.write_line(line?)?;
    }
    Ok(void)
}

fn main() -> Result<void, io::Error> {
    let listener = net::listen("127.0.0.1:7000")?;
    task::scope(fn(s) {
        while true {
            match listener.accept() {
                Ok(conn) => { s.spawn(fn() { echo(conn) }); }
                Err(e) => println(e.message),
            }
        }
    });
    Ok(void)
}
```

Test it with `nc 127.0.0.1 7000`.

## Listening and connecting

| Function or method | Gives |
|--------------------|-------|
| `listen(addr)` | `Result<TcpListener, io::Error>`, listening at an address like `"127.0.0.1:8080"`; port 0 picks a free port |
| `connect(addr)` | `Result<TcpStream, io::Error>`, connected to an address like `"example.com:80"` |
| `listener.accept()` | `Result<TcpStream, io::Error>`: the next connection, waiting for one |

## Reading and writing

| Method | Does |
|--------|------|
| `stream.read_line()` | `Result<Option<str>, io::Error>`: the next line, or `None` once the other end has finished |
| `stream.lines()` | Each line, for a `for` loop |
| `stream.read_to_string()` | Everything until the other end finishes |
| `stream.read(n)` | The next `n` bytes, as text |
| `stream.read_bytes(n)` | The next `n` bytes, as an `Array<u8>`, waiting for all of them |
| `stream.read_to_end()` | Everything until the other end finishes, as an `Array<u8>` |
| `stream.write(text)`, `stream.write_line(text)` | Sends `text` |
| `stream.write_bytes(bytes)` | Sends an `Array<u8>`: any bytes, text or not. A message built in a `Buffer<u8>` goes with `buffer.freeze()`, which doesn't copy |
| `stream.close_write()` | Tells the other end nothing more is coming, while still reading |

## On both

| Method | Does |
|--------|------|
| `set_timeout(Some(d))` | Limits how long each accept, read, or write may take to the `Duration` `d`; past it, it fails with `TimedOut`. `None` removes the limit |
| `local_addr()` | The address of this end, like `"127.0.0.1:7000"` |
| `stream.peer_addr()` | The address of the other end |
| `close()` | Closes it. Tasks waiting on it get a `NotConnected` error |

## Behavior

- Socket operations block only the calling task.
- Streams carry bytes. Text reads need UTF-8; invalid UTF-8 fails with
  `InvalidData`. Use `write_bytes`, `read_bytes` and `read_to_end` for
  binary data. Text and bytes can be mixed on one stream and keep their
  order.
- TCP keeps no boundaries between writes. To send messages of varying
  length, send each one's length first and read that many with
  `read_bytes`.
- Errors name the address, with kinds like `ConnectionRefused`,
  `ConnectionReset`, `AddrInUse`, and `TimedOut` (see
  [`std::io`](io.md#errors)).
- Sockets stay open until closed or the program exits; `defer` a
  `close()`.
