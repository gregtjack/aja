---
title: std::http
order: 10
---

# `std::http`

HTTP servers and clients.

## A server

```aja
import std::http::{Request, Response};
import std::http;
import std::io;
import std::net;

fn main() -> Result<void, io::Error> {
    let listener = net::listen("127.0.0.1:8080")?;
    println("listening on http://127.0.0.1:8080/");
    http::serve(listener, fn(req: Request) -> Response {
        match (req.method, req.path) {
            ("GET", "/") => Response::html(200, "<h1>Hello!</h1>"),
            ("GET", "/hello") => {
                let name = req.query.get("name").unwrap_or("stranger");
                Response::text(200, "Hello, {name}!\n")
            }
            ("POST", "/echo") => Response::text(200, req.body),
            _ => Response::text(404, "no page at {req.path}\n"),
        }
    });
    Ok(void)
}
```

`http::serve` calls the handler, a function from `Request` to
`Response`, for each request. Each connection runs in its own task.

| Function | Does |
|----------|------|
| `serve(listener, handler)` | Answers each request with `handler`; returns once the listener is closed |
| `serve_with(listener, options, handler)` | The same, with `Options { timeout, max_body }`; `Options::default()` is 10 seconds and 1 MB |

### Requests

A `Request` has:

| Field | Holds |
|-------|-------|
| `method` | `"GET"`, `"POST"`, and so on |
| `path` | The path, decoded, without the query: `"/hello"` |
| `query` | The query's parameters, as a `Map<str, str>` |
| `headers` | The headers, as a map by lower-case name; `req.header(name)` finds one in any case |
| `body` | The body, as text |
| `peer` | The client's address |

### Responses

| Function or method | Gives |
|--------------------|-------|
| `Response::text(status, body)` | A plain text response |
| `Response::html(status, body)` | An HTML page |
| `Response::new(status, body)` | A response with no headers |
| `Response::redirect(to)` | A redirect to another URL |
| `res.with_header(name, value)` | The same response with a header added |

The server handles keep-alive, chunked request bodies, `HEAD`, and
malformed requests, and sets `Content-Length` itself.

Closing the listener from another task stops the server: `serve` stops
accepting, cancels open connections, and returns.

### Sharing state between requests

The handler runs in each connection's task, so it can't modify a `var`
of the code that called `serve`. Keep shared state in one task and send
it requests over a [channel](channel.md).

## A client

```aja
import std::http;
import std::io;

fn main() -> Result<void, io::Error> {
    let res = http::get("http://example.com/")?;
    println("{res.status} {http::reason(res.status)}");
    println(res.body);
    Ok(void)
}
```

| Function | Gives |
|----------|-------|
| `get(url)` | `Result<Response, io::Error>` |
| `post(url, content_type, body)` | `Result<Response, io::Error>` |
| `send(method, url, headers, body)` | `Result<Response, io::Error>`, for any method, with a list of `(name, value)` headers |

Any status returns `Ok`; check `res.status` or `res.is_success()`.
Redirects aren't followed.

## Other helpers

| Function | Gives |
|----------|-------|
| `reason(status)` | The name of a status code: `reason(404)` is `"Not Found"` |
| `percent_encode(s)`, `percent_decode(s)` | Text encoded for, or decoded from, a URL |
| `parse_query(q)` | A query string, `"a=1&b=2"`, as a map |
| `encode_query(pairs)` | A list of `(name, value)` pairs, as a query string |

## Limits

No HTTPS yet, and bodies must be UTF-8 text.
