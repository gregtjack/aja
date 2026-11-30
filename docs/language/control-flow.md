---
title: Control flow
order: 3
---

# Control flow

## `if` and `else`

```aja
if temperature > 30 {
    println("hot");
} else if temperature > 15 {
    println("pleasant");
} else {
    println("cold");
}
```

The condition must be a `bool`.

`if` is an expression. Used as a value, it needs an `else`:

```aja
let label = if count == 1 { "item" } else { "items" };
println("{count} {label}");
```

## `while` loops

`while` repeats its body while its condition is true:

```aja
var n = 27;
var steps = 0;
while n != 1 {
    n = if n % 2 == 0 { n / 2 } else { 3 * n + 1 };
    steps = steps + 1;
}
println("{steps} steps");
```

## `for` loops

`for` iterates over a list, a range, or any other iterable value:

```aja
for name in ["Ada", "Grace", "Hedy"] {
    println("Hello, {name}!");
}
```

`a..b` is the range from `a` up to but not including `b`:

```aja
for i in 0..5 {
    print(i, "");     // 0 1 2 3 4
}
```

The loop variable can be a pattern:

```aja
for (name, age) in [("Ada", 36), ("Grace", 85)] {
    println("{name} lived to {age}");
}
```

Maps, sets, and other collections are iterable, and your own types can
be too (see [Methods and traits](methods.md#looping-over-your-own-types)).

## `break` and `continue`

`break` exits the innermost loop; `continue` starts its next iteration:

```aja
for n in 1..100 {
    if n % 2 == 0 { continue; }   // skip even numbers
    if n > 9 { break; }           // stop after 9
    println(n);
}
```

## `match`

`match` compares a value against patterns and takes the first arm that
matches. It's mostly used with [enums](data.md#enums), and also works on
numbers, strings, and tuples:

```aja
let reply = match command {
    "start" | "go" => "starting",
    "stop" => "stopping",
    _ => "unknown command",
};
```

`_` matches anything. A `match` must cover every possible value. See
[Structs, enums, and match](data.md#match).

## `defer`

`defer` runs code when the enclosing block is left, whether by reaching
its end, `return`, `?`, `break`, or `continue`:

```aja
fn handle(conn: net::TcpStream) -> Result<void, io::Error> {
    defer conn.close();
    let request = conn.read_line()?;   // closed even if this fails
    // ...
    Ok(void)
}
```

Several `defer`s in one block run in reverse order. In a loop body, a
`defer` runs at the end of each iteration. Deferred code sees the names
in scope where the `defer` was written, and can't use `return` or `?`.
