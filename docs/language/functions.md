---
title: Functions and closures
order: 2
---

# Functions and closures

## Defining functions

A function declares its parameters' types and, after `->`, its return
type:

```aja
fn area(width: int, height: int) -> int {
    width * height
}

fn greet(name: str) {
    println("Hello, {name}!");
}

fn main() {
    greet("Ada");
    println(area(3, 4));
}
```

A function returns its last expression, written without a semicolon. A
function without `->`, like `greet`, returns `void`.

`return` exits early:

```aja
fn describe(n: int) -> str {
    if n < 0 {
        return "negative";
    }
    if n == 0 { "zero" } else { "positive" }
}
```

A semicolon after the last expression discards its value. If the
function has a return type, the checker reports the mistake and suggests
removing the semicolon.

Functions can be defined in any order.

## Functions are values

Functions can be stored in variables, passed as arguments, and returned.
A closure is written like a function, without a name:

```aja
let double = fn(x: int) -> int { x * 2 };
println(double(21));   // 42
```

A closure's types can usually be left out and inferred from its use:

```aja
let numbers = [1, 2, 3];
let doubled = numbers.map(fn(n) { n * 2 });   // [2, 4, 6]
```

A function type lists the parameter types in parentheses, then `->` and
the return type: `(int) -> int`, or `() -> void` for a function that takes
and returns nothing.

```aja
fn apply_twice(f: (int) -> int, x: int) -> int {
    f(f(x))
}

fn main() {
    println(apply_twice(fn(n) { n + 10 }, 1));   // 21
}
```

## Captured variables

A closure can use variables from the scope it was created in, and keeps
them alive after that scope ends:

```aja
fn counter() -> () -> int {
    var count = 0;
    fn() {
        count = count + 1;
        count
    }
}

fn main() {
    let next = counter();
    next();
    next();
    println(next());   // 3
}
```

Assignments to a captured `var` are visible to the closure and to the
enclosing function alike.

A closure stored with `let` can call itself by that name:

```aja
let fact = fn(n: int) -> int { if n == 0 { 1 } else { n * fact(n - 1) } };
```

## Recursion

Deep recursion is supported. A call in tail position (the last thing a
function does) reuses the caller's stack frame, so this runs in constant
space:

```aja
fn sum_to(n: int, total: int) -> int {
    if n == 0 { total } else { sum_to(n - 1, total + n) }
}

fn main() {
    println(sum_to(1_000_000, 0));
}
```

## Built-in functions

These functions are always available:

| Function | Does |
|----------|------|
| `print(a, b, ...)` | Prints its arguments, separated by spaces |
| `println(a, b, ...)` | The same, then a new line |
| `assert(condition)` | Stops the program with an error if `condition` is false |
| `clock()` | The current time, in milliseconds since 1970 |
| `sleep(ms)` | Waits for `ms` milliseconds |

Everything else comes from [the standard library](../library/index.md).
