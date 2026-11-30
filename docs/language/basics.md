---
order: 1
---

# The basics

## Types and values

| Type | Literal examples | Notes |
|------|------------------|-------|
| `int` | `42`, `-7`, `1_000` | 64-bit signed integer |
| `float` | `3.14`, `-0.5` | 64-bit float |
| `bool` | `true`, `false` | |
| `str` | `"hi\n"`, `"x is {x}"` | UTF-8 text |
| `void` | `void` | No value: what statements and functions without `-> T` give |
| `List<T>` | `[1, 2, 3]`, `[]` | Immutable |

Arithmetic needs both operands to be the same numeric type: there is no
implicit conversion between `int` and `float`.

## Variables

`let` declares an immutable variable, and `var` a mutable one, which `=`
assigns:

```aja
let name = "Ada";
var count = 0;
count = count + 1;
```

Blocks have their own scope, and a later `let` with the same name shadows
the earlier one.

## Functions and closures

Top-level functions annotate every parameter. A function with no `-> T`
returns `void`. Blocks are expressions: the last expression, without a `;`,
is the block's value.

```aja
fn apply(f: (int) -> int, x: int) -> int {
    f(x)
}

fn main() {
    let twice = fn(f, x) { f(f(x)) };   // f: (int) -> int, x: int
    println(twice(fn(y) { y * 2 }, 3));  // 12
}
```

Inside a body, types are inferred: closures need no annotations when their
uses decide them. Calls in tail position are guaranteed tail calls, so tail
recursion runs in constant space.

## Strings

A string can hold expressions in braces, each turned into a string and put
in its place:

```aja
let name = "Ada";
println("{name} is {age + 1} next year");
println("a literal \{brace}");
```

Strings have methods: `len`, `contains`, `find`, `slice`, `split`, `trim`,
`replace`, `to_upper`, and more. Positions count characters, not bytes.

> **Building a long string a piece at a time?** Push the pieces onto a list
> and `join` them once. `s = s + piece` in a loop copies all of `s` each
> time.

## Control flow

- `if cond { ... } else { ... }` is an expression; chain with `else if`.
- `while cond { ... }` and `for x in values { ... }` loop, with `break` and
  `continue`.
- `a..b` counts from `a` up to, but not including, `b`.
- `defer expr;` runs code when its block is left, however it's left.
