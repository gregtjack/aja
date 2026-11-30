---
title: Structs, enums, and match
order: 6
---

# Structs, enums, and `match`

## Structs

A struct has named fields:

```aja
struct Point {
    x: int,
    y: int,
}

fn main() {
    let p = Point { x: 3, y: 4 };
    println(p.x + p.y);   // 7
}
```

A field can be written by name alone when a variable has the same
name:

```aja
let x = 1;
let y = 2;
let p = Point { x, y };
```

Structs are immutable. `..` copies the remaining fields from another
value:

```aja
let moved = Point { y: 10, ..p };   // x is still 1
```

## Enums

An enum's value is one of several variants, each of which can hold
values:

```aja
enum Shape {
    Circle(float),
    Rectangle(float, float),
    Empty,
}
```

Variants are written with the enum's name: `Shape::Circle(2.0)`,
`Shape::Empty`. [`Option` and `Result`](errors.md) are enums, as is
`Ordering`.

Enums can be recursive:

```aja
enum Tree {
    Leaf,
    Node(Tree, int, Tree),
}
```

## `match`

`match` takes the first arm whose pattern matches, binding names to the
parts of the value:

```aja
fn area(s: Shape) -> float {
    match s {
        Shape::Circle(r) => 3.14159 * r * r,
        Shape::Rectangle(w, h) => w * h,
        Shape::Empty => 0.0,
    }
}
```

A `match` must cover every case. The checker names any missing cases,
and reports arms that can never match.

Patterns can be:

| Pattern | Matches |
|---------|---------|
| `_` | Anything |
| `name` | Anything, and calls it `name` |
| `42`, `"stop"`, `true` | That exact value |
| `Shape::Circle(r)` | That variant, naming what it holds |
| `Point { x: 0, y }` | A struct; end with `..` to ignore the other fields |
| `(a, b)` | A tuple |
| `a \| b` | Either pattern |

Patterns nest, so `Some(Point { x: 0, .. })` is fine.

A guard, `if` after a pattern, adds a condition:

```aja
let kind = match n {
    0 => "zero",
    n if n < 0 => "negative",
    1 | 2 | 3 => "small",
    _ => "large",
};
```

An arm can `return`, `break`, or `continue` instead of giving a value:

```aja
let value = match maybe {
    Some(v) => v,
    None => return,
};
```

## Tuples

A tuple groups two or more values without names, for example to return
several values from a function:

```aja
fn min_max(xs: List<int>) -> (int, int) {
    (xs.min().unwrap_or(0), xs.max().unwrap_or(0))
}

fn main() {
    let (lo, hi) = min_max([4, 9, 1]);
    println("{lo} to {hi}");   // 1 to 9

    let pair = ("Ada", 36);
    println(pair.0);           // Ada
}
```

Parts are read by position, `.0` and `.1`, or with a pattern.

## Comparing values

`==` and `!=` compare structs, enums, tuples, and lists field by field.
For ordering, see [Generics](generics.md#comparing-and-ordering).

In the head of an `if`, `while`, `for`, or `match`, a struct literal must
be parenthesized: `if p == (Point { x: 0, y: 0 }) { ... }`. Otherwise its
`{` would start the block.
