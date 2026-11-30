---
title: Structs, enums, and match
order: 2
---

# Structs, enums, and `match`

```aja
struct Point { x: int, y: int }

enum Shape {
    Circle(Point, int),
    Rect(Point, Point),
    Empty,
}

fn area(s: Shape) -> int {
    match s {
        Shape::Circle(_, r) => 3 * r * r,
        Shape::Rect(a, b) => (b.x - a.x) * (b.y - a.y),
        Shape::Empty => 0,
    }
}
```

## Structs

Structs have named fields. Build one with `Point { x: 1, y: 2 }`, or
`Point { x, y }` when variables have the fields' names, and read a field
with `p.x`. Fields can't be assigned: make a new value instead, copying the
fields you don't give from another with `Point { y: 5, ..p }`.

## Enums

Enums have variants that hold values by position, or none:
`Shape::Circle(p, 3)`, `Shape::Empty`. Types can be recursive, and can refer
to each other in any order.

## `match`

A `match` tries its arms in order. Patterns are `_`, a name, literals,
variants, structs, and tuples, and they nest. `a | b` matches what either
does, and `if` adds a guard:

```aja
fn days(month: int) -> int {
    match month {
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        _ => 31,
    }
}
```

**`match` is exhaustive.** Leaving a case out is a compile error that names
the missing cases, and an arm that can never match is an error too.

## Methods

An `impl` block gives a type functions. One whose first parameter is `self`
is a method, called with `.`; one without is an associated function, called
through the type with `::`:

```aja
struct Vec2 { x: float, y: float }

impl Vec2 {
    fn new(x: float, y: float) -> Self { Vec2 { x, y } }
    fn dot(self, other: Vec2) -> float { self.x * other.x + self.y * other.y }
}
```
