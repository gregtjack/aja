---
title: Methods and traits
order: 7
---

# Methods and traits

## Methods

An `impl` block defines functions on a type. A function whose first
parameter is `self` is a method, called with a dot:

```aja
struct Rect {
    width: float,
    height: float,
}

impl Rect {
    fn area(self) -> float {
        self.width * self.height
    }

    fn scaled(self, k: float) -> Rect {
        Rect { width: self.width * k, height: self.height * k }
    }
}

fn main() {
    let r = Rect { width: 2.0, height: 3.0 };
    println(r.area());              // 6.0
    println(r.scaled(2.0).area());  // 24.0
}
```

`self` is the receiver. Values are immutable, so a method like `scaled`
returns a new value.

## Associated functions

A function without `self` is an associated function, called with `::`.
Constructors are usually written this way:

```aja
impl Rect {
    fn square(side: float) -> Rect {
        Rect { width: side, height: side }
    }
}

let s = Rect::square(5.0);
```

Inside an `impl`, `Self` names the type, so `square` could return
`Self`. Enums and [generic types](generics.md) have methods the same
way.

## Traits

A trait declares method signatures, which types then implement:

```aja
trait Shape {
    fn area(self) -> float;
    fn name(self) -> str;
}

struct Circle { r: float }
struct Square { side: float }

impl Shape for Circle {
    fn area(self) -> float { 3.14159 * self.r * self.r }
    fn name(self) -> str { "circle" }
}

impl Shape for Square {
    fn area(self) -> float { self.side * self.side }
    fn name(self) -> str { "square" }
}

fn main() {
    let c = Circle { r: 1.0 };
    println("a {c.name()} with area {c.area()}");
}
```

A trait's methods are called like any other method.

- In a trait, `Self` is the type implementing it, so a trait can describe
  methods like `fn scaled(self, k: float) -> Self;`.
- A trait can require another: `trait Labelled: Shape { ... }` means every
  `Labelled` type must also be a `Shape`.
- A trait can take type parameters, such as `trait Into<T>`.
- An `impl` of a trait goes in the file that defines the trait or the
  file that defines the type.

Not yet supported: traits as bounds on generic functions
(`fn print_all<T: Shape>(...)`), and default method bodies.

## Showing your own types

Implementing `Show` lets a type be interpolated into strings:

```aja
struct Point { x: int, y: int }

impl Show for Point {
    fn to_str(self) -> str {
        "({self.x}, {self.y})"
    }
}

fn main() {
    let p = Point { x: 1, y: 2 };
    println("p is {p}");   // p is (1, 2)
}
```

## Looping over your own types

Implementing `IntoIter` lets a `for` loop iterate over a type. Its
method, `iter`, returns an [iterator](lists.md#iterators):

```aja
struct Range3 { start: int }

impl IntoIter<int> for Range3 {
    fn iter(self) -> Iter<int> {
        self.start..self.start + 3
    }
}

fn main() {
    for n in (Range3 { start: 10 }) {
        println(n);   // 10, 11, 12
    }
}
```

Lists, maps, sets, `Option`, and channel receivers implement
`IntoIter`.
