---
title: Modules
order: 10
---

# Modules

Each file is a module, and directories group modules. There are no
module declarations.

```text
main.aja
geo/
  shapes.aja     the module geo::shapes
  point.aja      the module geo::point
```

Module paths are relative to the directory of the file being run.

## Importing

```aja
import geo::shapes;            // use it as shapes::area, shapes::Shape, ...
import geo::point::{Point};    // use Point by itself
import geo::shapes::area;      // a single item, without braces
```

- `import a::b;` makes module `a::b` available by its last name, `b`.
- `import a::b::{X, y};` brings in `X` and `y` by themselves.
- `import a::b::X;` brings in just `X`.

Imports come before any definitions. There are no glob imports, so
every name in a file is defined there, imported by name, or built in.

## Public and private

Items are private to their file unless marked `pub`:

```aja
// geo/point.aja
pub struct Point {
    pub x: int,
    pub y: int,
}

pub fn origin() -> Point {
    Point { x: 0, y: 0 }
}

fn helper() -> int {   // only this file can use it
    42
}
```

`pub` applies to functions, constants, structs, enums, methods, and struct
fields.
An enum's variants are as visible as the enum.

A struct with a private field can't be constructed outside its module,
so a module can enforce invariants through a constructor function:

```aja
// temperature.aja
pub struct Celsius { degrees: float }

pub fn celsius(degrees: float) -> Result<Celsius, str> {
    if degrees < -273.15 {
        Err("{degrees}°C is below absolute zero")
    } else {
        Ok(Celsius { degrees })
    }
}
```

## Rules

- Import cycles are errors; the error names every module in the cycle.
- The file being run can't be imported.
- A type's `impl` blocks must be in the same file as the type.

## The standard library

Standard library modules start with `std`:

```aja
import std::fs;
import std::collections::{Map, Set};
```

`Option`, `Result`, and the methods on strings and lists need no
import. See [the standard library](../library/index.md).
