---
title: Values and variables
order: 1
---

# Values and variables

## Kinds of values

| Type | What it holds | Examples |
|------|---------------|----------|
| `int` | Whole numbers | `42`, `-7`, `1_000_000`, `0xff`, `0b1010` |
| `u8`, `u16`, `u32`, `u64`, `i8`, `i16`, `i32` | Whole numbers of a set width (see [Sized integers](#sized-integers)) | `255`, `-128` |
| `float` | Numbers with a fractional part | `3.14`, `-0.5`, `2.0` |
| `f32` | The same in single precision, as C's `float` | `let x: f32 = 0.5;` |
| `bool` | True or false | `true`, `false` |
| `str` | Text | `"hello"`, `"line\n"` |
| `void` | Nothing | `void` |

An `int` is a 64-bit signed integer. Underscores in numbers are ignored.
Integers can also be written in hexadecimal (`0xff`), octal (`0o17`), or
binary (`0b1010`).

`void` is the value of expressions that produce nothing, such as a call
to a function with no return type.

[Lists](lists.md), [structs, enums, and tuples](data.md), and
[functions](functions.md) have their own pages.

## Naming values: `let` and `var`

`let` names a value:

```aja
let name = "Ada";
let year = 1815;
```

A `let` can't be reassigned. A `var` can, with `=`:

```aja
var count = 0;
count = count + 1;
```

A variable's type is inferred from its value. You can also write it after
a colon:

```aja
let ratio: float = 0.5;
let names: List<str> = [];
```

Declaring a variable again with the same name shadows the earlier one:

```aja
let input = "  42 ";
let input = input.trim();
```

A variable is in scope until the end of the block that declares it.

## Constants: `const`

A `const` names a value that is fixed before the program runs. It can be
declared anywhere a `let` can, and also at the top level of a file, next to
functions:

```aja
const MAX_USERS: int = 100;
const GREETING: str = "hello";
const SIZES: List<int> = [1, 2, 4];

fn main() {
    const LIMIT = MAX_USERS * 2;
    print(LIMIT, "\n");
}
```

A constant can't be assigned to, and its value must be a constant
expression: literals, operators, other constants, and lists, tuples,
structs, and enum variants made of them. It can't call a function, use a
variable or parameter, or hold a closure, so the compiler can guarantee that
it is the same value every time it is used:

```aja
fn main() {
    var count = 0;
    const NEXT = count + 1;   // error: 'count' is a `var`, which can change
    MAX_USERS = 200;          // error: cannot assign to 'MAX_USERS'
}
```

A top-level constant's type is written out, as a function's signature is,
and it can be used anywhere in its file, before or after it is defined. A
constant can use other constants, but not itself, directly or through
others. Mark it `pub` to let other modules use it (see
[modules](modules.md)).

## Arithmetic

`+`, `-`, `*`, `/`, and `%` (remainder) work on numbers. Both operands
must have the same type; there is no implicit conversion between `int`
and `float`:

```aja
let items = 7;
let share = items.to_float() / 2.0;   // 3.5
let whole = share.to_int();           // 3
```

Integer division truncates toward zero: `7 / 2` is `3`, and `-7 / 2` is
`-3`.

Integer division or remainder by zero, and integer overflow, stop the
program with an error. Float arithmetic follows IEEE 754, so `1.0 / 0.0`
is infinity.

## Sized integers

`int` is the integer type to use unless there is a reason not to. For
data whose width matters, such as bytes, checksums, and binary formats,
there are integer types of a set width:

| Type | Bits | Values |
|------|------|--------|
| `i8` | 8 | -128 to 127 |
| `i16` | 16 | -32,768 to 32,767 |
| `i32` | 32 | -2,147,483,648 to 2,147,483,647 |
| `int` | 64 | -9,223,372,036,854,775,808 to 9,223,372,036,854,775,807 |
| `u8` | 8 | 0 to 255 |
| `u16` | 16 | 0 to 65,535 |
| `u32` | 32 | 0 to 4,294,967,295 |
| `u64` | 64 | 0 to 18,446,744,073,709,551,615 |

There is no `i64`: the 64-bit signed integer is `int`.

An integer literal is whatever integer type it is used as, and an `int`
if nothing says otherwise. A literal that isn't one of its type's values
is an error before the program runs:

```aja
let level: u8 = 200;
let more = level + 55;      // 55 is a u8 here, and so is `more`
let count = 200;            // an int
let wrong: u8 = 256;        // error: 256 does not fit in u8
```

A `let` without a type decides from its own line, so `count` above is
an `int` however it is used later.

Every operator works on every integer type, on two values of the same
type. As with `int`, a result that isn't one of the type's values stops
the program: `level + 56` is an integer overflow, not `0`. An unsigned
type has no unary `-`.

### Converting between integer types

Nothing converts automatically, so a `u8` and an `int` can't be added
until one is converted. Each integer type has a `to_` method for each of
the others:

```aja
let level: u8 = 200;
let total = level.to_int() + 1000;   // 1200, an int
let wide = level.to_u32();           // 200, a u32
```

A conversion to a type that has every value of the first, such as `u8`
to `int`, can't fail. One that might not fit comes three ways:

| Method | A value that doesn't fit |
|--------|--------------------------|
| `n.to_u8()` | Stops the program |
| `n.try_to_u8()` | Gives `None`; otherwise `Some` of the value |
| `n.wrap_to_u8()` | Keeps its lowest 8 bits: `300.wrap_to_u8()` is `44`, and `(-1).wrap_to_u8()` is `255` |

For arithmetic that should wrap around rather than stop the program, as
hashes and checksums need, use `wrapping_add`, `wrapping_sub`, and
`wrapping_mul`:

```aja
let sum: u8 = 250;
println(sum.wrapping_add(10));   // 4
```

## Single precision: `f32`

`float` has 64 bits. `f32` has 32, as C's `float` does: half the memory
for a struct of them, and the type graphics libraries mostly take. A float
literal is whichever of the two it is used as, and a `float` otherwise:

```aja
let a: f32 = 0.1;
let b = a + 0.2;            // 0.2 is an f32 here, and so is `b`
println(b);                 // 0.3
println(0.1 + 0.2);         // 0.30000000000000004: floats
```

Each `f32` result is rounded to the nearest `f32`, as C rounds `float`
arithmetic, and an `f32` prints with the fewest digits that give it back.
`x.to_f32()` converts a `float` (to the nearest `f32`), `y.to_float()` an
`f32` (exactly), and every integer type has `to_f32()`. An `f32` has the
same methods as a `float`.

## Comparing and combining

| Operators | Meaning |
|-----------|---------|
| `==`, `!=` | Equal, not equal. Works on almost anything, including lists and structs. |
| `<`, `<=`, `>`, `>=` | Ordering, for numbers, strings, and more |
| `&&`, `\|\|`, `!` | And, or, not, on `bool`s |

`&&` and `||` short-circuit, so `i < xs.len() && xs[i] > 0` is safe.

Strings compare alphabetically, by character: `"apple" < "banana"`.

### Bitwise operators

The bitwise operators on integers are `&`, `|`, `^` (exclusive or), `~`
(complement), `<<`, and `>>`. Unlike in C, they bind more tightly than
comparisons: `x & 1 == 0` means `(x & 1) == 0`.

They work within the type's width: for a `u8`, `~0` is `255` and
`0xff << 4` is `0xf0`. `>>` fills the top with copies of the sign bit for
a signed type and with zeros for an unsigned one. The amount of a shift
has the type of what is shifted, and must be from 0 to one less than its
width.

## Number methods

Numbers have methods, called with a dot:

```aja
println((-5).abs());        // 5
println(3.max(10));         // 10
println(15.clamp(0, 10));   // 10
println(2.pow(10));         // 1024
println(2.5.floor());       // 2.0
println(9.0.sqrt());        // 3.0
```

A minus sign applies after a method call, so write `(-5).abs()`:
`-5.abs()` means `-(5.abs())`. The [prelude
reference](../library/prelude.md#numbers) lists every method.

## Printing

`println` prints its arguments separated by spaces, followed by a
newline. `print` omits the newline.

```aja
println("total:", 3 + 4);   // total: 7
print("no newline");
```

String interpolation, `"total: {3 + 4}"`, is usually clearer. See
[Strings](strings.md).

## Comments

Comments start with `//` and run to the end of the line:

```aja
// This whole line is a comment.
let x = 1;  // So is the rest of this one.
```
