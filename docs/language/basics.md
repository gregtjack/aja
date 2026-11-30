---
title: Values and variables
order: 1
---

# Values and variables

## Kinds of values

| Type | What it holds | Examples |
|------|---------------|----------|
| `int` | Whole numbers | `42`, `-7`, `1_000_000`, `0xff`, `0b1010` |
| `float` | Numbers with a fractional part | `3.14`, `-0.5`, `2.0` |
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

## Comparing and combining

| Operators | Meaning |
|-----------|---------|
| `==`, `!=` | Equal, not equal. Works on almost anything, including lists and structs. |
| `<`, `<=`, `>`, `>=` | Ordering, for numbers, strings, and more |
| `&&`, `\|\|`, `!` | And, or, not, on `bool`s |

`&&` and `||` short-circuit, so `i < xs.len() && xs[i] > 0` is safe.

Strings compare alphabetically, by character: `"apple" < "banana"`.

### Bitwise operators

The bitwise operators on `int` are `&`, `|`, `^` (exclusive or), `~`
(complement), `<<`, and `>>`. Unlike in C, they bind more tightly than
comparisons: `x & 1 == 0` means `(x & 1) == 0`.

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
