---
title: Strings
order: 4
---

# Strings

A `str` is immutable UTF-8 text.

```aja
let greeting = "Hello, wörld! 👋";
```

## Interpolation

An expression in braces inside a string literal is evaluated and
inserted:

```aja
let name = "Ada";
let age = 36;
println("{name} is {age} years old");
println("Next year she'll be {age + 1}");
println("{name.to_upper()} has {name.len()} letters");
```

Any type that implements `Show` can be interpolated: `int`, `float`,
`bool`, `str`, and your own types (see [the `Show`
trait](methods.md#showing-your-own-types)). Write `\{` for a literal
brace.

`+` doesn't convert: `"total: " + 5` is a type error.

## Special characters

| Write | To get |
|-------|--------|
| `\n` | A new line |
| `\t` | A tab |
| `\"` | A double quote |
| `\\` | A backslash |
| `\{`, `\}` | A brace |

String literals can span multiple lines.

## Joining strings

`+` concatenates two strings. To build a long string from many pieces,
push them onto a list and `join` it once, since each `+` copies the whole
string:

```aja
var lines: List<str> = [];
for i in 1..4 {
    lines = lines.push("line {i}");
}
let text = "\n".join(lines);
```

## Methods

```aja
let s = "  Hello, World  ";
println(s.trim());                  // Hello, World
println(s.trim().to_lower());       // hello, world
println(s.contains("World"));       // true
println("a,b,c".split(","));        // ["a", "b", "c"]
println("one two  three".words());  // ["one", "two", "three"]
println("ha".repeat(3));            // hahaha
println("42".parse_int());          // Some(42)
println("hello".slice(1, 4));       // ell
```

| Method | Gives |
|--------|-------|
| `len()`, `is_empty()` | How many characters it has, or whether it has none |
| `contains(s)`, `starts_with(s)`, `ends_with(s)` | Whether it has `s` in it, at the start, or at the end |
| `find(s)` | Where `s` first appears, as an `Option<int>` |
| `slice(start, end)` | The characters from `start` up to `end` |
| `chars()`, `split(sep)`, `lines()`, `words()` | A list of its characters, pieces, lines, or words |
| `trim()`, `trim_start()`, `trim_end()` | It without spaces at the ends |
| `to_upper()`, `to_lower()` | It in upper or lower case |
| `replace(from, to)`, `repeat(n)` | A new string |
| `sep.join(list)` | The strings in `list` with `sep` between them |
| `parse_int()`, `parse_float()` | The number it holds, as an `Option` |

## Characters, not bytes

Lengths and positions count Unicode characters: `"héllo".len()` is `5`,
and `"héllo".slice(1, 2)` is `"é"`. `byte_len()` and `bytes()` give the
UTF-8 bytes.

`slice` stops the program if a position is out of range. To process a
string character by character, loop over `s.chars()`.
