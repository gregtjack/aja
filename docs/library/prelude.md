---
title: The prelude
order: 1
---

# The prelude

Everything here is available without an `import`.

## `Option<T>`

A value that might be missing: `Some(value)` or `None`. See
[Errors](../language/errors.md).

| Method | Gives |
|--------|-------|
| `is_some()`, `is_none()` | Which one it is |
| `unwrap_or(default)` | The value, or `default` if there is none |
| `map(f)` | `Some(f(value))`, or `None` |
| `and_then(f)` | `f(value)`, which gives an `Option` itself, or `None` |
| `or(other)` | This if it's `Some`, otherwise `other` |
| `ok_or(error)` | `Ok(value)`, or `Err(error)` |
| `iter()` | The value if there is one, so `for x in opt` runs zero or one times |

## `Result<T, E>`

The outcome of something that might fail: `Ok(value)` or `Err(error)`.

| Method | Gives |
|--------|-------|
| `is_ok()`, `is_err()` | Which one it is |
| `unwrap_or(default)` | The value, or `default` if it failed |
| `map(f)` | `Ok(f(value))`, or the same error |
| `map_err(f)` | The same value, or `Err(f(error))` |
| `and_then(f)` | `f(value)`, which gives a `Result` itself, or the same error |
| `ok()` | `Some(value)`, or `None` |

## `Ordering`

What comparing two values gives: `Less`, `Equal`, or `Greater`.

| Method | Gives |
|--------|-------|
| `a.compare(b)` | How `a` compares to `b`, for any values that can be ordered |
| `reverse()` | The opposite ordering |
| `then(other)` | This, unless it's `Equal`, in which case `other` |

## Lists

`List<T>`: an ordered list of values, written `[1, 2, 3]`. Lists never
change; methods that "change" one give a new list. See [Lists and
iterators](../language/lists.md).

| Method | Gives |
|--------|-------|
| `xs[i]` | The value at position `i`, counting from 0; stops the program if there isn't one |
| `len()`, `is_empty()` | How many values it has |
| `get(i)`, `first()`, `last()` | A value, as an `Option` |
| `push(v)` | A new list with `v` on the end |
| `set(i, v)` | A new list with the value at `i` replaced |
| `drop_last()` | A new list without its last value |
| `concat(other)` | This list followed by `other` |
| `slice(start, end)` | The values from `start` up to `end` |
| `reverse()` | The values in the opposite order |
| `map(f)` | `f` applied to each value |
| `filter(f)` | The values for which `f` is true |
| `fold(start, f)` | The values combined into one, starting from `start` |
| `find(f)` | The first value for which `f` is true, as an `Option` |
| `any(f)`, `all(f)` | Whether `f` is true for some, or for every, value |
| `sort_by(compare)` | The values sorted by a function giving an `Ordering` |
| `iter()` | An `Iter` of the values |
| `List::repeat(v, n)` | A list of `n` copies of `v` |

## Buffers and arrays

`Buffer<T>`: values side by side in memory that change in place. A buffer
belongs to the task that made it. `Array<T>`: a frozen buffer, which never
changes and can go to any task. A `Buffer<u8>` or `Array<u8>` keeps one
byte per value. See [Buffers and
arrays](../language/lists.md#buffers-and-arrays).

| Method | Gives |
|--------|-------|
| `Buffer::new()`, `Buffer::with_capacity(n)` | An empty buffer; the second with room for `n` values |
| `Buffer::filled(v, n)`, `Buffer::from(list)` | A buffer of `n` copies of `v`, or of a list's values |
| `b[i]`, `b.get(i)` | The value at `i`; stops the program, or gives `None`, if there isn't one |
| `len()`, `is_empty()` | How many values it holds |
| `push(v)`, `set(i, v)` | Adds `v` at the end; replaces the value at `i` |
| `pop()` | Removes the last value and gives it, or `None` |
| `truncate(n)`, `clear()` | Keeps the first `n` values; removes them all |
| `extend(list)` | Adds a list's values at the end |
| `append(array)` | Adds an array's values at the end, copied as one block |
| `freeze()` | Its values as an `Array`, leaving the buffer empty |
| `to_list()` | A list of its values |
| `Array::from(list)` | An array of a list's values |
| `a[i]`, `a.get(i)`, `len()`, `is_empty()`, `to_list()` | As for a buffer |
| `to_buffer()` | A new buffer holding a copy of its values |

For lists of values that can be compared with `==`:

| Method | Gives |
|--------|-------|
| `contains(v)` | Whether `v` is in the list |
| `index_of(v)` | The position of the first `v`, as an `Option` |
| `dedup()` | The list without values equal to the one before them |

For lists of values that can be ordered (not floats):

| Method | Gives |
|--------|-------|
| `sort()` | The values smallest first; equal values keep their order |
| `min()`, `max()` | The smallest or largest value, as an `Option` |
| `binary_search(v)` | The position of `v` in a list that's already sorted, as an `Option`; quicker than `index_of` on a long list |

## Iterators

`Iter<T>` gives values one at a time, and its methods are lazy: they do no
work until values are asked for. A range, `a..b`, is an `Iter<int>`.

| Method | Gives |
|--------|-------|
| `next()` | The next value, as an `Option` |
| `map(f)`, `filter(f)` | A new iterator |
| `take(n)`, `skip(n)` | The first `n` values, or all but them |
| `chain(other)` | These values, then `other`'s |
| `fold(start, f)`, `count()`, `last()` | Uses up the iterator to give one result |
| `find(f)`, `any(f)`, `all(f)` | Searches the values |
| `collect()` | The values, as a list |
| `Iter::new(f)` | An iterator that calls `f` for each value until it gives `None` |
| `Iter::range(a, b)` | The same as `a..b` |
| `Iter::empty()`, `Iter::once(v)` | An iterator of no values, or of one |

## Strings

`str`: text. See [Strings](../language/strings.md).

| Method | Gives |
|--------|-------|
| `len()`, `is_empty()` | The number of characters, or whether there are none |
| `byte_len()` | The number of bytes, in UTF-8 |
| `contains(s)`, `starts_with(s)`, `ends_with(s)` | Whether `s` is in it, at the start, or at the end |
| `find(s)` | The position of the first `s`, as an `Option` |
| `slice(start, end)` | The characters from `start` up to `end`; stops the program if out of range |
| `chars()` | Its characters, as a list of strings |
| `split(sep)` | The pieces between each `sep` |
| `lines()` | Its lines, without their line endings |
| `words()` | Its words, split on any run of spaces |
| `trim()`, `trim_start()`, `trim_end()` | It without spaces at either end, the start, or the end |
| `to_upper()`, `to_lower()` | It in upper or lower case |
| `replace(from, to)` | It with every `from` replaced by `to` |
| `repeat(n)` | It, `n` times over |
| `sep.join(parts)` | The strings in `parts` with `sep` between them |
| `parse_int()`, `parse_float()` | The number it holds, as an `Option` |
| `bytes()` | Its UTF-8 bytes, as an `Array<u8>` |
| `str::from_utf8(bytes)` | The text an `Array<u8>` encodes, as an `Option`. `freeze()` a `Buffer<u8>` to decode it |
| `to_str()` | Itself |

## Numbers

| On `int` | Gives |
|----------|-------|
| `to_str()` | It as text: `"42"` |
| `to_float()` | It as a `float` |
| `to_char()` | The character with this Unicode code point, as an `Option`: `233.to_char()` is `Some("é")` |
| `abs()` | It without its sign |
| `min(m)`, `max(m)` | The smaller or larger of the two |
| `clamp(low, high)` | It, kept between `low` and `high` |
| `pow(e)` | It to the power `e` |

The sized integer types (`u8`, `u16`, `u32`, `u64`, `i8`, `i16`, `i32`)
have the same methods, except `to_char()`, and `abs()` on the unsigned
ones. Every integer type, `int` included, also has:

| On an integer | Gives |
|---------------|-------|
| `to_int()`, `to_u8()`, `to_i32()`, ... | It as another integer type. Stops the program if that type doesn't have its value |
| `try_to_u8()`, ... | The same as an `Option`: `None` if the type doesn't have its value. Only where that can happen: a `u8` has `to_int()` but no `try_to_int()` |
| `wrap_to_u8()`, ... | The value of the other type with its lowest bits: `300.wrap_to_u8()` is `44`. Only where the value might not fit |
| `wrapping_add(n)`, `wrapping_sub(n)`, `wrapping_mul(n)` | The sum, difference, or product, keeping its lowest bits where `+`, `-`, or `*` would stop the program |
| `u8::min_value()`, `u8::max_value()` | The least and greatest value of the type |

| On `float` | Gives |
|------------|-------|
| `to_str()` | It as text: `"2.5"` |
| `to_int()` | It without its fractional part, rounded towards zero |
| `floor()`, `ceil()`, `round()` | It rounded down, up, or to the nearest whole number |
| `sqrt()`, `abs()` | Its square root, or it without its sign |
| `min(m)`, `max(m)` | The smaller or larger of the two |
| `is_nan()` | Whether it's NaN, "not a number" |
| `to_f32()` | The nearest `f32`, or an infinity beyond the largest |

`f32` has the same methods as `float`, with `to_float()`, which is exact, in
place of `to_f32()`. Every integer type has `to_f32()` beside `to_float()`.

`b.to_str()` gives `"true"` or `"false"` for a `bool`.

## Traits

| Trait | Lets a type | Its method |
|-------|-------------|------------|
| `Show` | Go in a template string, `"{value}"` | `to_str(self) -> str` |
| `IntoIter<T>` | Be looped over with `for` | `iter(self) -> Iter<T>` |

See [Methods and traits](../language/methods.md).

## Built-in functions

| Function | Does |
|----------|------|
| `print(a, b, ...)` | Prints its arguments, separated by spaces |
| `println(a, b, ...)` | The same, then a new line |
| `assert(condition)` | Stops the program with an error if `condition` is false |
| `clock()` | The time now, in milliseconds since 1970 |
| `sleep(ms)` | Pauses the current task for `ms` milliseconds |
