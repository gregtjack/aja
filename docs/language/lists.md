---
title: Lists and iterators
order: 5
---

# Lists and iterators

## Lists

A list is an ordered sequence of values of one type:

```aja
let primes = [2, 3, 5, 7];
let names: List<str> = [];
```

A list of `int`s has type `List<int>`. The type of an empty list `[]` is
inferred from its use, or annotated.

Indexes start at zero:

```aja
println(primes[0]);         // 2
println(primes.len());      // 4
println(primes.get(10));    // None
```

An out-of-range index like `primes[10]` stops the program. `get` returns
an [`Option`](errors.md) instead.

## Immutability

`push` and similar methods return a new list:

```aja
let a = [1, 2, 3];
let b = a.push(4);
println(a);   // [1, 2, 3]
println(b);   // [1, 2, 3, 4]
```

The new list shares structure with the old one, so these operations are
fast regardless of length. To build a list, reassign a `var`:

```aja
var squares: List<int> = [];
for i in 1..6 {
    squares = squares.push(i * i);
}
println(squares);   // [1, 4, 9, 16, 25]
```

There's no `xs[i] = v`; write `xs = xs.set(i, v)`.

## Working with lists

```aja
let numbers = [5, 3, 8, 1];
println(numbers.map(fn(n) { n * 10 }));          // [50, 30, 80, 10]
println(numbers.filter(fn(n) { n > 2 }));        // [5, 3, 8]
println(numbers.fold(0, fn(sum, n) { sum + n })); // 17
println(numbers.sort());                          // [1, 3, 5, 8]
println(numbers.contains(8));                     // true
println(numbers.any(fn(n) { n > 7 }));            // true
println(numbers.find(fn(n) { n % 2 == 0 }));      // Some(8)
```

Common methods:

| Method | Gives |
|--------|-------|
| `len()`, `is_empty()` | How many values it has |
| `get(i)`, `first()`, `last()` | A value, as an `Option` |
| `push(v)`, `set(i, v)`, `drop_last()` | A new list with a value added, replaced, or removed |
| `concat(other)`, `slice(start, end)`, `reverse()` | A new list |
| `map(f)`, `filter(f)`, `fold(start, f)` | Transform, select, or combine the values |
| `find(f)`, `any(f)`, `all(f)` | Search the values |
| `contains(v)`, `index_of(v)`, `dedup()` | Look for or remove repeated values |
| `sort()`, `min()`, `max()` | Sorted, smallest, largest |
| `sort_by(compare)` | Sorted by a comparison of your own |

`List::repeat(value, n)` makes a list of `n` copies of `value`. The
[prelude reference](../library/prelude.md#lists) has the full list.

### Sorting

`sort` uses the natural order: numbers ascending, strings
alphabetically. `sort_by` takes a comparison function, usually built with
`compare`:

```aja
let words = ["pear", "fig", "banana"];
// Longest first.
let by_length = words.sort_by(fn(a, b) { b.len().compare(a.len()) });
println(by_length);   // ["banana", "pear", "fig"]
```

`compare` returns `Less`, `Equal`, or `Greater`. `then` breaks ties:

```aja
people.sort_by(fn(a, b) { a.age.compare(b.age).then(a.name.compare(b.name)) })
```

Both sorts are stable.

## Buffers and arrays

A list never changes, so building one shares structure with the lists
before it. When that sharing costs more than it saves, as for a mesh's
vertices built in one go, use a `Buffer`: values side by side in memory
that change in place.

```aja
let squares: Buffer<int> = Buffer::with_capacity(10);
for i in 0..10 {
    squares.push(i * i);
}
squares.set(0, -1);
println(squares[3], squares.len());   // 9 10
```

`push`, `set`, `pop`, `truncate`, `clear`, `extend`, and `append` change
the buffer itself. Ints, floats, and structs of numbers and bools are
stored without heap objects of their own, and `append` copies a whole
array onto the end as one block.

A `Buffer<u8>` or `Array<u8>` keeps each value in one byte, so binary
data, such as a save file or a message for the network, takes as much
memory as it has bytes. Other integers take eight bytes each. A byte
buffer has to be made where its element type is known to be `u8`, as it
is in `let b: Buffer<u8> = Buffer::new()` or wherever inference shows it.
One made inside generic code, as `Buffer::new()` in a `fn f<T>()`, is
stored eight bytes to a value, though it works the same.

A buffer belongs to the task that made it, like a `var`: giving one to a
spawned task, or sending one on a channel, stops the program. To hand the
values on, `freeze` the buffer into an `Array`, which never changes. The
values move rather than being copied, and the buffer is left empty:

```aja
let frozen: Array<int> = squares.freeze();
println(frozen[1], squares.len());   // 1 0
```

An array can be shared with any task, compared with `==`, and passed to C
as a C array. `a.to_buffer()` copies it into a new buffer to change.

## Iterators

An `Iter<T>` produces values one at a time. Ranges like `0..10` are
iterators, as is the result of `iter()` on a list or map.

Iterator methods like `map` and `filter` are lazy, so an iterator can be
infinite as long as something limits it:

```aja
let squares = (1..1000000).map(fn(n) { n * n });
let small = squares.filter(fn(n) { n % 2 == 1 }).take(3);
println(small.collect());   // [1, 9, 25]
```

Only the squares that are needed get computed.

Iterators have `next`, `map`, `filter`, `take`, `skip`, `chain`, `fold`,
`count`, `last`, `find`, `any`, and `all`, and `collect()` turns one into
a list. An iterator is consumed as it's read.

### Making your own iterator

`Iter::new` makes an iterator from a function that returns the next
value, or `None` at the end, keeping its position in a captured `var`:

```aja
fn countdown(from: int) -> Iter<int> {
    var n = from + 1;
    Iter::new(fn() {
        n = n - 1;
        if n > 0 { Some(n) } else { None }
    })
}

fn main() {
    for n in countdown(3) {
        println(n);   // 3, 2, 1
    }
}
```

To make your own types iterable, see [Methods and
traits](methods.md#looping-over-your-own-types).
