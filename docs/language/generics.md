---
title: Generics
order: 8
---

# Generics

Functions and types can take type parameters, written in angle
brackets:

```aja
fn swap<A, B>(pair: (A, B)) -> (B, A) {
    let (a, b) = pair;
    (b, a)
}

fn main() {
    println(swap((1, "one")));      // ("one", 1)
    println(swap((true, 2.5)));     // (2.5, true)
}
```

Type arguments are inferred at each call; there's no syntax for writing
them explicitly.

Structs and enums can be generic too:

```aja
struct Pair<A, B> {
    first: A,
    second: B,
}

enum Tree<T> {
    Leaf,
    Node(Tree<T>, T, Tree<T>),
}
```

A generic type is always written with its arguments: `Pair<int, str>`,
`List<str>`, `Option<int>`.

An `impl` for a generic type declares the parameters:

```aja
struct Stack<T> { items: List<T> }

impl<T> Stack<T> {
    fn push(self, item: T) -> Stack<T> {
        Stack { items: self.items.push(item) }
    }

    fn top(self) -> Option<T> {
        self.items.last()
    }
}
```

## Comparing and ordering

Inside a generic function, a value of type `A` can be stored and passed
around, but not compared or used in arithmetic. A bound after the
parameter's name allows more:

```aja
fn largest<T: Ord>(xs: List<T>) -> Option<T> {
    var best = xs.first()?;
    for x in xs {
        if x > best { best = x; }
    }
    Some(best)
}
```

There are three bounds:

| Bound | Means | Types that have it |
|-------|-------|--------------------|
| `Eq` | Can be compared with `==` | Almost everything except functions |
| `Ord` | Can be ordered with `<` and `compare` | Everything `Eq` except `float` |
| `Hash` | Can be a key in a map or set | Everything `Eq` except `float` |

A type has these automatically when everything it contains does; they
can't be implemented by hand. Combine them with `+`: `<K: Hash + Ord>`.
When a type doesn't qualify, the error says why:
`P isn't Hash, because its field 'x' is float`.

Floats are excluded from `Ord` and `Hash` because NaN isn't equal to
itself. A list of floats can still be sorted with `sort_by`.

### How values are ordered

Values are ordered structurally:

- strings alphabetically, by character, and `false` before `true`;
- structs and tuples field by field, in order;
- enums by the order their variants are declared in, then by what they
  hold, so `None` comes before any `Some`;
- lists value by value, with a shorter list first if it's the start of a
  longer one.

`a.compare(b)` returns `Less`, `Equal`, or `Greater`; `reverse()` and
`then(other)` adjust the result.
