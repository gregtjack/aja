---
title: std::collections
order: 2
---

# `std::collections`

`Map` and `Set` are hash-based. `SortedMap` and `SortedSet` keep their
keys in order.

```aja
import std::collections::{Map, Set};

fn main() {
    var ages = Map::new();
    ages = ages.insert("Ada", 36);
    ages = ages.insert("Grace", 85);
    println(ages.get("Ada"));       // Some(36)
    println(ages.get("Linus"));     // None

    for (name, age) in ages {
        println("{name}: {age}");
    }

    let seen = Set::from([3, 1, 3, 2]);
    println(seen.len());            // 3
    println(seen.contains(2));      // true
}
```

Maps and sets are immutable: `insert` and `remove` return a new
collection, in roughly constant time. Reassign a `var` to build one up.

## `Map<K, V>`

A map from keys to values.

| Function or method | Gives |
|--------------------|-------|
| `Map::new()` | An empty map |
| `Map::from(pairs)` | A map of a list of `(key, value)` pairs; a repeated key keeps its last value |
| `len()`, `is_empty()` | How many entries it has |
| `get(key)` | The value for `key`, as an `Option` |
| `contains_key(key)` | Whether it has `key` |
| `insert(key, value)` | A new map with `key` set to `value` |
| `remove(key)` | A new map without `key` |
| `update(key, f)` | A new map where `f(get(key))` decides: `Some(v)` stores `v`, `None` removes the key |
| `keys()`, `values()`, `to_list()` | Its keys, values, or `(key, value)` pairs, as lists |
| `map_values(f)` | A new map with `f` applied to each value |
| `filter(f)` | A new map of the entries for which `f(key, value)` is true |
| `merge(other)` | A new map with `other`'s entries added, taking `other`'s value for a key both have |

`for (key, value) in map` goes over its entries.

Counting with `update`:

```aja
var counts = Map::new();
for word in "a b a c a".words() {
    counts = counts.update(word, fn(n) { Some(n.unwrap_or(0) + 1) });
}
println(counts.get("a"));   // Some(3)
```

## `Set<T>`

A collection of values with no repeats.

| Function or method | Gives |
|--------------------|-------|
| `Set::new()`, `Set::from(values)` | An empty set, or one of a list's values |
| `len()`, `is_empty()` | How many values it has |
| `contains(v)` | Whether `v` is in it |
| `insert(v)`, `remove(v)` | A new set with or without `v` |
| `union(other)`, `intersection(other)`, `difference(other)` | A new set |
| `is_subset(other)` | Whether every value is also in `other` |
| `to_list()` | Its values, as a list |

## `SortedMap<K, V>` and `SortedSet<T>`

These have the same methods as `Map` and `Set`, and iterate and print in
key order. They add:

| Method | Gives |
|--------|-------|
| `first()`, `last()` | The entry or value with the smallest or largest key, as an `Option` |
| `range(start, end)` | The entries or values with keys from `start` up to `end`, in order |

```aja
import std::collections::{SortedMap};

fn main() {
    let events = SortedMap::from([(30, "lunch"), (10, "standup"), (20, "review")]);
    println(events.first());              // Some((10, "standup"))
    for (time, what) in events.range(15, 35) {
        println("{time}: {what}");        // 20: review, then 30: lunch
    }
}
```

`Map` and `Set` are faster when order doesn't matter.

## Keys

Keys must be `Hash`: `int`, `str`, `bool`, and structs, enums, tuples,
and lists of them, but not `float` (see
[Generics](../language/generics.md#comparing-and-ordering)). Sorted
collections need `Ord` keys.

`Map` and `Set` iterate in an order that is stable across runs but
unrelated to the keys. Sort the keys, or use a sorted collection, when
order matters.

Maps and sets with the same contents are `==`.
