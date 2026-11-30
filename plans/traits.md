# Plan: user-defined traits

Roadmap item 5 finishes here: programs can declare traits, implement them
for their types, and use them as bounds. This settles three open questions
in DESIGN.md: whether there will be a `Show` trait, whether `Iter` becomes
a trait, and when programs can define their own traits. It also settles part
of a fourth (can a type implement `Eq` or `Ord` by hand?) by saying "not
yet". The bounds work in [the collections plan](collections.md) is the base.

## The problem

Today a type parameter can only ask for the three built-in traits, which a
type has by its shape (`Class` in `crates/frontend/src/check/mod.rs`, a
bitset). Anything else a generic body needs from its `T` has no way to be
asked for. Two parts of the language fill the gap by looking methods up by
name:

- a template string calls a method `to_str(self) -> str`, found on the
  value's type (`Checker::template_part`, recorded in `Types::templates`);
- a `for` loop calls a method `iter(self) -> Iter<T>` (`Checker::iter_item`,
  recorded in `Types::for_iters`).

Both lookups work only when the concrete type is known at that point. So
`"{x}"` with `x: T` is an error, lists can't go in templates at all, and a
generic function can't loop over "anything iterable". Each new library type
adds another `to_str` or `iter` that a reader has to know is special.

## Decisions

| Question | Decision |
|---|---|
| Declaring | **`trait Name { fn m(self, ...) -> R; ... }`**, at the top level, `pub` or not, like `struct`. Inside a trait, `Self` names the implementing type (and inside any impl, the impl's type). `trait` is a keyword only where a definition starts, as `test` and `native` are, so it can still be a name. No associated types and no associated constants. |
| Implementing | **`impl Show for Point { fn to_str(self) -> str { ... } }`.** It is a separate block from the type's own `impl Point`, so a reader can see which methods come from which trait. A generic type's impl gives its parameters and can bound them: `impl<T: Show> Show for List<T>`. |
| Default methods | **Yes.** A trait method with a body is a default, and an impl may replace it. The default is checked once, with `Self` as a type parameter bounded by the trait. Defaults are how `Show` can give `to_str` from a `write`-style method later without a breaking change. |
| Supertraits | **`trait Pretty: Show { ... }`.** `T: Pretty` implies `T: Show`, as `Ord` implies `Eq` today, and `impl Pretty for X` is an error until `X: Show`. |
| Generic traits | **Allowed, `trait IntoIter<T>`, but a type has at most one impl of a trait whatever its arguments.** So the type decides the arguments: there is no `impl IntoIter<int> for X` next to `impl IntoIter<str> for X`. This gets what associated types would give (a `for` loop knows its item type from the value alone) without a second kind of type parameter. |
| Coherence | **An impl lives in the module of the trait or of the type** (in Rust's terms, the orphan rule, applied to modules rather than crates, because Aja has no packages yet). There is one impl per trait and type, and no blanket impls (`impl<T> Show for T`). So for any trait and type there is one impl, in one of two places, and the checker never has to choose between overlapping impls. |
| Calling | **Trait methods are called with `.`, like the type's own methods, with no import of the trait.** `p.to_str()` works wherever `Point` does. A type has one method of each name: two methods with the same name, whether its own or from traits, is an error at the second definition. So there is no qualified form like `Show::to_str(p)`, which would be a second way to call (rule 10). (Planned first: an error at the call, fixed with the qualified form. While modules aren't checked one at a time, the whole program is in view, so the error can be where the clash is made.) |
| Bounds | **User traits go in bounds next to the built-in ones:** `fn show_all<T: Show>(xs: List<T>)`, `<K: Hash + Show>`. Inside the body, a `T: Show` has `Show`'s methods. As today, bounds are declared on types and repeated wherever the type is used, never implied (rule 5). |
| `Eq`, `Hash`, `Ord` | **They stay built in and given by shape. They can't be implemented by hand in this plan.** `impl Ord for X` is an error whose help points at `sort_by`, or at choosing a key for a `SortedMap`. Allowing it would make `==` and `<` run user code (rule 4). It would also mean `Heap::equal`, `Heap::hash`, `Heap::compare` and every native collection calling back into Aja, which natives never do (the scheduler depends on this). Revisit once that is settled; see the open questions. |
| No `dyn` | **No trait objects.** A list of things that can be shown is a `List<str>`, a list of closures, or an enum. A trait object would be a second kind of polymorphism, each with its own rules, and it can come later if real programs need it. |
| No operator traits | **No `Add`, `Index`, or the like** (rule 4, and a non-goal already). |
| How it runs | **Dictionary passing, one compiled body per generic function.** Each user-trait bound on a type parameter becomes a hidden parameter, a *witness*: a value holding the impl's methods. A call site passes the witness the checker chose for it. On a concrete type, a trait method is a direct call, like a type's own method today. Built-in bounds (`Eq`, `Hash`, `Ord`) pass nothing, since the runtime handles them structurally, so everything written so far compiles as it does now. |
| Why not monomorphization | **Compiling a copy per type would cost compile time (rule 11), and both backends would have to change how they compile generics.** Today a generic body is compiled once, because a VM value has one representation whatever its type. Dispatching on the value's runtime tag would not work either: a `Data` tag says which variant a value is, not which type, and an empty list carries no item type. Specializing copies can come later as an optimization in the Cranelift backend, with no change to the language. |
| `Show` | **A prelude trait, `trait Show { fn to_str(self) -> str; }`.** Templates take any `Show` type, generic `T: Show` included. The prelude implements it for `int`, `float`, `bool`, `str`, `void`, and for `List<T>`, `Option<T>`, `Result<T, E>`, and the collections whenever their contents are `Show`. Tuples get it from the checker, as they get `Eq` today. Functions, tasks, scopes, and channels don't have it. A type's own `to_str` method no longer makes it showable; the error says to write `impl Show for X` instead. |
| `Iter` | **`Iter<T>` stays a struct around a closure, and a new prelude trait `trait IntoIter<T> { fn iter(self) -> Iter<T>; }` replaces finding `iter` by name.** A `for` loop takes an `Iter<T>` or any `IntoIter<T>`. A stateful iterator struct isn't possible anyway, because fields can't be assigned and values are immutable; the closure is where the state lives. This answers the open question "Iter as a trait": yes for the "into" half, no for the iterator itself. |
| `println` | **Unchanged.** It prints any value by its runtime tag, as now. `Show` is for building strings. |

## The surface

```aja
pub trait Describe: Show {
    fn name(self) -> str;
    // A default; an impl may replace it.
    fn describe(self) -> str { "{self.name()}: {self}" }
}

struct Point { x: int, y: int }

impl Show for Point {
    fn to_str(self) -> str { "({self.x}, {self.y})" }
}

impl Describe for Point {
    fn name(self) -> str { "point" }
}

fn all<T: Describe>(xs: List<T>) -> str {
    ", ".join(xs.map(fn(x) { x.describe() }))
}

struct Countdown { from: int }

impl IntoIter<int> for Countdown {
    fn iter(self) -> Iter<int> {
        var n = self.from;
        Iter::new(fn() { if n == 0 { None } else { n = n - 1; Some(n + 1) } })
    }
}

fn main() {
    let ps = [Point { x: 1, y: 2 }, Point { x: 3, y: 4 }];
    println("{ps}");          // [(1, 2), (3, 4)]: List<Point> is Show
    println(all(ps));         // point: (1, 2), point: (3, 4)
    for n in (Countdown { from: 3 }) { println(n); }
}
```

Diagnostics this needs, each with a span and a suggested fix (rule 9):

- *`Point` doesn't implement `Show`*, where a bound or a template needs it.
  The help is a skeleton `impl Show for Point { fn to_str(self) -> str { ... } }`
  that an editor can insert.
- *missing method `name` in `impl Describe for Point`*, or a method that
  isn't in the trait, or one whose signature doesn't match the trait's.
  Show both signatures.
- *`T` might not implement `Show`*, for `x.to_str()` or `"{x}"` with an
  unbounded `T`. The help adds `T: Show`.
- *conflicting impls*, *impl in the wrong module* (naming the two modules
  where it may go), and *`impl Ord` by hand* (help: `sort_by`).
- *`to_str` is a method of `Point` but `Point` doesn't implement `Show`*,
  for code written before this plan. The help turns the method into an
  impl.

## Implementation

### Checker

- **AST and parser.** Add `Definition::Trait { name, generics, supers,
  methods }`, where each method has an optional body, and `impl Trait<..>
  for Type` on `Definition::Impl`. Lex `trait` as a keyword, and `Self` as a
  type name that is valid only inside traits and impls.
- **Bounds become more than a bitset.** `Generic::bounds: Class` becomes
  `Bounds { shape: Class, traits: Vec<TraitRef> }`, where a `TraitRef` is a
  trait and its arguments. `Class` keeps the built-in traits and the
  operator classes (`ADD`, `NUM`, `CMP`), whose checks don't change.
- **Obligations.** When a type variable must implement a user trait (a
  call to a bounded generic, a template, a `for` loop), record an
  obligation `(type, TraitRef, span)` instead of putting it on the
  variable's `Class`. At the end of each function body, resolve every
  variable and discharge each obligation. A concrete type is matched
  against the impl table, and an impl's own bounds become new obligations.
  A `Ty::Param` is matched against the enclosing generic's bounds and
  supertraits. An obligation that is still unresolved asks for an
  annotation, as an unsolved variable does today. There is no
  let-polymorphism and signatures are fully typed, so each body solves its
  own obligations (rule 5).
- **The impl table.** A map from (trait, type head) to impl, built before
  bodies are checked. Coherence (one impl per pair, in an allowed module)
  and supertraits are checked there.
- **Method lookup.** `Checker::method` looks at the type's own methods,
  then at the impls of its type head. On a `Ty::Param`, it looks at the
  methods of the param's bounds. Each method call records which method it
  calls in `Types::functions` (direct, `Show for Point::to_str`) or which
  witness it goes through (a bound of a param).
- **Witnesses for the backends.** A new side table, `Types::witnesses:
  SpanKey -> Vec<Witness>`, for each call to a generic function with
  user-trait bounds and for each reference to one used as a value. Its
  type: `enum Witness { Impl { impl_id, args: Vec<Witness> }, Param {
  index } }`. `Param` means the enclosing function's own hidden parameter.
  `template_to_str` and `for_iter` change in the same way, to give a
  direct method or a witness.
- **Default methods** are checked once per trait, as a generic function
  over `Self: Trait`. An impl that doesn't replace a default uses that one
  compiled body, with the impl's witness.
- **Info for the LSP.** Record trait and impl definitions, and trait
  method calls, by position. Then go to definition on `p.to_str()` goes to
  the impl's method, references from a trait method find every impl,
  completion after `.` includes trait methods, and outlines show traits and
  impls.

### Backends

- **A witness at runtime is a `Data` value whose fields are the impl's
  methods, as closures.** For an impl with no parameters (`Show for Point`)
  it is built once, at startup, into a global. For a generic impl (`Show
  for List<T>`) it is built at the call site, as closures that capture the
  witnesses of its arguments. Both backends already compile struct
  allocation, closures, and field loads, so the VM and Cranelift need no
  new instructions or value kinds. The VM's rule that instructions never
  look at tags still holds.
- **Hidden parameters come first**, before `self` and the declared
  parameters, one per user-trait bound, in declaration order. Calling
  through a witness is a field load and a closure call. Tail calls are
  still guaranteed: a call through a witness in tail position is a tail
  call.
- **A bounded generic used as a value** (`xs.map(show_one)`, where
  `show_one<T: Show>`) becomes a closure that captures its witnesses, so
  its type stays the plain function type.
- **Natives can't take user-trait bounds.** The checker rejects `native fn
  f<T: Show>`, because a native would have to call the witness, that is,
  call into Aja.

## Steps

Each step is a commit with tests, and the language works after each one.

1. ✅ **Traits and impls on concrete types.** Parse traits, `impl Trait for
   Type`, `Self`, defaults, and supertraits. Build the impl table, with
   coherence and signature checks. Make trait methods callable with `.` on
   concrete types, as direct calls. No bounds yet, so no witnesses. The
   check tests cover every diagnostic above. This step is useful by itself
   for organising code, and it tests the front end with no backend change.
   Done: `crates/frontend/src/check/traits.rs`. An impl of a trait
   registers its methods as the type's own (`Point::name`), so both
   backends compile them unchanged, and `examples/traits.aja` runs the same
   on each. Differences from the plan:
   - Default methods are parsed but rejected ("can't have a body yet").
     Checking one once means treating `Self` as a type parameter bounded by
     the trait, and that is step 2. Checking a copy per impl would give two
     bodies the same spans, and the backends look types up by span.
   - A trait can't yet require `Eq`, `Hash`, or `Ord`.
   - Where an impl may be is checked by the checker, file by file; the
     resolver checks only impls without a trait.
   - `Self` works in every impl, not only in impls of traits.
   - The LSP outline shows traits and `impl Show for Point`; the rest of
     the LSP is still step 5.
2. **User traits as bounds.** Add `Bounds`, obligations, and
   `Types::witnesses`. Add hidden parameters and witness values in the VM
   compiler, then in Cranelift (`aot/codegen.rs`). Add generics used as
   values. Add tests in `vm/tests.rs` and `tests/aot.rs` that run the same
   programs on both backends. This is the largest step.
3. **`Show`.** Add the prelude trait and its impls. Make templates go
   through it, a `T: Show` included. Turn the six `to_str` methods into
   impls: four in the prelude, one in `std::time`, one in
   `examples/strings.aja`. Remove the lookup of `to_str` by name, and add
   the migration diagnostic. Lists, options, and collections can now go in
   templates; update the README's "Strings" section.
   Done ahead of step 2, for known types: the trait, the six impls, the
   templates, and the migration diagnostic. Still to do once traits can be
   bounds: `T: Show` in templates, and impls for `List<T>`, `Option<T>`,
   `Result<T, E>`, tuples, and the collections, which need `T: Show`.
4. **`IntoIter`.** Add the prelude trait, and make `for` loops take it.
   Move the eight `iter` methods (prelude, `std::channel`,
   `std::collections`, `examples/iterators.aja`) into impls, and remove
   the lookup of `iter` by name. Generic code can now loop over a `T:
   IntoIter<U>`.
   Done ahead of step 2, except looping over a `T: IntoIter<U>`.
5. **The LSP and the editor grammar.** Hover, definitions, references, and
   completion for traits. Add `trait` and `Self` to
   `editors/vscode/syntaxes/aja.tmLanguage.json` and its tests.
6. **Docs and examples.** Add `examples/traits.aja` and a README section.
   In DESIGN.md, update roadmap item 5 and the three open questions, and
   mark `Show` done in "The standard library".

## Open questions

- **Writing `Eq` and `Ord` by hand.** Ordering a struct by one field is the
  case people will ask for. Allowing it needs natives (`sort`, `SortedMap`,
  `Heap::equal`) to call into Aja, or those natives to be rewritten in Aja
  behind a witness. It also means `==` can run user code, against rule 4.
  Today `a.compare(b)` already prefers a type's own `compare` method, while
  `<` and `sort` don't, which is a small inconsistency that this question
  should settle too.
- **Associated functions in traits** (`fn default() -> Self`,
  `fn parse(s: str) -> Option<Self>`). Dictionary passing supports them,
  because the witness doesn't need a value. But which impl is meant comes
  only from the expected type, which is a new kind of inference. They wait
  until a library needs them.
- **Specialized copies in Cranelift**, so that a hot generic loop doesn't
  pay for closure calls through a witness. Measure first.
- **Modules checked one at a time** (roadmap item 6). The impl table and
  coherence should be designed so each module's impls can be found from
  its imports alone, without a whole-program pass. The orphan rule above
  makes that possible.
