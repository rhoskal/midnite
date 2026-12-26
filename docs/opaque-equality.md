# What can `==` observe?

Why [an opaque type's module supplies its equality](language.md#giving-an-opaque-type-equality).
Run `dune runtest test/opaque-equality.t` for the [regressions](../test/opaque-equality.t/run.t).

## The test for an abstraction

Can I replace the storage while leaving the public operations, **including
those used by generic code**, alone?

The [same client](../test/opaque-equality.t/history.nite) builds `[1, 2]`
directly and by removing `0` from `[0, 1, 2]`. The two modules generate
identical reference pages. With [one list](../test/opaque-equality.t/one/Queue.nite)
each enqueue copies the preceding items. With [two stacks](../test/opaque-equality.t/Queue.nite)
enqueue is constant time. `direct` has `front = [], back = [2, 1]`;
`rest` has `front = [1, 2], back = []`.

Here are the answers **before** the change, when `==` compared through
opaque constructors. With the same predicate supplying `Eq` in both
modules, all five answers are now `True` for both representations.

| Question | One list | Two stacks |
|---|---|---|
| `Queue.equal?(direct, rest)` | True | True |
| `direct == rest` | True | False |
| `same?([Some(direct)], [Some(rest)])` using inferred `Eq` | True | False |
| `List.contains?([direct], ~element = rest)` | True | False |
| `Queue.equal?(fill([direct]), fill([rest]))` | True | False |

That **last** failure is the hard one. Even a caller careful to use the right
predicate gets the wrong answer one level up. It compares two lists of items,
so it asks `==` about each inner queue.

The [search tree](../test/opaque-equality.t/Tree.nite) denotes a set. Inserting
`[2, 1, 3]` or `[1, 2, 3]` gives different roots but the same ordered sequence.
Its lexicographic order ties them. `Set.contains?` finds the second in a set
of the first; `List.contains?` used to miss it. There isn't a `NaN` in sight.

By contrast, changing the root of a [syntax tree](../test/opaque-equality.t/values.nite)
can change the expression. And opacity needn't mean multiple representations:
`Timestamp` stores the UTC instant, while `Json.Decimal` deliberately keeps
`1` distinct from `1.0`. The compiler can't infer which distinctions matter
from the shape of the data.

## Which promise to make?

**Keep automatic equality, perhaps with an opt-out.** No migration and no
new dispatch. But the safe default would depend on authors anticipating
future representations. Removing `Eq` later breaks clients, including
`Comparable` implementations. Keeping it can silently change answers.

**Hide equality or require a named predicate.** A safe, cheap checker rule
if applied transitively. Excellent for a special question such as “same day?”
But `Date` would lose `Comparable`, `Result<Date, Error>` would lose
`Test.equal`, and nesting would need predicates passed through every layer.
Allowing structural equality only inside the owner also makes moving generic
code across a module boundary change what type-checks. A client's imports
must never decide whether a public type has equality.

**Opt in to structural equality.** The best smaller alternative. Like an
[ML `eqtype`](https://smlfamily.github.io/Basis/time.html), make eligibility
visible without exposing constructors. This works for today's canonical
dates and sorted lists. But after opting in, a queue author still has to
choose between breaking the API, leaking history and keeping a canonical
representation. A new cache field silently joins the comparison. A named
predicate on the side doesn't repair the generic case.

**Opt in with one pure predicate.** An experiment with an ordinary `Same`
constraint carried the predicate through a queue of queues and five changes
of list depth. But `==` and `List.contains?` still gave the old answers.
Another class alongside `Eq` would leave two meanings. Use the existing
constraint machinery for `Eq` itself. Requiring a canonical key instead
would still need dispatch and could force two complete lists to be
allocated just to discover a mismatch at the first element.

## Decision

A type exposed with `(..)` compares structurally, using each part's own
`Eq`. Private types and types in scripts have the same default but can
supply their own equality. That lets a queue move between a script, a
private helper and a public abstraction without changing what `==` means.
An exported `T` without `(..)` gets **no `Eq` by default**, even in its
own module. Only its owner may supply one, with the existing `implement`
syntax:

```midnite
implement Eq for Queue<a> where a : Eq = equal?

fun equal?(left, right) =
    to_list(left) == to_list(right)
```

When the type is public its implementation is too; the function can be private.
`==` on queues in this function would call it again, not access a secret
structural operator. Keep `Eq` on each type parameter for now, not arbitrary
prerequisites. This preserves inference through recursive wrappers and keeps
`Queue<() -> Int>` out. No raw function equality. An opaque implementation
can compare observations even if its *private* storage includes a function.

Keep one equality everywhere, including when only `Comparable` was requested.
Symmetry, transitivity and reflexivity alone would allow a comparison
that always returns `True`. Equal values should be interchangeable through
the public operations of the type, with the [exceptions already present
for `Float`](language.md#comparing). Equality should imply an ordering tie,
and a tie between self-equal values should imply equality. Check types,
prerequisites, purity and uniqueness; don't pretend to prove those laws,
termination or representation independence. Test alternate histories against
a public model. Where automatic comparison can silently include a cache,
a handwritten comparison can silently omit a new distinction.

Define `Map` and `Set` equality as if comparing ascending entries or elements
using `Eq`, **not** by testing membership both ways. [A set containing
`NaN` compares unequal to itself](../test/Library/CollectionsTest.nite).
The experiments build lists for clarity, allocating linear space. A balanced
tree could instead compare two in-order traversals in linear time with live
traversal state proportional to their heights. `TimeZone` compares name
and rules version without walking its [private index](../stdlib/TimeZone.nite).

An `opaque type` marker could guard against accidentally exposing constructors
in a header edit. That is separate from equality; use the owner's header for
this decision. No new marker, derivation syntax or general class system yet.

## What the constraint experiment buys us

```sh
dune exec test/core/calls.exe -- --ordered test/opaque-equality.t/same.nite 'nested?'
```

The recursive call wraps its incoming comparison in the list comparison.
The JavaScript version binds a function on each turn; it doesn't add a field
to every list cell. No finite set of specializations handles arbitrary depth.
The same principle works for [native code](compiler.md#generic-code): pass an
operation, not a promise that every value can be inspected. `Comparable`
supplies **both** operations. Never recover `Eq` by checking for an ordering tie.

Like [the inspection experiment](https://github.com/rhoskal/midnite/pull/87),
[structural providers](../lib/semantics/equality.ml) refer to implementations
for the fields of each constructor without expanding a recursive type forever.
A fast path for plain data must not skip an opaque comparison. That includes
[documentation examples](../test/opaque-equality.t/Histories.nite), whose
runner needs both operands of a top-level `==` to explain a failure.

## Precedents worth borrowing from

- [Elm](https://github.com/elm/core/blob/1.0.5/src/Elm/Kernel/Utils.js#L27-L74)
  special-cases its dictionaries and sets. Ordinary libraries cannot add that
  exception. [Gleam](https://tour.gleam.run/basics/equality/) shows why an
  [opacity marker](https://tour.gleam.run/advanced-features/opaque-types/) alone
  doesn't solve structural equality.
- [OCaml](https://github.com/ocaml/ocaml/blob/5.3/stdlib/stdlib.mli#L121-L132)
  has both polymorphic `=` and [Set.equal](https://github.com/ocaml/ocaml/blob/5.3/stdlib/set.mli#L266-L272).
  The latter doesn't change the former. [F#](https://github.com/dotnet/fsharp/blob/main/src/FSharp.Core/prim-types.fsi#L477-L501)
  offers both opt-out and custom equality; its [set](https://github.com/dotnet/fsharp/blob/main/src/FSharp.Core/set.fs#L969-L981)
  compares enumerations rather than tree shapes.
- Haskell combines [derived `Eq`](https://www.haskell.org/onlinereport/haskell2010/haskellch11.html)
  with explicit [collection instances](https://github.com/haskell/containers/blob/master/containers/src/Data/Set/Internal.hs#L1353-L1370).
  Rust's [VecDeque](https://github.com/rust-lang/rust/blob/1.89.0/library/alloc/src/collections/vec_deque/mod.rs#L2933-L2966)
  compares across different storage splits without flattening. Midnite's
  `Eq` is closer to Rust's [PartialEq](https://doc.rust-lang.org/std/cmp/trait.PartialEq.html)
  than its reflexive `Eq`. Neither cross-type comparison nor a new hierarchy
  is needed here.
