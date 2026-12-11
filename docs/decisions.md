# Midnite design notes

Two things live here: the reasoning behind choices that someone will be
tempted to revisit, and the questions that are still open. It is not a
history. What the language is, built or planned, is in
[language.md](language.md); the principles to work by are in
[AGENTS.md](../AGENTS.md).

When a question is settled, the outcome goes into language.md and the
question leaves this file. Keep the reasoning only if it is not obvious.

## Why it is this way

- **No currying.** It adds complexity for most engineers without a matching
  benefit. Everything about calls follows from that: parentheses, data-first
  APIs, and function types written `(Int, Int) -> Int`.
- **`fun` and `fn`, not `let`, for functions.** The parser does not need a
  keyword in front of a declaration; this is for the reader. Standard ML uses
  the same pair, and it leaves `let` to mean local values only, with no
  `let` versus `let rec` and no two idioms for defining a function.
- **Top-level values have no keyword,** as in Elm. A file and a `let` block
  then hold exactly the same declarations.
- **`List(a)`, not `List a` or `'a`.** Type application looks like a call, to
  match the rest of the language. OCaml needs the apostrophe only because its
  type names are lowercase too; here a capital letter already tells a type
  from a type variable.
- **Separate operators for `Int` and `Float`.** The operator alone tells the
  types, and the type checker needs no overloading, which matters once
  inference arrives. A `/` from two `Int`s to a `Float` would break that rule,
  so there is no plain `/` at all.
- **`div` and `mod` round down** rather than towards zero. The sign of `mod`
  then follows the right operand, so `n mod 2 == 1` finds odd numbers and
  `i mod length` stays in range when `n` or `i` is negative.
- **`-1.5` is a parsing rule, not a kind of literal.** A prefix `-` whose next
  token is a `Float` literal means `-.`, so that nobody has to write `-.1.5`.
  Precedence is untouched: `-2.0 ^. 2.0` is `-4.0`, the same shape as `-2 ^ 2`.
  OCaml makes the sign part of the literal and gets `4.` there.
- **Membership is a function, not an `in` operator.** `in` already ends a
  `let` block, so `let found = x in xs` would be ambiguous, and one operator
  over every collection would be overloading.
- **`<>` appends strings and `++` appends lists,** the pair Elixir uses. One
  operator for both would be overloading.
- **The lambda arrow is `->`,** as in Elm, OCaml and Elixir, and the branches
  of pattern matching are expected to use it too. `=>` would have bought only
  a return type annotation on lambdas, which they do without (see the grammar
  constraints).
- **No shadowing,** as in Elm. This is also the strict choice: allowing it
  later breaks no program, banning it later would. To be revisited if it
  chafes in practice.
- **`round` takes halves away from zero,** as in OCaml, Rust and C.
  JavaScript and Elm round `-2.5` to `-2`.
- **Built-in names cannot be redefined.** That falls out of no shadowing, and
  it means `round` or `floor` cannot name a parameter. Modules would ease it,
  for example as `Float.round`.

## Grammar constraints

Found with throwaway LALR(1) grammars covering declarations, calls, `if`,
`let` blocks, lambdas, operators and types. The syntax as chosen parses
without conflicts. These are the walls nearby:

- **A binding that starts with `(`** inside a `let` block, such as
  `(a, b) = pair`, reads as a call on the previous binding's value. A rule
  like "a `(` at the start of a line never continues a call" would resolve it,
  and would be the one place a newline matters. This needs settling when
  tuples arrive.
- **`let x = …` with no `in`** (F# and Gleam style) conflicts on `(` and `-`.
- **A lambda with `->` and a return annotation** conflicts once a type can
  start with a parenthesised list: `fn (a : Int) : (Int, Int) -> …` could be a
  function type. There is no conflict without the annotation, and none with
  `=>` as the lambda arrow.
- **A standalone signature line** (`square : (Int) -> Int`) conflicts with
  juxtaposed type application (`List a`). It parses cleanly with `List(a)`.

## Open questions

- **Comparisons accept both number types.** `<` works on two `Int`s or on two
  `Float`s, and `==` on any two values of one type. That is easy while every
  function is annotated, but inference needs an answer. The leaning is towards
  something like `Eq` and `Comparable`, to be explored when inference is
  designed.
- **Negating a `Float` that is not a literal** takes `-.`, as in `-.x`. Prefix
  `-` could negate either number type instead. It would be the only arithmetic
  operator that accepts both, and adding it later breaks no program. The cost
  comes with inference, where `-x` on an unannotated `x` has no single type, so
  this waits for the answer to the question above.
- **Numbers.** The goal is math that is not slow the way JavaScript's is,
  about "80% of the way" to fast, and not designed around JavaScript.
  Proposed: `Int` is a 64-bit signed integer and `Float` a 64-bit IEEE double,
  defined by the native target. Undecided: whether overflow wraps or stops the
  program. `^` makes this pressing, since on JavaScript `10 ^ 21` is already
  inexact.

Sketched in early notes and not discussed since:

- **Named arguments:** `fun add(~x : Int, ~y : Int)`, called as
  `add(~x: 1, ~y: 2)`. The worry is that passing an argument then looks like
  annotating a type.
- **Foreign functions:**
  `foreign fun bitwise_and(x : Bool, y : Bool) : Bool = "zig_bitwise_and"`.
- **Visibility:** whether functions are public or private by default, and how
  a module exposes them.
