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
- **A value is never just an `fn`.** `double = fn (x : Int) -> x * 2` is an
  error that points to `fun`. Allowing it would bring back two idioms for
  defining a function, and they would differ in power: a value cannot refer to
  itself, so only the `fun` form could recurse. That is `let` versus `let rec`
  again. Allowing it later breaks no program. The cost today is a full
  signature on a local helper, which goes away with inference.
- **Top-level values have no keyword,** as in Elm. A file and a `let` block
  then hold exactly the same declarations.
- **A value cannot use itself, even inside an `fn`.** The order of top-level
  values comes from what each definition mentions, not from what it calls: a
  function that is passed along can be called anywhere, so mentioning one
  counts as running it, and the body of an `fn` counts as part of the
  definition it is written in. That rejects programs that would run, where a
  function is built but not called until later. Allowing self-reference only
  when the definition is literally an `fn`, as OCaml's `let rec` does, would
  be sound, but it would be `fun` under a second spelling.
- **Functions cannot be compared.** No answer to `adder(3) == adder(3)` holds
  on every backend: JavaScript would compare identities and say `False`. Elm
  has the same problem and stops the program at run time; every type is known
  here, so it is a compile error. It also keeps how a function is represented
  unobservable, which is what lets a built-in function passed as a value be a
  fresh wrapper each time.
- **Argument names will not be part of a function's type.** When named
  arguments arrive, a name belongs to the `fun` that declares it: it can be
  used where that function is called by name, and a function passed as a value
  takes its arguments by position, as in Gleam and Swift. OCaml puts labels in
  the type, which complicates both its inference and passing functions around.
  This way `(Int, Int) -> Int` stays the only shape a function type has, and
  inference never sees a name.
- **The parameter of an `fn` gets its type only from a type that is already
  stated** where the `fn` is written: never from its body, from the other
  branch of an `if`, or from later uses. This is the part of inference that
  needs no engine, and everything it accepts, full inference accepts with the
  same types. Do not extend it case by case; the next step is inference
  itself.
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
- **A lambda with `->` and a return annotation** conflicts because a type can
  start with a parenthesised list: `fn (a : Int) : (Int, Int) -> …` could be a
  function type. There is no conflict without the annotation, and none with
  `=>` as the lambda arrow.
- **A parenthesised type that is not followed by `->`** is rejected, so
  `(Int)` and `(Int, Float)` mean nothing on their own today. That leaves
  tuples free to take `(Int, Float)`, and `(Int)` to become grouping or stay
  an error. Whatever tuples do, `(Int, Float) -> Bool` keeps meaning two
  parameters: a function of one tuple is `((Int, Float)) -> Bool`, as its call
  is `f((a, b))`.
- **A standalone signature line** (`square : (Int) -> Int`) conflicts with
  juxtaposed type application (`List a`). It parses cleanly with `List(a)`.

## Open questions

- **Comparisons accept both number types.** `<` works on two `Int`s or on two
  `Float`s, and `==` on any two values of one type that is not a function
  type. That is easy while every function is annotated, but inference needs an
  answer. The leaning is towards something like `Eq` and `Comparable`, to be
  explored when inference is designed. Functions would be the first type
  without an `Eq`.
- **No shadowing and the parameters of an `fn`.** The rule covers them, so
  `fn (x) -> …` is an error wherever an `x` is in scope. A parameter also
  cannot share a name with any top-level declaration, which higher-order
  functions make easier to hit: a file with `fun twice(f : (Int) -> Int, …)`
  cannot declare a top-level `f`. If the rule chafes, it will be here first.
  Letting parameters shadow, and nothing else, would be the smallest way out.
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
- **Named arguments.** Wanted, because without currying a library function
  takes all its arguments in one call, and several of them often have the
  same type, as in `String.pad(text, 10, " ")`. Open: the syntax, and whether
  a name is required at the call. The early sketch is
  `fun add(~x : Int, ~y : Int)`, called as `add(~x: 1, ~y: 2)`, and the worry
  is that passing an argument then looks like annotating a type. To be
  designed together with records, which write the same pairs of a name and a
  value, and with a pipe operator if there is one, since it decides which
  argument stays unnamed. It has to happen before the first library function
  is published: if names are required, adding one to an existing function
  breaks its callers.

Sketched in early notes and not discussed since:

- **Foreign functions:**
  `foreign fun bitwise_and(x : Bool, y : Bool) : Bool = "zig_bitwise_and"`.
- **Visibility:** whether functions are public or private by default, and how
  a module exposes them.
