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
  itself, so only the `fun` form could recurse or be generic. That is `let`
  versus `let rec` again. Allowing it later breaks no program.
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
- **A declaration's type comes from its own definition, never from its
  uses.** Inference could let the first call of `max` decide whether it
  compares `Int`s or `Float`s, or the first use of `keep = identity` decide
  what `keep` works on, as OCaml's weak type variables do. A type would then
  depend on code far from the definition, and on the order that code is
  checked in. So what a definition leaves open is either generic, for a `fun`,
  or an error.
- **Only a `fun` is generic; a value has one type.** Making values generic
  would be sound, since the language is pure, and Elm does it. It would also
  be a second way to define a generic function, `id2 = compose(id, id)`, and
  on a native backend a generic value has to be either boxed or computed again
  for each type it is used at. Loosening this later breaks no program. Lists
  will raise it again with `empty = []`.
- **A type variable in a signature is a promise, not a wish.**
  `fun f(x : a) : a = x + 1` is an error. OCaml accepts the same thing and
  quietly makes it `int -> int`, so an annotation there cannot be trusted to
  say that a function is generic. A type variable stays in scope through the
  body for the same reason that names are not shadowed: one name means one
  thing while it is in scope. And `x : int` is an error rather than a variable
  called `int`, which would make a function generic by a slip of the shift
  key.
- **Every inferred type can be written as an annotation.** This is what rules
  out giving `max` a type that needs a constraint before there is a way to
  write the constraint.
- **`List(a)`, not `List a` or `'a`.** Type application looks like a call, to
  match the rest of the language. OCaml needs the apostrophe only because its
  type names are lowercase too; here a capital letter already tells a type
  from a type variable.
- **Separate operators for `Int` and `Float`.** The operator alone tells the
  types, and the type checker needs no overloading. Inference depends on it:
  `fun double(x) = x * 2` needs no annotation because `*` can only mean
  `Int`s. A `/` from two `Int`s to a `Float` would break that rule, so there
  is no plain `/` at all.
- **Prefix `-` negates an `Int` and nothing else;** a `Float` that is not a
  literal takes `-.`. Letting `-` negate either was an open question while
  every function was annotated, because allowing it later broke no program.
  That is no longer true: `fun f(x, y) = -x < -y` compiles because `-` says
  `Int`, and would stop compiling the day `-` could mean both.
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

- **Generic comparisons.** `<` works on two `Int`s or on two `Float`s, and
  `==` on any two values of one type that is not a function type. For now the
  type has to be known inside the declaration that compares, so
  `fun max(a, b) = if a > b then a else b` is an error until a parameter is
  annotated, and there is one `max` per number type. The leaning is still
  towards something like `Eq` and `Comparable`, where functions would be the
  first type without an `Eq`. Every program accepted today compares at a known
  type, so constraints would only accept more. What has to be designed first:
  how a constraint is written in a signature; what it costs on a native
  backend, where a generic `max` needs either a dictionary passed to it or one
  copy per type, neither of which JavaScript makes visible; and whether a
  custom type gets equality by itself or has to ask for it. The last one makes
  this a question to settle together with custom types. Two shortcuts were
  rejected: defaulting to `Int`, as Standard ML does, which is silent and
  makes `max(1.5, 2.5)` fail far from its cause; and `==` on any type, as in
  Elm, which would let a generic function compare functions.
- **No shadowing and the parameters of an `fn`.** The rule covers them, so
  `fn (x) -> …` is an error wherever an `x` is in scope. A parameter also
  cannot share a name with any top-level declaration, which higher-order
  functions make easier to hit: a file with `fun twice(f : (Int) -> Int, …)`
  cannot declare a top-level `f`. If the rule chafes, it will be here first.
  Letting parameters shadow, and nothing else, would be the smallest way out.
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
- **Showing where a type was settled.** A parameter or a local value without
  an annotation gets its type from the first use that needs one, and the
  error lands on a later use that disagrees. The hint says so in words,
  "`n` has no annotation, so its type comes from how it is used, and an
  earlier use made it an Int", but not where the earlier use is. Sometimes
  it cannot say even that:

  ```
  fun total(f, x) =
    f(x) + f(1.5) + x
  ```

  The error is at the last `x`, "`+` needs an Int on each side, but this is a
  Float", and nothing says that `f(1.5)` is what made `x` a `Float`. Showing
  the place is two pieces of work, and they can land separately.

  The first is a diagnostic with a second location. `Diagnostics.t` holds one
  location, one message and one hint, and `render` shows one source line. A
  second location with a source line of its own changes what every phase
  prints, and other messages are waiting for it: "`x` is already defined"
  could show the first definition, a call with the wrong number of arguments
  could show the `fun`, and a result that does not fit its annotation could
  show the annotation. All there is to design is how the output looks.

  The second is the type checker remembering where, and that has questions:

  - *Which use.* A type is often settled in steps and through other names.
    Above, `f(x)` ties `x` to the parameter of `f` and `f(1.5)` makes that
    parameter a `Float`: the first settles nothing and the second does not
    mention `x`. Showing only the use that made the type concrete is simple
    and sometimes puzzling. Showing the whole chain explains it and can get
    long.
  - *Whose mistake.* The first use wins only because of the order of
    checking: left to right, and a declaration after what it mentions. The
    reader may well have meant the later use. The message has to show two
    uses that disagree, not a rule and the code that broke it, and "must be
    a Bool, but this is an Int" leans towards the first.
  - *Where to keep it.* On each type variable when it is solved, which means
    either that `Types.unify` learns about locations or that the checker
    keeps a table beside it. Or nowhere: once an error is found, the
    declaration is checked a second time with a trace. That costs a correct
    program nothing, because a phase stops at its first error.

  One fact bounds all of it. A type never comes from a use outside the
  declaration, or outside the group of functions that call each other, so
  the place to show is always nearby and in the same file.

  When: on a branch of its own, because it changes no accepted program, after
  custom types and pattern matching and before lists and strings. The
  branches of a pattern match have to agree, and a pattern settles the type
  of what it matches, so pattern matching is the largest new source of "an
  earlier use" and the questions above should be answered with it in view.
  Lists and strings are when functions get long enough for the missing place
  to cost time. The second location can come sooner, with the first message
  that wants it.
- **Reporting more than one error.** Each phase stops at its first error. The
  type checker reports a comparison whose type was never settled only when
  its declaration ends, so a mistake further down in the same declaration is
  reported first, although it comes second in the file. Putting the two in
  order means checking on after an error, which is most of the way to
  reporting several errors in one run. That is a decision about every phase,
  and nothing needs it yet.

Sketched in early notes and not discussed since:

- **Foreign functions:**
  `foreign fun bitwise_and(x : Bool, y : Bool) : Bool = "zig_bitwise_and"`.
- **Visibility:** whether functions are public or private by default, and how
  a module exposes them.
