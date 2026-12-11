# Midnite decision log

A running record of language and compiler decisions, so the reasoning is not
lost again. Each entry says who decided it and when. What the compiler
actually implements is described in [language.md](language.md).

## Decided

Hans, 2026-12-11:

- **Purpose.** General purpose: web servers, CLIs, and browser apps like Elm.
- **Backends.** JavaScript first, as a stepping stone. Native code (written by
  hand, no LLVM) is the real target and is shelved for now. The language must
  not be shaped around JavaScript's limitations.
- **JS output.** ES modules, not CommonJS.
- **Purity.** Pure, with managed side effects like Elm.
- **Entry point.** A required `main`, as in Elm and Haskell.
- **Types.** Annotations are required on functions at first. Full Elm/OCaml
  style inference is the eventual goal.
- **File extension.** `.mn`.
- **No currying.** Calls use parentheses and APIs are data-first.
- **Functions.** `fun` declares a named function; `fn` will be the anonymous
  form. Standard ML uses the same pair. `let` stays about values.
- **Top-level values are bare, as in Elm:** `main : Int = …`, with no `let`.
  A file and a `let` block therefore hold the same declarations.
- **Local bindings.** One Elm-style `let … in` block, rather than OCaml-style
  `let … in let … in` chains.
- **Whitespace is not significant.**
- **Naming.** Function names are `snake_case`. Type names are capitalised and
  type variables are lowercase: `List(a)`, not `List a` and not OCaml's `'a`.
  (OCaml needs the apostrophe only because its type names are lowercase too.)
- **Built-in types.** `type Unit = Unit` and `type Bool = True | False`.
- **Lambdas.** Parameters may be annotated; the return type may not (see
  grammar findings).
- **Parser.** A Pratt parser for expressions.
- **First slice.** Includes `Bool`, comparisons and `if`.
- **Failures.** Long term: `Result` and `Option` types. For the slice: whatever
  is easiest and does not hold back work.
- **Tooling.** The evaluator and formatter are removed, and the `repl` and
  `fmt` commands are "not implemented yet" stubs until the syntax settles. The
  old code is in git history at `56d6449`.
- **Operators.** Hans's list, as it stands after the revisions below:

  | Group | Operators | Status |
  |---|---|---|
  | Equality | `==` `/=` | Implemented |
  | Comparison | `<` `<=` `>` `>=` | Implemented |
  | Boolean | `and` `or` `not` `xor` | Implemented |
  | Int arithmetic | `+` `-` `*` `div` `mod` `^` | Implemented |
  | Float arithmetic | `+.` `-.` `*.` `/.` `^.` | Implemented |
  | Range | `..` | Not yet; needs lists |
  | Append | `<>` | Not yet; needs strings and lists. See open questions |
  | Cons | `::` | Not yet; needs lists |
  | Type | `:` with `->` | `:` implemented; `->` needs function types |

Hans, 2026-12-11, on Claude's recommendations after the first slice. These
replace parts of the first operator list, which had `/` dividing two `Int`s
into a `Float`, `**` for `Float` powers, `^` listed as both xor and `Int`
power, and `in` / `not in` for membership:

- **One rule for arithmetic.** A plain operator takes `Int`s and gives an
  `Int`; the same operator with a dot takes `Float`s and gives a `Float`. No
  arithmetic operator works on both, as in OCaml: the operator alone tells the
  types, and the type checker needs no overloading.
- **`xor` stays a word,** like `and`, `or` and `not`. That frees `^` for `Int`
  power, and `Float` power is `^.` rather than `**`.
- **There is no plain `/`.** `div` divides `Int`s and `/.` divides `Float`s.
  A `/` from `Int`s to a `Float` was the one operator that broke the rule
  above, and it left no way to divide two `Int`s into an `Int`.
- **`div` rounds down, and `mod` is the remainder that goes with it:**
  `-7 div 2` is `-4` and `-7 mod 2` is `1`. The sign of `mod` follows the right
  operand, so `n mod 2 == 1` finds odd numbers and `i mod length` stays in
  range when `n` or `i` is negative. This replaces the remainder whose sign
  follows the left operand.
- **Conversions are functions:** `to_float`, `round`, `floor`, `ceiling` and
  `truncate`. `Int` and `Float` never mix implicitly.
- **Membership is a function** such as `List.contains(xs, x)`, not an `in`
  operator. `in` already ends a `let` block, so `let found = x in xs` would be
  ambiguous; one operator over every collection would be overloading; and a
  function keeps the grammar small.
- **`-1.5` is accepted.** A minus sign in front of a `Float` literal negates a
  `Float`. Hans's concern was that `-.1.5` reads oddly and would trip people
  up; nobody has to write it now. `-.` is still what negates a `Float` that is
  not a literal, as in `-.x` (see open questions).

## Chosen while building the first slice

Claude, 2026-12-11. Each of these was needed to make the slice work and was
not covered by a decision above. They lean strict on purpose: loosening a rule
later does not break existing programs, tightening one does.

- **`Float` is in the slice,** so that the split between `Int` and `Float`
  operators is exercised from the start. Literals need digits on both sides of
  the point; there is no exponent form.
- **Precedence**, loosest first: `or`, `xor`, `and`, `not`, comparisons,
  `+ -`, `* div mod`, prefix minus, `^`, call. The dotted operators sit with
  their plain counterparts. Comparisons cannot be chained. `not` sits below
  comparisons so that `not a == b` means `not (a == b)`.
- **Negation is typed like the other operators:** `-` negates an `Int` and
  `-.` negates a `Float`. (Since revised: `-1.5` is accepted.)
- **Division by zero** with `/.` gives `Infinity` or `NaN`, as floats do.
  (`div` and `mod` by zero stop the program; see below.)
- **No shadowing**, as in Elm: a name cannot be redefined while another
  definition of it is in scope.
- **Scoping.** Top-level declarations see each other in any order, and
  top-level values are initialised in the order they need each other. Inside a
  `let` block, each declaration sees the ones above it.
- **Annotations on values are optional.** Their type follows from the
  expression, which needs no inference engine.
- **Functions are not values yet**, so a function name can only be called.
- **Output.** `midnite build` writes `<name>.mjs` next to the source and
  exports every top-level declaration. `midnite run` executes it with Node and
  prints `main`: an `Int` as digits, a `Float` always with a decimal point, a
  `Bool` as `True` or `False`.
- **`Int` on JavaScript** is a JavaScript number, exact up to 2^53 - 1. An
  integer literal beyond that is a compile error.
- **Diagnostics.** Each phase stops at its first error. A message carries a
  location, the source line, and sometimes a hint.
- **Tests.** Alcotest for the lexer, parser, type checker and code generator;
  one Dune cram test (`test/cli.t`) for the `build` and `run` commands. The
  cram test and `midnite run` need Node, which is now in the Nix dev shell.

## Chosen while revising the operators

Claude, 2026-12-11. Details the decisions above left open:

- **`-1.5` is a parsing rule, not a new kind of literal.** A prefix `-` whose
  next token is a `Float` literal means `-.`. Nothing else changes, so a power
  still binds tighter than the minus in front of it: `-2.0 ^. 2.0` is `-4.0`,
  the same shape as `-2 ^ 2` being `-4`. (OCaml reads `-2. ** 2.` as `4.`,
  because there the sign is part of the literal.) Spaces after the minus make
  no difference.
- **Built-in names cannot be redefined.** The built-in functions are in scope
  everywhere and there is no shadowing, so `round`, `floor`, `ceiling`,
  `truncate` and `to_float` cannot name a function, a value, a parameter or a
  binding. Modules would ease this, for example as `Float.round`.
- **`round` takes halves away from zero:** `round(2.5)` is `3` and
  `round(-2.5)` is `-3`, as in OCaml, Rust and C. JavaScript and Elm round
  `-2.5` to `-2`.
- **Operations with no answer stop the program:** `div` and `mod` by zero, `^`
  with a negative exponent, and converting a `Float` that is `NaN`, infinite or
  too large for an `Int`. These are the first candidates for `Result` once it
  exists. `0 ^ 0` is `1`.
- **Other languages' spellings get their own errors.** `/`, `//`, `%` and `**`
  each say what to write instead, like `!=`, `&&` and `||` already did.
- **On JavaScript,** `div`, `mod` and `^` call small helper functions rather
  than `/`, `%` and `**`, which leave the integers or give `NaN`. A module
  only includes the helpers it uses. `to_float(n)` is `n + 0`, which turns the
  negative zero that `Int` arithmetic can produce into a plain zero.

## Open questions

For Hans:

- **Negating a `Float` that is not a literal** still takes `-.`, as in `-.x`.
  If that turns out to be a sticking point as well, prefix `-` could negate
  either number type. It would be the only arithmetic operator that accepts
  both, and it can be added later without breaking any program. The cost
  comes with inference: `-x` on an unannotated `x` has no single type.
- **Comparisons already accept both number types:** `<` works on two `Int`s or
  on two `Float`s, and `==` on any two values of one type. That is easy while
  every function is annotated. With full inference it runs into the same
  problem and needs an answer, such as Elm's `comparable` or OCaml's
  polymorphic comparison.
- **`<>` as one append operator** for strings and lists is overloading too,
  the same question that made membership a function.
- **Shadowing.** Banned for now, as in Elm. OCaml and Elixir allow it.

Still parked:

- **Numbers.** Constraint from Hans: not slow at math the way JavaScript is,
  not designed around JavaScript, about "80% of the way" to fast. Proposed:
  `Int` is a 64-bit signed integer and `Float` is a 64-bit IEEE double, defined
  by the native target. Undecided: overflow behaviour (wrap or trap). `^`
  makes this pressing: on JavaScript `10 ^ 21` is no longer exact and prints as
  `1e+21`.
- **Lambda arrow.** `fn (x) -> x * 2` as planned, or `=>` so that `->` appears
  only in types.

## Grammar findings

Tested 2026-12-11 with throwaway `ocamlyacc` grammars (LALR(1)) covering
declarations, calls, `if`, `let` blocks, lambdas, operators and types. The
grammars were not kept.

- A leading keyword is not needed for parsing: no keyword, `let`, and `fun`
  all parse without conflicts, because calls require parentheses and so an
  identifier can never continue an expression.
- The chosen combination parses without conflicts: `fun` declarations, bare
  values, and an Elm-style block holding both, with `List(a)`, tuple and
  function types.
- In an Elm-style block, a binding that starts with `(`, such as
  `(a, b) = pair`, conflicts with a call on the previous binding's value.
  OCaml-style `let (a, b) = pair in …` chains do not have this conflict. A rule
  such as "a `(` at the start of a line never continues a call" would resolve
  it, and would be the one place a newline matters. This needs settling when
  tuples arrive.
- `let x = …` with no `in` (F#/Gleam style) conflicts on `(` and `-`.
- A lambda written with `->` and a return annotation conflicts on `->` once a
  type can start with a parenthesised list: `fn (a : Int) : (Int, Int) -> …`
  could be a function type. There is no conflict without the return annotation,
  and none with `=>` as the lambda arrow.
- A standalone signature line (`square : (Int) -> Int`) conflicts with
  juxtaposed type application (`List a`). It parses cleanly with `List(a)`.
