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
- **Operators.** Hans's list:

  | Group | Operators | Status |
  |---|---|---|
  | Equality | `==` `/=` | Implemented |
  | Comparison | `<` `<=` `>` `>=` | Implemented |
  | Boolean | `and` `or` `not` `xor` | Implemented |
  | Remainder | `mod` | Implemented |
  | Int arithmetic | `+` `-` `*` `/` (`/` returns a `Float`) | Implemented |
  | Float arithmetic | `+.` `-.` `*.` `/.` `**` | Implemented |
  | Int power | `^` or `pow` | Not yet; see open questions |
  | Membership | `in`, `not in` | Not yet; see open questions |
  | Range | `..` | Not yet; needs lists |
  | Append | `<>` | Not yet; needs strings and lists |
  | Cons | `::` | Not yet; needs lists |
  | Type | `:` with `->` | `:` implemented; `->` needs function types |

## Chosen while building the first slice

Claude, 2026-12-11. Each of these was needed to make the slice work and was
not covered by a decision above. They lean strict on purpose: loosening a rule
later does not break existing programs, tightening one does.

- **`Float` is in the slice.** `/` on two `Int`s returns a `Float`, so `Float`
  is reachable from pure `Int` code. Literals need digits on both sides of the
  point; there is no exponent form.
- **Precedence**, loosest first: `or`, `xor`, `and`, `not`, comparisons,
  `+ -`, `* / mod`, prefix minus, `**`, call. Comparisons cannot be chained.
  `not` sits below comparisons so that `not a == b` means `not (a == b)`.
- **Negation is typed like the other operators:** `-` negates an `Int` and
  `-.` negates a `Float`, so `-1.5` is an error.
- **`mod` is the remainder** whose sign follows the left operand, like OCaml's
  `mod` and JavaScript's `%`. `mod` by zero stops the program.
- **Division by zero** with `/` or `/.` gives `Infinity` or `NaN`, since the
  result is a `Float`.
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

## Open questions

Raised by the first slice, for Hans:

- **`^` is listed twice**, as boolean xor and as integer power. Which is it?
  Today `xor` is a word and neither meaning of `^` exists.
- **Integer division.** With `/` returning a `Float`, nothing divides two
  `Int`s into an `Int`. Elm has `//`; Elixir has a `div` function.
- **`in` as a membership operator collides with `let … in`.** In
  `let found = x in xs`, the parser cannot tell which `in` this is. Membership
  needs another spelling, or a function.
- **Negative float literals.** Should `-1.5` be accepted, as OCaml does for
  literals, instead of requiring `-.1.5`?
- **Shadowing.** Banned for now, as in Elm. OCaml and Elixir allow it.
- **`mod` semantics.** Remainder (sign of the left operand) or floored modulo
  (sign of the right operand)?

Still parked:

- **Numbers.** Constraint from Hans: not slow at math the way JavaScript is,
  not designed around JavaScript, about "80% of the way" to fast. Proposed:
  `Int` is a 64-bit signed integer and `Float` is a 64-bit IEEE double, defined
  by the native target. Undecided: overflow behaviour (wrap or trap).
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
