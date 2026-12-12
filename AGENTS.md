# Midnite

Midnite is a strongly typed, pure functional language that takes inspiration
from Elm, OCaml and Elixir, mostly in that order. It is general purpose: web
servers, CLIs and browser apps. The compiler is written in OCaml and built
with Dune.

## Development

Use `nix develop` or direnv for the development environment.

- `just install` — install dependencies, including test dependencies.
- `just build` — build the project.
- `just fmt` — format code.
- `just test` — run tests.

## Layout

- `bin/` — command-line interface. `build`, `run` and `check` work; `fmt` and
  `repl` are stubs until the syntax settles.
- `lib/` — compiler implementation: `frontend` (lexer, parser, and the loader
  that follows imports), `semantics` (type inference and checking), `backend`
  (JavaScript), and shared locations and diagnostics.
- `test/` — Alcotest tests, plus a cram test for the CLI in `test/cli.t` that
  needs Node.js. Its programs of several files are in directories there.
- `docs/language.md` — the language reference: what is implemented, and what
  is designed but not built yet. Read it before changing the language.
- `docs/decisions.md` — the reasoning behind the less obvious choices, and
  the open questions.

## Language design

These are settled. Follow them, and when a change seems to need an exception,
raise it instead of working around the rule.

- **Readable over clever.** Words where they read better than symbols: `and`,
  `or`, `not`, `xor`, `div`, `mod`.
- **Pure, with managed side effects as in Elm.** `main` is a value, not a
  function.
- **No currying.** Calls use parentheses, `f(a, b)`, and APIs are data-first.
- **No overloading.** A plain arithmetic operator works on `Int`s and its
  dotted twin on `Float`s; the two types never mix implicitly. Prefer a
  function to a new operator.
- **Whitespace is not significant.**
- **`fun` declares a named function and `fn` an anonymous one.** A function
  with a name is always a `fun`: a value is never just an `fn`. Top-level
  values take no keyword. Local declarations go in one `let … in` block.
- **Names.** `snake_case` for values and functions. Types and constructors are
  capitalised, type variables are lowercase, and type parameters go in
  parentheses: `List(a)`.
- **No shadowing.**
- **A file is a module.** Everything in it is private unless its header
  exposes it. A name from another module is written with the module in front,
  `Shape.area`, unless the import lists it, and nothing imports everything.
  The standard library is designed, not built: see
  [below](#modules-what-is-left).
- **Types are inferred.** Every annotation is optional, a `fun` is generic in
  what its definition leaves open, and a type comes from the definition, never
  from its uses. Do not add anything that inference could not handle.
- **Failures are values:** `Result` and `Option`, eventually. Until they
  exist, an operation with no answer stops the program.
- **When unsure, pick the stricter rule.** Loosening a rule later breaks no
  program; tightening one does.
- **JavaScript is a stepping stone to a native backend.** Do not shape the
  language around JavaScript's limits. Keep them in the backend and document
  them as backend limits.

## Compiler conventions

- The pipeline is lexer, parser, loader, type checker, code generator. The
  loader starts at the entry file and runs the first two on each file as it
  follows the imports; the later phases each cover the whole program. Each
  phase returns a `result` and stops at its first error.
- The loader takes its file access as functions, so its tests run in memory.
  It returns the files in dependency order, the entry last, and the phases
  after it rely on that order.
- The type checker checks one file at a time against the interfaces of the
  modules before it. While it checks a file, a type or a constructor goes by
  the name that file writes for it, `Shape` or `Shape.Shape`, which is what
  makes every message print it that way. A qualified name is a node of its
  own in the AST, so the code that reasons about local names (tail calls,
  captured parameters, the order of values) keeps matching on `Var`. The
  checker reads one as a plain node under the name above, and the backend
  compiles it to a member of the import.
- The lexer never fails; invalid input becomes an error token that the parser
  reports. Expressions are parsed with a Pratt parser.
- A diagnostic points at the exact source location, says what is wrong in
  terms of the user's program and, where it can, carries a hint saying what
  to write instead. Spellings from other languages (`!=`, `&&`, `/`) get their
  own messages. Tests check messages word for word.
- The JavaScript backend builds a `Js` syntax tree and lets its printer place
  parentheses; do not concatenate source strings. Output is an ES module.
  Runtime helpers live in `runtime.ml`, start with `$`, and are emitted only
  when used. A file becomes one ES module that imports the others as
  `$Shape`, and `midnite run` gets a module of its own that imports the entry
  and prints `main`.
- A diagnostic carries the name of its file, and a command renders it with
  the source of that file.
- Every module except the `bin/main.ml` entry point has an `.mli` with doc
  comments.

## Modules: what is left

Modules are built for the files of one program. The rest is designed and not
built: the Designed section of `docs/language.md` has the design and its
three remaining stages, and `docs/decisions.md` has the reasoning, the grammar
probes and the open questions. Build one stage to a change, and move what a
stage builds out of "Designed, not implemented yet" as it lands. This is what
each part of the compiler still has to change:

- **Parser and AST.** `foreign fun` becomes a top-level declaration.
  `foreign` is not reserved: it is a keyword only in front of `fun` there.
  Dotted module names and `as` are parsed already.
- **Loader.** A module that is not in the entry's directory is looked for in
  the embedded library, and every file of a program gets the default imports.
  Dotted names and `as` are rejected here as not built yet, and the reserved
  module names as not existing yet; each of those checks goes with its stage.
- **Type checker.** The table of built-in functions goes, and their types
  come from the `foreign` declarations. A flat name that a program still
  calls is reported with its new one, where a name such as `Float.round` is
  reported with its flat one today. An alias is one more name that a file
  writes for a module.
- **Code generator.** A foreign call is compiled in place, as a built-in
  function is today, and a test checks that every `foreign fun` of the
  library has an implementation. A standard module is written under
  `midnite/` and a dotted one into its directory. The backend still goes by
  spelling within a file, and by the lists of imported names the checker
  gives it; the IR that `lib/ir.ml` is empty for would replace both.
- **`stdlib/`**, at the root of the repo, will hold the standard library as
  `.mn` files, which a Dune rule compiles into the binary.

## Working here

Keep changes focused, follow existing style, and add tests for behavior changes.
Run `just fmt`, `just build`, and `just test` before finishing code changes.
Edit dependencies in `dune-project`; `midnite.opam` is generated by Dune.

Update `docs/language.md` with any change to the language, built or planned.
`docs/decisions.md` is not a history: add to it only reasoning that would
otherwise be lost or a question that is open, and remove a question once it
is settled.
