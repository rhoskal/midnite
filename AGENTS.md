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

- `bin/` — command-line interface. `build`, `run`, `check`, `docs` and
  `test` work; `fmt` and `repl` are stubs until the syntax settles.
- `lib/` — compiler implementation: `frontend` (lexer, parser, and the loader
  that follows imports), `semantics` (type inference and checking), `backend`
  (JavaScript), `docs` (the reference that `midnite docs` writes), and shared
  locations and diagnostics.
- `stdlib/` — the standard library, as Midnite source. A Dune rule embeds
  every `.nite` file there in the binary.
- `test/` — Alcotest tests, plus a cram test for the CLI in `test/cli.t` that
  needs Node.js. Its programs of several files are in directories there.
- `docs/language.md` — the language reference: what is implemented, and what
  is designed but not built yet. Read it before changing the language.
- `docs/library/` — the reference of the standard library, as
  `midnite docs --library --format markdown` writes it. Do not edit a page
  there: change the doc comment in `stdlib/`, and `dune promote` after
  `just test` takes the page that it gives.
- `docs/decisions.md` — the reasoning behind the less obvious choices, and
  the open questions.
- `docs/integers.md` — the rules for checked arithmetic, the JavaScript
  boundary and the spelling of the smallest `Int`.
- `docs/effects.md` — the design and implementation plan for fallible
  bindings and managed effects. It distinguishes plans from what is built.

## Language design

These are settled. Follow them, and when a change seems to need an exception,
raise it instead of working around the rule.

- **Readable over clever.** Words where they read better than symbols: `and`,
  `or`, `not`, `div`, `mod`.
- **Pure, with managed side effects as in Elm.** `main` is a value, not a
  function.
- **No currying.** Calls use parentheses, `f(a, b)`, and APIs are data-first.
  A parameter with a `~` is given by name at every call, `f(a, ~b = 1)`, and
  such parameters come last.
- **No overloading.** A plain arithmetic operator works on `Int`s and its
  dotted twin on `Float`s; the two types never mix implicitly.
- **An `Int` is a 64-bit signed integer, and arithmetic whose answer does
  not fit stops the program.** It neither wraps round nor grows. The
  JavaScript backend uses a `bigint` for every `Int`, including in calls
  from JavaScript. A `Float`, a `Char` and a host index stay `number`s.
  The functions of `Bitwise` work on the 64 bits in two's complement.
  Shifts discard outgoing bits and take a count from 0 through 63.
- **Few operators.** A function is the default, and a new operator has to
  earn its place. The aim is a language that does not fill up with symbols,
  as Haskell's libraries do, not one that never gets another. A pipe, `|>`,
  is one that earned it: `value |> f(a)` means `f(value, a)`, and what
  stands on its right is always a call, with its parentheses.
- **Whitespace is not significant.**
- **`fun` declares a named function and `fn` an anonymous one.** A function
  with a name is always a `fun`: a value is never just an `fn`. Top-level
  values take no keyword. Local declarations go in one `let … in` block.
- **Names.** `snake_case` for values and functions. Types and constructors are
  capitalised, type variables are lowercase, and what a type is applied to
  goes in angle brackets: `List<a>`. Parentheses are for what a function or
  a constructor is given. A function that returns a `Bool` ends its name in
  `?`: `empty?`, not `is_empty`. The compiler accepts both and checks that a
  name with a `?` is a function that returns a `Bool`.
- **No shadowing.**
- **A file is a module.** Everything in it is private unless its header
  exposes it. A name from another module is written with the module in front,
  `Shape.area`, unless the import lists it, and nothing imports everything.
  A dot in the name of a module is a directory and nothing more, and a
  module has one name in a file: the one its import gives it with `as`, or
  else its whole name.
- **The standard library is part of the compiler.** Every file has its
  `Int`, `Float`, `String`, `Char`, `List`, `Option`, `Result`, `Pair` and
  `Unit` without an import.
  That brings capitalised names only: a function always has its module in
  front, as in `Float.round` and `List.map`, unless an import lists it.
- **Types are inferred.** Every annotation is optional, a `fun` is generic in
  what its definition leaves open, and a type comes from the definition, never
  from its uses. Do not add anything that inference could not handle. The
  one annotation that a program can need is on a value whose fields are
  read, where nothing in its declaration says what it is and the name of the
  field is shared.
- **Failures are values:** `Result` and `Option`. A function that has one
  way to have no answer, which the call itself tells, returns an `Option`.
  A `Result` is for a failure that the caller cannot tell from the call,
  and its error is a declared type, never a `String`. Nothing returns a
  `Result` yet, and an arithmetic operation with no answer still stops the
  program.
- **A doc comment belongs to what it documents.** `##` starts each of its
  lines, and it stands directly above the header of a module, a type, a
  function or a top-level value, with no empty line between the two.
  Anywhere else it is an error: a `#` comment is for the reader of the code.
  Its text is Markdown with the summary first, where a type with its
  arguments stands between backticks, and an example in it is a
  line of Midnite that is `True`, written the way a file that uses the
  module writes it, so only what a module exposes has one. `midnite docs`
  checks the examples and writes the reference of a module from the doc
  comments, and `midnite test` runs them.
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
  after it rely on that order. A module with dots in its name is a file in
  directories, found from the directory that holds the program, which is
  above the entry by as many directories as the entry's own name has dots.
  The loader also checks the name that an `as` gives, since that needs no
  types: no file calls a module what another module of the program is named.
- The loader takes the standard library as an argument too, a list of names
  and sources, and a test can pass another one. It gives each file of a
  program the default imports, as imports that nobody wrote, and the phases
  after it treat a file of the library like any other file. Such a file has
  no default imports, and only such a file can declare a `foreign fun`.
- The type checker checks one file at a time against the interfaces of the
  modules before it. While it checks a file, a type or a constructor goes by
  the name that file writes for it, `Shape` or `Shape.Shape`, which is what
  makes every message print it that way. A module goes by what the file
  calls it too, the name from `as` or else its whole name: a message says
  what to write with that name, and says which module it is about with the
  module's own. A qualified name is a node of its own in the AST, so the
  code that reasons about local names (tail calls, captured parameters, the
  order of values) keeps matching on `Var`. The checker reads one as a plain
  node under the name above, and the backend compiles it to a member of the
  import.
- A constructor that names its data is built and matched by name, in the
  order its type declares the names. The parser keeps a name with its value
  or its pattern, the type checker sees to the names and their order, and the
  backend goes by position: the names reach it only for the keys that an
  update changes, and so that `midnite run` can print them.
- A `let` block holds declarations and bindings that take a value apart, and
  the top level of a file only declarations, so the AST has a type for each.
  A pattern before `=` matches every value, so the backend tests nothing.
  `Unit = expression` is the one `=` binding with no name: it checks the
  whole answer and still evaluates it. `_ = expression` is not a binding.
  Before `<-` the pattern is the standard `Some` or `Ok` and matches every
  success. The backend tests just that constructor. A failure answers this
  `let`, not the function. Only in a binding do `<` and `-` together make
  an arrow: `n<-1` in an expression still means `n < -1`.
- The name of an argument is a check on the call and nothing else. The
  checker keeps the parameters of each `fun` beside its type, an interface
  carries those of the functions it exposes, and a call is checked against
  them only where it names the function. The types never see a name, and the
  backend passes the arguments in the order they are written.
- A pipe is a node of its own in the AST, with the value, the callee, the
  arguments that are written and the place of the call. The parser sees to
  it that the right of a `|>` is a call. The type checker checks the call
  with the value as its first argument, and its messages tell that value
  from the arguments between the parentheses. The backend has one function
  that says what a call is, for a call and for a pipe, and compiles the two
  alike, which is what makes a function that calls itself through a pipe a
  loop.
- The type of a value says which field a dot reads. A read whose value has
  no type yet waits for the end of the declaration it is in, as a comparison
  does, and the checker settles the reads before the comparisons. A local
  `fun` is not generic in the type of a field that is still waiting for a
  declaration around it. The checker tells the backend the place of each
  field that is read, by where its name is written.
- A reference is a list of pages, one for each module, and a page is what
  the checker says the header exposes: `Type_checker.reference`, beside
  `signatures`, which writes each declaration the same way. `Docs.Markdown`
  and `Docs.Html` each write the pages and an index, and know nothing of
  files. The Markdown is the text of the doc comments as it was written.
  The HTML is what `cmarkit` makes of it, whose output can change between
  versions, so a test looks for the parts of a page and not for a whole one.
- An example is read after the program has passed, and only by
  `midnite docs` and `midnite test`. `Example` finds the examples of a doc
  comment and parses each one where it is written, so a location in it is a
  place in the file.
  The type checker keeps the interfaces of a program that it checked, and
  checks an example against them as the one declaration of a file that
  imports the module, so a message is the one that such a file gets. Where
  it would speak of an import or name a declaration, it speaks of the
  example. `Docs.Reference` says which examples a page has.
- To be run, the examples of a module are a file. The type checker gives
  them back as one, a script that nobody wrote: it has the imports of an
  example and a function for each, `example$1`, and for one that is an `==`
  a function for each side with the type of the two. The backend compiles
  that file like any other, beside the module, and writes a runner that
  calls each example on its own and prints a line for each that is not
  `True`. `midnite test` reads those lines and reports each as a
  diagnostic, where the example is written. Nothing in a compiled program
  knows of examples.
- The lexer never fails; invalid input becomes an error token that the parser
  reports. Expressions are parsed with a Pratt parser. The magnitude of the
  smallest `Int` has a token of its own. Only as the whole operand of a
  prefix `-`, or after `-` in a pattern, does it give a value. No positive
  integer too large for an `Int` reaches the AST.
- A `<` after the name of a type opens what the type is applied to. Nothing
  else follows a type with one, and no type stands in an expression, so the
  parser tells it from a comparison without looking ahead. The `>` that
  closes the list can reach the parser as the first character of a `>=`,
  and the parser takes that token apart where it waits for a `>`. Whatever
  prints a type writes it this way too, so that what `midnite check` prints
  still parses.
- A `|` can stand in front of the first constructor of a type with more
  than one. It changes nothing in what the parser gives, so nothing after
  the parser knows of it. One in front of the only constructor of a type is
  an error, which the parser reports after that constructor, where it knows
  that no other follows. Whatever prints a type with more than one
  constructor writes a line for each behind a `|`, the way a file is laid
  out.
- A doc comment is not a token. The lexer keeps its lines beside the token
  that follows them, and the parser holds them until that token is read: a
  declaration that carries a doc comment takes them first, and lines that
  nothing took are an error there, so no other code of the parser knows of
  them. The parser checks where a doc comment stands and what
  `Doc_comment` says about its text, and puts it on the node of the header
  or the declaration. The type checker reads none of it and hands on the
  doc comments of each file, by name.
- A diagnostic points at the exact source location, says what is wrong in
  terms of the user's program and, where it can, carries a hint saying what
  to write instead. Spellings from other languages (`!=`, `&&`, `/`) get their
  own messages. Tests check messages word for word.
- The JavaScript backend builds a `Js` syntax tree and lets its printer place
  parentheses; do not concatenate source strings. Output is an ES module.
  Runtime helpers live in `runtime.ml`, start with `$`, and are emitted only
  when used. A file becomes one ES module that imports the others as
  `$Shape`, and `midnite run` gets a module of its own that imports the entry
  and prints `main`. A module with dots in its name is `$Geometry$Shape` in
  `Geometry/Shape.mjs`, whatever a file calls it, and an import path goes
  back up from where the importing module is written. A module of the
  standard library goes under `midnite/`, and is written and imported only
  where something of it is used.
- The backend goes by spelling within a file, and by what the checker says
  each import lists and what the file calls each module. The IR that
  `lib/ir.ml` is empty for would replace both.
- A `foreign fun` has no JavaScript of its own: the backend has a table of
  what a call to each compiles to, in place. A test checks that the table
  and the `foreign fun`s of the library name the same functions, so add to
  both. A foreign function builds no value of a declared type: where the
  answer is an `Option`, a function in Midnite builds it around a foreign
  function that its module keeps to itself, as `Int.to_char` does.
- The library is written in Midnite where it can be, and its functions are
  data first. What one works on has no `~`, and neither has a function that
  it applies. Every other value has one, as in
  `List.take(list, ~count = 3)`, so that a call says what each value is; a
  test checks that, for a function that a module keeps to itself as for one
  that it exposes. A value that goes through two calls or more is a
  pipeline, `text |> trim_start() |> trim_end()`, while one call is written
  as a call and a constructor is no step of one; a test checks that too.
  One that walks a list calls itself as the last thing it
  does, so that it is a loop on a list of any length; a test checks that no
  function of the library is left calling itself. What a module there does not expose is reported to a program as
  not there. The checker has a table of what other languages call the
  library's functions, `List.head` for `List.first`, and each row has a
  test. A module of the library has a doc comment and so has everything that
  it exposes, with code between backticks and with an example; a test checks
  that each is there. The CLI test runs the examples of the library with
  `midnite test --library`: each one is `True`. The code of the library is
  laid out by the rules that `docs/language.md` gives for `midnite fmt`,
  which are a pipeline with each `|>` on a line of its own, an `if` that
  ends its line with `then` and has `else` on a line to itself, a header
  with one name to a line and the comma in front, and a type with more than
  one constructor that has each on a line of its own; a test checks that.
  The doc comment is where a new function is described: its page in
  `docs/library` is written from it, a rule in `docs/library/dune` fails
  the tests when the two differ, and a new module gets a rule there.
  `docs/language.md` says what holds for the library as a whole.
- A diagnostic carries the name of its file, and a command renders it with
  the source of that file.
- Every module except the `bin/main.ml` entry point has an `.mli` with doc
  comments.

## Working here

Keep changes focused, follow existing style, and add tests for behavior changes.
Run `just fmt`, `just build`, and `just test` before finishing code changes.
Edit dependencies in `dune-project`; `midnite.opam` is generated by Dune.

Update `docs/language.md` with any change to the language, built or planned.
`docs/decisions.md` is not a history: add to it only reasoning that would
otherwise be lost or a question that is open, and remove a question once it
is settled.
