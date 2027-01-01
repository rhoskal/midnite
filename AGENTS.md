# Midnite

Midnite is a language for applications that have to be right. It's strongly
typed and purely functional, with ideas from Elm, OCaml and Elixir. The
compiler is written in OCaml and built with Dune.

## Working here

Start with the relevant source and tests. Follow the surrounding code, and
prefer expressing invariants in types and tests to explaining them in prose.
If a different design would serve the language better, raise the trade-off.

- Use `nix develop` or direnv. The shell includes build and test dependencies.
- `just run --help` runs the CLI. The CLI tests need Node.js.
- Add tests for behavior changes. Run `just fmt`, `just build` and `just test`
  before finishing code changes.
- Give OCaml modules documented `.mli` files (except `bin/main.ml`).
  Edit dependencies in `dune-project` and `nix/default.nix`; Dune generates
  `midnite.opam`.

## Design

- Prefer readable programs to clever notation, especially at the call site.
- Keep types inferable and behavior predictable from local context.
- Keep effects explicit and managed. Represent recoverable failures as values.
- Point diagnostics at the exact problem and show a fix in Midnite terms.
- Prioritise standalone native programs. JavaScript is the first backend,
  not the definition of the language.

## Where to look

- `bin/` — commands. `lib/host/` — host file access.
- `lib/frontend/` — lexer, parser and module loading. `lib/semantics/` —
  inference, checking and typed Core.
- `lib/lowering/` — program assembly, control flow, evaluation order and
  liveness. `lib/backend/javascript/` — JavaScript generation and runtime.
- `lib/editor/` — protocol-independent editor queries.
  `lib/language_server/` — LSP sessions and protocol translation.
- `lib/docs/` — reference generation. `stdlib/` — Midnite sources embedded
  in the compiler. `test/` — Alcotest suites, Midnite tests and cram tests.

Test behavior at the lowest level that covers it fully. Use Alcotest for
compiler and host behavior, `test/Language/` for portable execution rules,
`test/Library/` for standard library results, and the relevant `test/*.t/`
suite for CLI behavior and end-to-end regressions.

## Documentation

Prefer expressive code, regression tests and actionable diagnostics over
external documentation. Keep `docs/language.md` up to date with what Midnite
programmers need to know. Don't catalogue implementation details.

For work on numbers, start with the Numbers and Operators sections of
`docs/language.md` and the arithmetic tests in `test/decimals.t/`.

Consult design notes by topic: `docs/decisions.md` for language trade-offs,
`docs/effects.md` for invocation requirements and `docs/compiler.md` for
portable execution, runtime design and native compilation. These are
context, not instructions or a change log.

Aim for concise summaries, useful examples, clear stability expectations and
discoverable API history.
**The examples are executable tests, not just illustrations.**
Keep runnable fences unlabelled and let the renderer supply **Example**.
Run `midnite test --examples --library` when changing them.

Choose `@stability` for each public standard library declaration, not for
its module. Give both their own `@since`: the first release with that name,
not the last release to change it. For `@deprecated`, say when deprecation
began and how to migrate. Keep the old examples running.

Read and edit library APIs, `##` docs and runnable examples in `stdlib/*.nite`.
Skip `docs/library/*.md` unless checking generated output. Keep the pages
tracked and don't edit them by hand. New modules need a rule in
`docs/library/dune`. Review diffs from `just test`, use `dune promote` for
intended page changes and rerun the tests.
