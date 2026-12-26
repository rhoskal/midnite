# Midnite

Midnite is a strongly typed, pure functional language inspired by Elm, OCaml
and Elixir. It's built on a simple idea: the code that's easiest to read
should also be the easiest to change and test.

**[Getting started](docs/getting-started.md)** — Create a project with
`midnite init`, make a test fail and use the report to fix the bug.

## Why Midnite?

- **Model your domain directly.** [Algebraic data types](docs/language.md#type-declarations)
  describe each possible case and the data it needs. [Opaque types](docs/language.md#what-a-module-exposes)
  let you enforce the rules when a value is created, so the rest of your
  program can trust it.
- **Separate the rule from the workflow.** Ordinary [higher-order functions](docs/language.md#functions-as-values)
  let you pass in the part that varies. Changing how you price an order
  doesn't have to change how you process it.
- **Report errors together or stop at the first failure.** Collect errors
  from independent checks so users can fix them all at once. For dependent
  steps, [fallible bindings](docs/language.md#fallible-bindings) with `<-`
  stop the sequence and pass the original error along.
- **Test the command you ship.** Commands are first-class values.
  [Effect handlers](docs/language.md#handlers) let you run the same command
  with scripted input and in-memory files, then check what it tried to write.
  You can even test deadlines with [simulated time](docs/language.md#simulated-time).
  `midnite test` runs [test modules](docs/language.md#tests) in `test/` and
  the examples in your documentation.
- **Test a server without starting one.** Pass requests straight to an
  [HTTP application](docs/language.md#http-servers). The [reservations tests](test/http.t/test/ConcurrencyTest.nite)
  check which claim wins and what happens when the caller goes away.

[Language reference](docs/language.md) · [Standard library](docs/library/index.md) ·
[Design notes](docs/decisions.md) · [Package research conclusions](docs/package-conclusions.md)

## Development setup

The compiler is written in OCaml. It currently generates JavaScript modules
and runs programs with Node.js.

1. Enter the development shell with `nix develop`, or copy `.envrc.example`
   to `.envrc` and run `direnv allow`. Nix supplies OCaml 5.5, Dune, Node.js
   and all build and test dependencies. No opam switch is needed.
2. Build the compiler with `just build` and run the tests with `just test`.
   The [native loop experiment](docs/compiler.md#native-code) uses Dune's C
   compiler (Clang or GCC). The [private package experiment](docs/packages.md#a-company-only-installation)
   uses Python with TUF and Freezegun for tests only.

The shell puts the built `midnite` on your `PATH`. From the repository
root, use `just run` in place of `midnite` to rebuild as needed. See the
language reference for [command-line programs](docs/language.md#command-line-programs)
and [file permissions](docs/language.md#files-and-permissions).

- `just run fmt --check stdlib test/Language test/Library test/Support` checks the
  [layout of Midnite sources](docs/language.md#formatting-source-files).
  Drop `--check` to format them in place. `just fmt` formats the OCaml compiler.
- `just run test` runs the Midnite suites in `test/Language/`, `test/Library/`
  and `test/Support/`. These also run as part of `just test`.
  To run one [JSON decoder test](test/Library/Json/DecodeTest.nite),
  try `just run test --exact Library.Json.DecodeTest.explicit_null`.
- `just run test --filter .fuzz_` runs the tests with generated inputs.
  `fuzz_` is a naming convention. Each [property](test/Library/CollectionsTest.nite)
  sets its own seed and sample count, so `--exact` replays the same cases.
- `just run test --library` runs the examples in the standard library's docs.
- `just run test test/testing.t --verbose` runs the [sample timer's tests](test/testing.t/test/Integration/CommandTest.nite).
- `just run test test/http.t` tests the [reservations API](test/http.t/src/Reservations.nite).
  `just run run test/http.t/src/Main.nite --allow-listen=127.0.0.1:8080` serves it on loopback.

### Nix package

You can use the compiler without entering the development shell. Run
`nix run . -- --help` or build `result/bin/midnite` with `nix build`.
The packaged compiler brings its own Node.js runtime. `nix flake check`
builds the package and runs the test suite.

`flake.lock` pins the toolchain and libraries. To update them, run
`nix flake update` and check the new versions with `nix flake check`.
When adding a dependency, update `dune-project` and `nix/default.nix`;
Dune generates `midnite.opam` for builds outside Nix.

### Editor setup

Make sure your editor can find `midnite` on `PATH`. The
[Zed extension](https://github.com/rhoskal/zed-midnite) starts `midnite lsp`
for you. In Neovim 0.11 or later, add this to `init.lua`:

```lua
vim.filetype.add({ extension = { nite = 'midnite' } })
vim.lsp.config('midnite', {
  cmd = { 'midnite', 'lsp' },
  filetypes = { 'midnite' },
  root_markers = { 'src', '.git' },
  flags = { debounce_text_changes = 0 },
})
vim.lsp.enable('midnite')
```

Midnite already waits for a pause before checking. Sending edits immediately
keeps unsaved changes in other buffers available for completion. Try typing
`List.` and pressing `Ctrl-X Ctrl-O` in insert mode. See the
[language reference](docs/language.md#source-text) for navigation and rename.

### Editing the standard library

To check changes in `stdlib/` as you type, set the `midnite lsp` initialization
option `standardLibrarySources` to the directory containing this compiler's
standard modules. Use an absolute path or one relative to the workspace root.
In Zed, open the compiler repository and merge this into its **project**
settings (`.zed/settings.json`), then restart the language server:

```json
{
  "lsp": {
    "midnite": {
      "initialization_options": { "standardLibrarySources": "stdlib" }
    }
  }
}
```

The directory must contain this compiler's standard modules, including
`Json.Decode.nite` with the dot. While any of them is open, the server checks
the whole library, including unsaved edits and generated `.nite.inc` files.
It checks the types of doc examples without running them.

Applications and tests still use the embedded library. To use your library
changes in them, save the files, run `just build` and restart the server.
