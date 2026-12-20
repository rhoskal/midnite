# Midnite Language 

A new, general purpose language that takes inspiration from Elm, Elixir and Ocaml.

## Philosophy

- Code aesthetics matter
- Compilers should help produce better code, not block you
- Built-in support for handling failures
- Readability over cleverness
- Thoughtful design over compromises

## A first program

```
fun factorial(n : Int) : Int =
  if n <= 1 then 1 else n * factorial(n - 1)

main : Int =
  factorial(5)

test "zero factorial is one" = factorial(0) == 1
```

- `just run run factorial.nite` compiles the file and runs it with Node.js,
  printing `main`.
- `just run build factorial.nite` writes `factorial.mjs`, an ES module.
- `just run check factorial.nite` checks the program and prints the types
  of its functions and values.
- `just run docs Shape.nite -o reference` writes the reference of a module
  from its doc comments, and `just run docs --library -o reference` that of
  the standard library.
- `just run test factorial.nite` runs [named tests and doc examples](docs/language.md#tests-and-examples)
  in the file and its ordinary dependencies. A test can use private names;
  a doc example shows what a caller can write. Neither goes into a build.
  Add `--check` to check both without running them or starting Node.js.

For a [command-line program](docs/language.md#command-line-programs), try
`just run run test/cli.t/command/Greeting.nite`. Its `main` is a value too:
`Cli.program(start)` leaves the call to `start` to the host. The
[interactive greeting](test/cli.t/command/Ask.nite) asks for a name.

[File operations](docs/language.md#files-and-permissions) are denied by
default. Grant reads and writes separately. To copy a text file named
`original` to `copy.txt`:

```sh
just run run test/cli.t/files/Copy.nite --allow-read=original --allow-write=copy.txt
```

The [indexer](test/cli.t/index/Indexer.nite) uses
[`Task.map`](docs/language.md#structured-concurrency) to read up to four
sources at once. Check the index from this repository without granting
any writes:

```sh
just run run test/cli.t/index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md
```

To test the [update command](test/cli.t/index/Update.nite) without touching
any files, run its tests. They call `Cli.run(main)` with in-memory file
handlers and `Task.simulate`:

```sh
just run test test/cli.t/index/Update.nite --list
just run test test/cli.t/index/Update.nite --filter 'denied write'
```

See [docs/language.md](docs/language.md) for what the language supports so far,
[docs/library](docs/library/index.md) for the reference of the standard
library, and [docs/decisions.md](docs/decisions.md) for the reasoning behind
it.

### Development setup

1. Enter the Nix shell: `nix develop` (or let `direnv` do it automatically)
2. Before installing, make sure your package index is up to date: `opam update`
3. Then install the project's dependencies: `just install`
4. Build project: `just build`
