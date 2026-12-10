# Midnite Language 

A new, general purpose language that takes inspiration from Elm, Elixir and Ocaml.

## Philosophy

- Code aesthetics matter
- Compilers should help produce better code, not block you
- Built-in support for handling failures
- Readability over cleverness
- Thoughtful design over compromises

### Development setup

1. Enter the Nix shell: `nix develop` (or let `direnv` do it automatically)
2. Before installing, make sure your package index is up to date: `opam update`
3. Then install the project's dependencies: `make install`
4. Build project: `make build`
