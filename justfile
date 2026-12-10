# Midnite compiler development helpers

set positional-arguments

# Show available commands
help:
    @just --list

# Build the project
build:
    dune build

# Clean build artifacts
clean:
    dune clean

# Install project dependencies, including test dependencies
install:
    opam install . --deps-only --with-test --yes

# Run the midnite compiler (e.g. `just run --help`)
run *args:
    dune exec -- midnite "$@"

# Build and watch for changes
watch:
    dune build --watch

# Format code
fmt:
    dune fmt

# Start an interactive REPL (`Ctrl + D` to exit)
repl:
    dune utop .

# Run tests
test:
    dune runtest
