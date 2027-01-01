# Cli

Define a command-line program, read its arguments and report its exit status.

Write `import Cli` and `main = Cli.program(start)`. Only `midnite run`
on that entry point calls `start` automatically. To test the program
under your own handlers, use `Cli.run`.

**6 stable** · Since 0.1.0

- `Arguments`: Read the arguments passed to a command.
- `arguments`: The command's arguments in order, or `[]` if none were passed.
- `Exit`: The outcome a command reports when it finishes.
- `Program`: A command-line action packaged for later execution.
- `program`: Make a program without calling `start`.
- `run`: Call the action with the caller's handlers and return its `Cli.Exit`.

## `Arguments`

```midnite
effect Arguments =
  fun arguments() : List<String>
end
```

Read the arguments passed to a command.

A handler can supply them when testing the command with `Cli.run`.

**Example**

```midnite
handle Cli.arguments() with | Cli.arguments() -> [] end == []
```

**Stable** · Since 0.1.0

## `arguments`

```midnite
fun arguments() uses Arguments : List<String>
```

The command's arguments in order, or `[]` if none were passed.

The source file and options of `midnite run` aren't included. Use
`--` to pass options through to the program. For example,
`midnite run greet.nite -- --name Ada` gives `["--name", "Ada"]`.

**Example**

```midnite
handle Cli.arguments() with
  | Cli.arguments() -> ["--name", "Ada"]
  end == ["--name", "Ada"]
```

**Stable** · Since 0.1.0

## `Exit`

```midnite
type Exit =
  | Success
  | Failure(String)
# derives Eq
```

The outcome a command reports when it finishes.

For `Cli.Success`, `midnite run` exits with status 0. For
`Cli.Failure(message)`, it writes the message and a newline to
standard error and exits with status 1.

This only applies to the result of a `Cli.Program`. A `main` of type
`Cli.Exit` is printed like any other value.

**Example**

```midnite
Cli.Failure("stale") /= Cli.Success
```

**Stable** · Since 0.1.0

## `Program`

```midnite
type Program<action>
```

A command-line action packaged for later execution.

The action's type says which effects it needs. For example, a
`Cli.Program<() -> Cli.Exit>` needs no handlers.

**Example**

```midnite
let app : Cli.Program<() -> Cli.Exit> = Cli.program(fn () -> Cli.Success) in Cli.run(app) == Cli.Success
```

**Stable** · Since 0.1.0

## `program`

```midnite
fun program(start : () uses e -> Exit) : Program<() uses e -> Exit>
```

Make a program without calling `start`.

With `main = Cli.program(start)`, `midnite run` calls `start` once
after initialisation. Importing the module doesn't run the command.

**Example**

```midnite
Cli.program(fn () -> Cli.Failure("stale")) |> Cli.run() == Cli.Failure("stale")
```

**Stable** · Since 0.1.0

## `run`

```midnite
fun run(app : Program<() uses e -> Exit>) uses e : Exit
```

Call the action with the caller's handlers and return its `Cli.Exit`.

Each call runs the action again. A test can supply handlers and check
the exit without terminating the process or printing a failure message.

**Example**

```midnite
let app = Cli.program(fn () -> Cli.Success) in [Cli.run(app), Cli.run(app)] == [Cli.Success, Cli.Success]
```

**Stable** · Since 0.1.0
