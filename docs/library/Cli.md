# Cli

Programs for the command line.

`main = Cli.program(start)` leaves the call of `start` to `midnite run`.
Importing the module does not make that call. Write `import Cli` to use
this module.

- `Program`: A program that keeps its action until it is run.
- `Exit`: What the command should report when it finishes.
- `program`: Make a program without calling `start`.
- `run`: Call the action with the caller's handlers and return its exit as data.

## `Program`

```midnite
type Program<action>
```

A program that keeps its action until it is run.

The type of the action says what running it needs. For example, a
`Cli.Program<() -> Cli.Exit>` needs no operations.

```
let app : Cli.Program<() -> Cli.Exit> = Cli.program(fn () -> Cli.Success) in Cli.run(app) == Cli.Success
```

## `Exit`

```midnite
type Exit =
  | Success
  | Failure(String)
```

What the command should report when it finishes.

`Cli.Success` says nothing and gives status 0. `Cli.Failure(message)`
writes the message and a newline to standard error and gives status 1.
Only the exit of a program does this: a `main` of type `Cli.Exit` is
printed like any other value.

```
Cli.Failure("stale") /= Cli.Success
```

## `program`

```midnite
fun program(start : () uses e -> Exit) : Program<() uses e -> Exit>
```

Make a program without calling `start`.

```
Cli.program(fn () -> Cli.Failure("stale")) |> Cli.run() == Cli.Failure("stale")
```

## `run`

```midnite
fun run(app : Program<() uses e -> Exit>) uses e : Exit
```

Call the action with the caller's handlers and return its exit as data.

This is an ordinary call: a test can supply handlers and check the exit
without ending the test or printing a message.

```
let app = Cli.program(fn () -> Cli.Success) in [Cli.run(app), Cli.run(app)] == [Cli.Success, Cli.Success]
```
