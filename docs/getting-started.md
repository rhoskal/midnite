# Getting started with Midnite

Let's start with a command that greets you by name. Then we'll make a
change that looks fine when we run it, and let a test show us who we forgot.

Midnite is a strongly typed, pure functional language. If that's new to
you, we'll start by separating two small jobs: **choosing the words** and
**writing them to the terminal**.

## Get the compiler

If you already have `midnite` and `node` on your `PATH`, [skip to the
project](#say-hello).

For now, build Midnite from source. You'll need Git and [Nix](https://nixos.org/download/)
on macOS or Linux. In a terminal, go to the directory where you keep your
projects and run:

```sh
git clone https://github.com/rhoskal/midnite.git
cd midnite
nix develop
```

If Nix says experimental features are disabled, use
`nix --extra-experimental-features 'nix-command flakes' develop` instead.
The first time, the shell downloads and builds development tools. This can
take longer than the rest of the tutorial. Once you get a prompt again:

```sh
just build
midnite --version
node --version
cd ..
```

You should see two version numbers. Midnite compiles to JavaScript and
uses Node.js to run programs and tests. **Stay in this shell.** It makes
both commands available outside the compiler repository, not system-wide.
In a new terminal, run `nix develop` in the `midnite` checkout again.

## Say hello

Let's put our project in a new directory called `hello`. From here on,
type the lines starting with `$`, without the `$` itself.

```console
$ midnite init hello
Created a Midnite project:
  README.md
  src/Main.nite
  src/Greeting.nite
  test/GreetingTest.nite

Try it:
  cd 'hello'
  midnite run src/Main.nite -- Alice
  midnite check src/Greeting.nite
  midnite test
```

The three `.nite` files are the program and its test. `README.md` keeps
these commands and Midnite's naming conventions handy. There's nothing
to configure or install.

If you're already inside an empty `hello` directory, run `midnite init`
instead and skip the `cd` below.

```console
$ cd hello
$ midnite run src/Main.nite -- Alice
Hello, Alice!
$ midnite run src/Main.nite
Hello, world!
```

Try your own name instead of `Alice`. The `--` tells Midnite that what
follows belongs to your program. Try a first and last name, too.

## Find the words

`src/Main.nite` starts the command. We'll come back to it. Open
`src/Greeting.nite` in your editor first:

````midnite
module Greeting exposing
    ( hello
    )


## Greet someone by name, or the world if the name is empty.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## ```
fun hello(name) =
    let
        who =
            if name == "" then
                "world"
            else
                name
    in
    "Hello, " <> who <> "!"
````

Start at `fun hello(name)`. `fun` defines a function called `hello`
with one input, `name`. The `if` chooses a value: `"world"` if the name
is empty (`""`), otherwise the name itself. `let` calls that value `who`.
After `in`, `<>` joins three pieces of text. That's the function's answer.

Notice what `hello` *doesn't* do. It never reads arguments or prints a
line. Give it the same name and you get the same text back. That's a
**pure function**.

You don't have to line things up by hand. Run `midnite fmt` from `hello/`
to format the project, or `midnite fmt --check` to list files that need
formatting without changing them. The starter is already formatted, so
either command finishes quietly.

Ask Midnite what it knows about the function without running it:

```console
$ midnite check src/Greeting.nite
fun hello(name : String) : String
```

`name : String` says the input is a string of text. The final `: String`
says the answer is a string too. We never wrote those types. Midnite
worked them out from the definition: we compare `name` with a string and
return a string. That's **type inference**.

## Two ways to check a greeting

```console
$ midnite test
1 test passed
1 documentation example passed
```

Where did the second check come from? The `##` lines are documentation.
Inside the block marked with three backticks, `==` asks whether the two
sides are equal. `midnite test` runs that example and checks that the
answer is `True`.

The header makes this file a **module** named `Greeting`. Listing `hello`
under `exposing` lets other files call `Greeting.hello`, just as the
example does.

Open `test/GreetingTest.nite`:

```midnite
module GreetingTest exposing
    ( empty_name
    )

import Greeting
import Test


fun empty_name() =
    Test.equal(Greeting.hello(""), ~expected = "Hello, world!")
```

`import` lets us use another module. `Test.equal` compares what we got
with what we wanted. The first argument is the result we're checking.
`~expected` marks the answer we wanted, so we can tell the two apart.

How do you know which arguments to name? Look at the
[`Test.equal` declaration](library/Test.md#equal): `actual` has no `~` and
`~expected` does. **Use the same `~` marks in the call**, in the same
order. It's not a rule about the second argument. For instance,
`List.range(~from = 1, ~through = 3)` names both ends and gives `[1, 2, 3]`.

Midnite finds files ending in `Test.nite` under `test/` and calls the test
functions listed in their headers. Here, `empty_name()` tries the case
Alice's example missed.

## Make a mistake on purpose

Can we make the function shorter? In `src/Greeting.nite`, keep the header
and the `##` lines. Replace everything from `fun hello` onwards and save:

```midnite
fun hello(name) =
    "Hello, " <> name <> "!"
```

```console
$ midnite run src/Main.nite -- Alice
Hello, Alice!
```

Looks right. What do you think will happen when we run the tests?

```console
$ midnite test
FAIL  GreetingTest.empty_name

test/GreetingTest.nite:10:5: error: the values differ

 10 |     Test.equal(Greeting.hello(""), ~expected = "Hello, world!")
    |     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

expected: "Hello, world!"
actual:   "Hello, !"

Run again:
  midnite test --exact GreetingTest.empty_name 'test/GreetingTest.nite'

0 tests passed
1 test failed
1 documentation example passed
```

**Line 10, column 5** points to the comparison that caught the bug. That
tells us where to look, not necessarily what to edit. In `actual`, the
comma and exclamation mark are still there, but there's nobody between
them. We joined the empty string into the greeting instead of `"world"`.

The shorter function still takes a `String` and returns a `String`. It
even passes Alice's example. Only the test for an empty name caught it.

Undo the edit in `src/Greeting.nite` and save. Copy the command under
**Run again** to check just that test, then run everything:

```console
$ midnite test --exact GreetingTest.empty_name 'test/GreetingTest.nite'
1 test passed
$ midnite test
1 test passed
1 documentation example passed
```

## Handle a pasted name

Suppose you copy a name and pick up a few extra spaces. The quotes here
keep those spaces in the argument:

```console
$ midnite run src/Main.nite -- '  Sam Lee  '
Hello,   Sam Lee  !
```

Let's keep the space **between** the names but lose the ones at the ends.
This time, write down the result you want *before* changing `hello`.
Add `pasted_name` to the header of `test/GreetingTest.nite` and a second
function at the bottom. Here's the whole file:

```midnite
module GreetingTest exposing
    ( empty_name
    , pasted_name
    )

import Greeting
import Test


fun empty_name() =
    Test.equal(Greeting.hello(""), ~expected = "Hello, world!")


fun pasted_name() =
    Test.equal(Greeting.hello("  Sam Lee  "), ~expected = "Hello, Sam Lee!")
```

Run `midnite test`. Only `GreetingTest.pasted_name` should fail. Look for:

```text
expected: "Hello, Sam Lee!"
actual:   "Hello,   Sam Lee  !"
```

[`String.trim`](library/String.md) removes whitespace from both ends.
`String` is available without an import. What if the name is *all* spaces?
Trim **before** choosing who to greet, and add that case to the
documentation. Here's the new `src/Greeting.nite`:

````midnite
module Greeting exposing
    ( hello
    )


## Ignore spaces around the name. Greet the world if nothing is left.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## Greeting.hello("   ") == "Hello, world!"
## ```
fun hello(name) =
    let
        trimmed = String.trim(name)
        who =
            if trimmed == "" then
                "world"
            else
                trimmed
    in
    "Hello, " <> who <> "!"
````

```console
$ midnite test
2 tests passed
2 documentation examples passed
$ midnite run src/Main.nite -- '  Sam Lee  '
Hello, Sam Lee!
```

Both counts went up. Adding one line to the documentation gave us a
check for another case, without writing another test function.

## Who actually prints the greeting?

We changed the command without touching `src/Main.nite`. Open it now:

```midnite
module Main exposing
    ( main
    )

import Cli
import Console
import Greeting


fun start() =
    let
        name = List.join(Cli.arguments(), ~separator = " ")
    in
    match Console.write_line(Greeting.hello(name)) with
    | Ok(Unit) -> Cli.Success
    | Err(_) -> Cli.Failure("Could not write the greeting.")
    end


main = Cli.program(start)
```

Start at the bottom. `start` is a function; `start()` is a call.
`Cli.program(start)` keeps the function for `midnite run` to call later.

`Cli.arguments()` gets the words you typed. `List.join` puts a space
between them, or gives `""` if there aren't any. That's how the empty
string in our first test gets into the real program.

`Console.write_line` tries to print the greeting. `match` picks what to
do with the result. `Ok(Unit)` means the write succeeded. On `Err(_)`,
we report a failure. The `_` ignores the details of the error.

```console
$ midnite check src/Main.nite
fun start() uses Cli.Arguments, Console.Write : Cli.Exit
main : Cli.Program<() uses Cli.Arguments, Console.Write -> Cli.Exit>
```

Look at `uses`. Getting arguments and writing a line are **effects**:
`start` needs help from outside the function to do them. Midnite inferred
those needs too. `hello` had no `uses` at all. That's why our tests can
check the words directly, without starting a command or capturing output.

## Where next?

- Run `midnite docs src/Greeting.nite -o reference` and open
  `reference/Greeting.html` in your browser. You'll find the type Midnite
  inferred alongside the examples you just ran.
- Browse the [standard library](library/index.md) for more functions with
  examples, or use the [language reference](language.md) to look up syntax.
- Curious how to [test a whole command](language.md#test-imports-and-effects)?
  See how a small [timer](../test/testing.t/src/Timer/Command.nite) gets
  [scripted input](../test/testing.t/test/Support/Replay.nite) so its
  [tests](../test/testing.t/test/Integration/CommandTest.nite) can check
  what it prints without waiting for a real clock.
