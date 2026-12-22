# What should a page of Midnite look like?

These comparisons started as hand layouts at `2fa391d` (#94). [Formatter design and CLI](design.md) · [Research on eight formatters](research.md) · [Earlier comparisons](#first-study)

## Reading in paragraphs

The first study changed indentation, punctuation, answer placement **and** blank lines at once. In `Support.Table`, A was 54 lines and C was 39. Nine of the fifteen lines saved were blank. Counting lines measured how much would fit on screen, not how easily a reader could find the next thought.

Four spaces show nesting. Two empty lines separate top-level definitions, and one sets a local function apart from its neighbours. Inside an expression, `|`, `else`, `in` and `end` show where the next part starts. Look for the three outcomes in `row`, then follow the recursive call in `walk`.

All 12 examples in this section were parsed and type-checked in context, using copies of the original modules for borrowed functions. The chosen layouts are now [formatter tests](../../test/test_formatter.ml). The `Greeting` example also runs in the [starter walkthrough](../../test/getting-started.t/run.t).

```midnite
module Support.Table exposing
    ( Row(..)
    , each
    , row
    )

import Test


# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a, b> = Row(index : Int, input : a, output : b)


fun row(input, check, ~index) =
    match check(input) with
    | Test.Pass -> Test.Pass
    | Test.Fail(message) -> Test.Fail("row " <> Int.to_string(index) <> ": " <> message)
    | Test.Different(actual, expected) ->
        Test.Different(
            actual = Row(index, input, output = actual),
            expected = Row(index, input, output = expected)
        )
    end


fun each(inputs, check) =
    let
        fun walk(remaining, ~index) =
            match remaining with
            | [] -> Test.Pass
            | input :: rest ->
                match row(input, check, ~index) with
                | Test.Pass -> walk(rest, ~index = index + 1)
                | failure -> failure
                end
            end
    in
    if List.empty?(inputs) then
        Test.Fail("empty table")
    else
        walk(inputs, ~index = 0)
```

The header is an index. Alphabetise types, constraints and effect groups together, then values and functions. Here `each` precedes `row` in the header, but `row` is still defined first. Imports and their `exposing` lists keep their written order.

### Where a paragraph begins

I tried the same control flow in elm-format 0.8.8. It puts two empty lines between definitions, one between case arms, one between local bindings and one before `else`. We tried all four in Midnite. Compare [File.error_path](../../stdlib/File.nite) with the `Error` type just above it. With one row per case, the two lists of constructors have the same outline.

Align `match` or `handle`, a standalone `with`, `|` and `end` in one column. Each arm gets its own line. Keep the answer beside `->` when the whole arm fits, otherwise put it one step below. In `row` above, the `Test.Fail` arm fits at exactly 88 columns. Making its message longer would move only that answer. In `project` below, the pipeline needs a block regardless of width.

```midnite
fun start() =
    match
        List.first(Cli.arguments())
        |> Option.and_then(Span.parse)
    with
    | Some(span) -> wait(span)
    | None -> Cli.Failure("expected a duration")
    end
```

```midnite
fun project(id, text, ~expected) =
    match Timestamp.parse(text) with
    | Err(_) -> Test.Fail("invalid instant: " <> text)
    | Ok(instant) ->
        lookup(id)
        |> Result.and_then(fn (zone) -> TimeZone.to_local(instant, ~zone))
        |> Result.map(
            fn (local) -> Pair(reading(local.date, local.time), local.offset_seconds)
        )
        |> Test.equal(~expected)
    end
```

### Give even one binding a frame

Elm also breaks a small binding after `=`. Here there's a useful Midnite distinction: let `original = now()` fit together, but keep `let` and `in` on their own lines. The result starts back at the `let` column.

```midnite
fun watch() =
    let
        original = now()
    in
    fn () -> now() /= original
```

Keep ordinary bindings together, including destructuring and fallible steps. In [Date.parse](../../stdlib/Date.nite) you can read the year, month and day down one column. Here the indentation of each pipeline shows which binding it belongs to.

```midnite
fun row(name) =
    let
        path = sources <> "/" <> name <> ".nite"
        Ok(source) <-
            File.read(path)
            |> Result.map_error(Reading)
        description =
            source
            |> String.split(~separator = "\n")
            |> summary(~taken = [])
    in
    if description == "" then
        Err(NoSummary(path))
    else
        Ok("- [" <> name <> "](" <> name <> ".md): " <> description <> "\n")
```

A local `fun` has its own body. Leave one blank line between it and the next or previous binding, even if both are functions. In this variation on [Replay.finish](../../test/testing.t/test/Support/Replay.nite), look for the two handlers and the point where the simulation runs. The final two bindings stay together.

```midnite
fun finish(ms) =
    let
        args = [Fixture.work]

        fun play() =
            handle Cli.run(Command.program) with
            | Cli.arguments() -> args
            | Console.read_line() ->
                let
                    Unit = Task.sleep(ms)
                in
                Ok("s")
            end

        fun record() =
            handle play() with lines = []
            | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
            end

        Pair(status, lines) = Task.simulate(record)
        output = List.reverse(lines)
    in
    Pair(status, output)
```

Here's the starter with the same spacing. The documentation belongs to the definition; the gap goes **above** the whole group, never between the `##` lines and `fun`.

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

### The 88-column target

Start with **88 columns**, counting indentation and punctuation. In [`project` above](#where-a-paragraph-begins), the `|> Result.map(…)` stage would take 96 columns on one line. Moving the callback to its own line brings it to 85, so `fn` and its body stay together. The other stages don't move.

Below, `if … then` would take 98 columns and the body of `describe` would take 92. The keywords frame the long condition. In the concatenation, each `<>` starts a continuation one step in. Neither needs blank lines between operands.

```midnite
fun separators?(text, clock) =
    if
        String.at(text, ~index = 10) /= Some('T')
            or String.at(clock, ~index = 5) /= Some(':')
    then
        False
    else
        True
```

```midnite
fun describe(error : Error) : String =
    Int.to_string(error.line)
        <> ":"
        <> Int.to_string(error.column)
        <> ": "
        <> error.message
```

### Commas at a call site

Keep the leading commas of `exposing` and vertical list literals, and the leading bars of sum types. These are rows of data, not separate paragraphs:

```midnite
type Change =
    | Updated
    | Unchanged


limits =
    [ Pair("0001-01-01", -1)
    , Pair("9999-12-31", 1)
    , Pair("0001-01-01", -9223372036854775808)
    , Pair("9999-12-31", 9223372036854775807)
    ]
```

Fit a list from scratch on every edit. If the last two rows of `limits` are deleted, the first two fit together on one line with `limits =`. A handwritten line break alone doesn't keep a short list vertical. A comment between rows does. [Compare the editing trade-offs](#editing).

Elm doesn't have `f(x, y)` calls. Here's [check_lists](../../test/Library/CollectionsTest.nite) twice, with the types from `midnite check` added to make **both** the definition and the call break.

**Option 1 · Leading commas.** Treat the parameter and argument lists like the module exports:

```midnite
fun check_lists
    ( property : (List<Int>) -> Test.Check<a>
    , ~seed : Int
    ) : Test.Check<Table.Row<List<Int>, a>> =
    Fuzz.check_and_shrink
        ( short_list
        , property
        , ~smaller = Fuzz.shorter_lists
        , ~seed
        , ~count = 512
        )
```

**Option 2 · Conventional argument separators (chosen).** Keep the opening parenthesis with the name. Put each parameter or argument on its own line, with a comma after all but the last:

```midnite
fun check_lists(
    property : (List<Int>) -> Test.Check<a>,
    ~seed : Int
) : Test.Check<Table.Row<List<Int>, a>> =
    Fuzz.check_and_shrink(
        short_list,
        property,
        ~smaller = Fuzz.shorter_lists,
        ~seed,
        ~count = 512
    )
```

The `)` comes back to the `fun` column before the body begins. `Fuzz.check_and_shrink` alone could be a function value; `Fuzz.check_and_shrink(` is unmistakably a call. The trade-off is that appending an argument also changes the previous line to add a comma.

## First study

**Historical alternatives.** The remainder records the first comparison and its original recommendation, C. It is not the current set of rules. [The current layout](#reading-in-paragraphs) keeps C's short answers but uses four-space indentation, two empty lines between top-level definitions and a full frame for `let`.

Try two tasks: **find what happens to the first failure**, then **check which fields differ in the two rows**.

- [Three pages](#three-pages) · [The project you get from init](#the-project-you-get-from-init)
- [Indent and width](#indent-and-width) · [Signatures](#signatures) · [Pipelines and bindings](#pipelines-and-bindings)
- [Calls and callbacks](#calls-and-callbacks) · [Data and separators](#data-and-separators) · [Alternatives and effects](#alternatives-and-effects)
- [Operators and literals](#operators-and-literals) · [Comments](#comments) · [Editing](#editing) · [Original recommendation](#original-recommendation)

## Three pages

All three are the **whole** [test/Support/Table.nite](../../test/Support/Table.nite). Same names, comments, types, recursion and control flow. Nothing here needs changes to the grammar.

I extracted the 52 Midnite blocks in this first study and parsed them with the current frontend. They also type-checked in context: whole files directly, borrowed functions in copies of their modules (including the compiler's library environment for library-only forms), isolated declarations with a script entry added. I ran the scripts and the `Greeting` and `Margin` examples. That's a check of these specimens, **not** a test of a formatter.

### A · An Elm-like outline

Four spaces. Air between definitions and alternatives. The eye can follow the first mark on each line. Here even a one-word answer gets a line. This is an interpretation for Midnite, not a claim that elm-format knows this syntax.

```midnite
module Support.Table exposing
    ( Row(..)
    , each
    , row
    )


import Test


# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a, b> =
    Row(index : Int, input : a, output : b)


fun row(input, check, ~index) =
    match check(input) with
        | Test.Pass ->
            Test.Pass

        | Test.Fail(message) ->
            Test.Fail("row " <> Int.to_string(index) <> ": " <> message)

        | Test.Different(actual, expected) ->
            Test.Different
                ( actual = Row(index, input, output = actual)
                , expected = Row(index, input, output = expected)
                )
    end


fun each(inputs, check) =
    let
        fun walk(remaining, ~index) =
            match remaining with
                | [] ->
                    Test.Pass

                | input :: rest ->
                    match row(input, check, ~index) with
                        | Test.Pass ->
                            walk(rest, ~index = index + 1)

                        | failure ->
                            failure
                    end
            end
    in
    if List.empty?(inputs) then
        Test.Fail("empty table")

    else
        walk(inputs, ~index = 0)
```

The two `Row` values are easy to compare. But `walk` looks considerably more complex than it is. Midnite already has `|`, `->` and `end` to show much of what the extra space is doing.

### B · Keep nearby things nearby

Two spaces. Let width do more of the work, indent the alternatives, attach `(` to the callee and let a short choice stay together.

```midnite
module Support.Table exposing (Row(..), each, row)

import Test

# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a, b> = Row(index : Int, input : a, output : b)

fun row(input, check, ~index) =
  match check(input) with
    | Test.Pass -> Test.Pass
    | Test.Fail(message) -> Test.Fail("row " <> Int.to_string(index) <> ": " <> message)
    | Test.Different(actual, expected) ->
      Test.Different(
        actual = Row(index, input, output = actual),
        expected = Row(index, input, output = expected)
      )
  end

fun each(inputs, check) =
  let
    fun walk(remaining, ~index) =
      match remaining with
        | [] -> Test.Pass
        | input :: rest ->
          match row(input, check, ~index) with
            | Test.Pass -> walk(rest, ~index = index + 1)
            | failure -> failure
          end
      end
  in
  if List.empty?(inputs) then Test.Fail("empty table") else walk(inputs, ~index = 0)
```

The whole helper almost fits on one small screen. But the difference between rejecting an empty input and starting a walk is now easy to miss. A slightly longer error message changes the shape of that decision.

### C · Give the control flow the left edge

One column for `match`, the bars and `end`. A short answer on the same line; a longer one indented **past** the start of the pattern. Keep `fun` bodies, choices and the module's public names vertical. Keep small calls and single-constructor types together.

```midnite
module Support.Table exposing
  ( Row(..)
  , each
  , row
  )

import Test

# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a, b> = Row(index : Int, input : a, output : b)

fun row(input, check, ~index) =
  match check(input) with
  | Test.Pass -> Test.Pass
  | Test.Fail(message) -> Test.Fail("row " <> Int.to_string(index) <> ": " <> message)
  | Test.Different(actual, expected) ->
      Test.Different(
        actual = Row(index, input, output = actual),
        expected = Row(index, input, output = expected)
      )
  end

fun each(inputs, check) =
  let
    fun walk(remaining, ~index) =
      match remaining with
      | [] -> Test.Pass
      | input :: rest ->
          match row(input, check, ~index) with
          | Test.Pass -> walk(rest, ~index = index + 1)
          | failure -> failure
          end
      end
  in
  if List.empty?(inputs) then
    Test.Fail("empty table")
  else
    walk(inputs, ~index = 0)
```

**The first proposal was C.** It's 39 lines, against A's 54 and B's 32. Cover up the names: the public interface, two definitions, inner loop, two decisions and final check are still visible. The failure path is two adjacent lines. `Test.Different(` is recognisably a call even when its arguments are long. C is close to what this module already does, apart from the header.

## The project you get from init

The hardest counterexample to C isn't deeply nested code. It's the first program a beginner edits. This was `src/Greeting.nite` from `midnite init` at #94:

````midnite
module Greeting exposing (hello)

## Greet someone by name, or the world if the name is empty.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## ```
fun hello(name) =
  let who = if name == "" then "world" else name in
  "Hello, " <> who <> "!"
````

C, applying the same rules as in a library of 30 functions:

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

That's eight extra lines. In return, replacing `name` with a longer expression doesn't push `else` or `in` around. **The strongest smaller alternative** is to keep a single export on the header line and a whole, non-nested `if` flat if it fits. It gets back all eight lines, at the price of teaching two shapes for each. I'd keep C unless this page changes your mind. Don't rewrite `hello` to dodge the choice.

Here's a second complete small application module in C, [Timer.Command](../../test/testing.t/src/Timer/Command.nite). It has an alias, an effectful `let`, a match inside a binding, a pipeline *as the subject* of another match, and a top-level value. No type annotations added.

```midnite
module Timer.Command exposing
  ( program
  )

import Cli
import Console
import Task
import Timer.Span as Span

fun wait(span) =
  let
    answer = Task.timeout(Console.read_line, ~milliseconds = Span.milliseconds(span))
    text =
      match answer with
      | Some(Ok("s")) -> "skipped"
      | _ -> "complete"
      end
  in
  match Console.write_line(text) with
  | Ok(Unit) -> Cli.Success
  | Err(_) -> Cli.Failure("could not write the result")
  end

fun start() =
  match
    List.first(Cli.arguments())
    |> Option.and_then(Span.parse)
  with
  | Some(span) -> wait(span)
  | None -> Cli.Failure("expected a duration")
  end

program = Cli.program(start)
```

`with` separates `|>` from `|`. `program` needs no second line. Imports are the opposite of the module header: keep an import's `exposing (Span)` on the line if it fits; only a long list gets the header treatment. The first proposal kept both lists in source order. The [current layout](#reading-in-paragraphs) alphabetises the module header, which also sets the order of the generated reference and examples.

## Indent and width

### What is actually in the tree?

I measured byte spans from the parser and token positions from the lexer at #94, not matches for `|` or `then` in strings. Of 228 tracked `.nite` files, 216 parse; 12 failing CLI inputs are useful negative tests. I also looked at a disposable starter and 94 local application/trial files, excluding snapshots and links. The latter aren't part of the repository or a compatibility guarantee. These are **style observations**, not estimates of how many lines a formatter would change.

| Existing source | Library | `test/Library` + `test/Support` | Local trials |
|---|---:|---:|---:|
| Files | 28 | 12 | 94 |
| Top-level `fun` bodies starting on the next line | 173/200 | 186/204 | 442/537 |
| Of those, indented **two** spaces | 173 | 186 | 442 |
| Headers on multiple lines | 28/28 | 9/12 | 10/66 |
| Multiline `if` | 72/72 | 10/17 | 128/218 |
| Multiline pipeline, counting a chain once | 49/49 | 133/137 | 26/124 |
| Multiline `match` | 90/90 | 14/14 | 313/320 |

These aren't independent votes. [The old library test](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/test/test_docs.ml#L895) **enforced** a line per pipe, breaks at `then` and `else`, a leading-comma header and a `|` per alternative in a sum type. See also the rationale in commits `1598603` (#50) and `5bfdaff` (#53). None of those says how to set a callback in a call. And [`.editorconfig`](../../.editorconfig) actually asks editors for **four** spaces in `.nite` files.

### Hold width still and change the step

The search inside [Fuzz.check_and_shrink](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/test/Support/Fuzz.nite#L51), **four spaces**, aiming for 88. Even giving the broken branches just four spaces from the bar, `let candidate … in` takes 92 columns. Removing `let` and `in` and nesting the binding still takes 89, so the call drops another line.

```midnite
fun check_and_shrink(generate, property, ~smaller : (a) -> List<a>, ~seed, ~count) =
    let first = check(generate, property, ~seed, ~count) in
    match first with
    | Test.Different(actual, _) ->
        let
            fun search(inputs, ~best, ~left) =
                if left == 0 then
                    best
                else
                    match inputs with
                    | [] -> best
                    | input :: rest ->
                        let
                            candidate =
                                Table.row(input, property, ~index = actual.index)
                        in
                        match candidate with
                        | Test.Different(_, _) ->
                            search(smaller(input), ~best = candidate, ~left = left - 1)
                        | _ -> search(rest, ~best, ~left = left - 1)
                        end
                    end
        in
        search(smaller(actual.input), ~best = first, ~left = 512)
    | _ -> first
    end
```

**Two spaces**, keeping that same four-space offset for broken branches. The offset is useful: `match candidate` starts one step beyond `input`, not directly under it. The other levels don't need four spaces to distinguish them.

```midnite
fun check_and_shrink(generate, property, ~smaller : (a) -> List<a>, ~seed, ~count) =
  let first = check(generate, property, ~seed, ~count) in
  match first with
  | Test.Different(actual, _) ->
      let
        fun search(inputs, ~best, ~left) =
          if left == 0 then
            best
          else
            match inputs with
            | [] -> best
            | input :: rest ->
                let candidate = Table.row(input, property, ~index = actual.index) in
                match candidate with
                | Test.Different(_, _) ->
                    search(smaller(input), ~best = candidate, ~left = left - 1)
                | _ -> search(rest, ~best, ~left = left - 1)
                end
            end
      in
      search(smaller(actual.input), ~best = first, ~left = 512)
  | _ -> first
  end
```

### Hold the step still and change the width

Count source characters to the last token on each existing code line, including indent, excluding comments and blank lines. For the last row only, join each top-level library signature through `=` with normal spaces, no spaces just inside parentheses.

| Longer than… | 72 | 80 | 88 | 96 | 100 |
|---|---:|---:|---:|---:|---:|
| Library, 1,997 code lines | 64 | 18 | 4 | 0 | 0 |
| Library tests + support, 1,382 | 104 | 61 | 29 | 7 | 1 |
| Joined library signatures, 200 | 56 | 43 | 25 | 18 | 16 |

**80** would break the 82-character header of [Option.and_then](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/Option.nite#L55). Compare the cost against the actual work of the function:

```midnite
fun and_then(
  option : Option<a>,
  f : (a) uses e -> Option<b>
) uses e : Option<b> =
  match option with
  | Some(value) -> f(value)
  | None -> None
  end
```

**88** keeps that header and the 86-character `Test.Fail` arm on page C intact:

```midnite
fun and_then(option : Option<a>, f : (a) uses e -> Option<b>) uses e : Option<b> =
  match option with
  | Some(value) -> f(value)
  | None -> None
  end
```

**96** also keeps this 92-character header in [List](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/List.nite#L286) intact. Read across the two `uses` and the `where`. How easy is it to pick out the result type?

```midnite
fun sort_by(list : List<a>, f : (a) uses e -> key) uses e : List<a> where key : Comparable =
  list
  |> map(fn (element) -> [Pair(f(element), element)])
  |> merge_runs()
  |> map(Pair.second)
```

At **88** I'd rather see:

```midnite
fun sort_by(
  list : List<a>,
  f : (a) uses e -> key
) uses e : List<a> where key : Comparable =
  list
  |> map(fn (element) -> [Pair(f(element), element)])
  |> merge_runs()
  |> map(Pair.second)
```

There isn't a magic column. At 80 we would split 18 more joined signatures than at 88; another eight columns buy back just seven. A 100-column target makes many tests shorter, but also keeps some very busy calls together. I'd try **88 as a soft target**, including indentation and closing punctuation, not a rule to chop up comments, paths or literals. Decide the structural breaks *before* asking what fits.

## Signatures

Three ways to arrange **the same** [Map.update](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/Map.nite#L133). The current packed row saves height but all three parameters move together:

```midnite
fun update(
  map : Map<k, v>, f : (Option<v>) uses e -> Option<v>, ~key : k
) uses e : Map<k, v> where k : Comparable =
  let previous = get(map, ~key) in
  match f(previous) with
  | Some(value) -> insert(map, ~key, ~value)
  | None -> remove(map, ~key)
  end
```

Keep the inputs by the name; stack the contract. Good when the *requirements* are long. Less good at separating two uses of `v` and three different kinds of parameter.

```midnite
fun update(map : Map<k, v>, f : (Option<v>) uses e -> Option<v>, ~key : k)
    uses e
    : Map<k, v>
    where k : Comparable =
  let previous = get(map, ~key) in
  match f(previous) with
  | Some(value) -> insert(map, ~key, ~value)
  | None -> remove(map, ~key)
  end
```

**C: split the parameters first.** The callback's `uses` belongs to its line; the function's `uses` belongs to the closing `)`. The body is unaffected by adding an annotation or another parameter.

```midnite
fun update(
  map : Map<k, v>,
  f : (Option<v>) uses e -> Option<v>,
  ~key : k
) uses e : Map<k, v> where k : Comparable =
  let previous = get(map, ~key) in
  match f(previous) with
  | Some(value) -> insert(map, ~key, ~value)
  | None -> remove(map, ~key)
  end
```

But don't split `()` or a short row of parameters if even the closing line couldn't hold the contract. Here is `Timer.Command.start` with the signature `midnite check` reports, **added for this comparison only**. Stack the clauses two steps in, returning one step for the body:

```midnite
fun start()
    uses Cli.Arguments, Console.Read, Console.Write, Task.Concurrent, Task.Wait
    : Cli.Exit =
  match
    List.first(Cli.arguments())
    |> Option.and_then(Span.parse)
  with
  | Some(span) -> wait(span)
  | None -> Cli.Failure("expected a duration")
  end
```

Same parameter rule for a bodyless declaration. These are library forms from [Task](../../stdlib/Task.nite), not forms an application can introduce:

```midnite
foreign effect Concurrent

foreign fun together(
  left : () uses e -> a,
  right : () uses e -> b,
  combine : (a, b) -> c
) uses Concurrent, e : c
```

## Pipelines and bindings

This is [Indexer.render](../../test/cli.t/index/Indexer.nite#L75). Try the Elm-like alternative: indent each stage from its input, but keep a short chain together. Notice that the *two fallible steps* look different.

```midnite
fun render() =
  let
    Ok(names) <- File.list(sources) |> Result.map_error(Reading)
    # Sort Json before Json.Decode, not Json.Decode.nite before Json.nite.
    sorted =
      names
        |> List.filter(fn (name) -> String.ends_with?(name, ~suffix = ".nite"))
        |> List.map(fn (name) -> String.take(name, ~count = String.length(name) - 5))
        |> List.sort()
    Ok(lines) <-
      sorted
        |> Task.map(row, ~limit = 4)
        |> collect(~taken = [])
  in
  if List.empty?(lines) then
    Ok("# The standard library\n")
  else
    Ok("# The standard library\n\n" <> List.join(lines, ~separator = ""))
```

**C: a pipeline is a sequence of steps, even one step.** Put the input and every `|>` in one column. Here the three names define the outline, then each group reads downwards. `~limit = 4` is an argument to `Task.map`, not `collect`. A comment between stages belongs in that column too.

```midnite
fun render() =
  let
    Ok(names) <-
      File.list(sources)
      |> Result.map_error(Reading)
    # Sort Json before Json.Decode, not Json.Decode.nite before Json.nite.
    sorted =
      names
      |> List.filter(fn (name) -> String.ends_with?(name, ~suffix = ".nite"))
      |> List.map(fn (name) -> String.take(name, ~count = String.length(name) - 5))
      |> List.sort()
    Ok(lines) <-
      sorted
      |> Task.map(row, ~limit = 4)
      |> collect(~taken = [])
  in
  if List.empty?(lines) then
    Ok("# The standard library\n")
  else
    Ok("# The standard library\n\n" <> List.join(lines, ~separator = ""))
```

The compact version saves two lines. It becomes especially tempting with `Ok(source) <- File.read(path) |> Result.map_error(Reading)`. But a width rule makes a rename promote or demote the *entire binding*. Honouring a hand break at a pipe, as Elm and Gleam do, would also work; two spellings would then survive indefinitely. The library and its tests strongly favour the vertical form, the local apps don't.

For a single simple binding, spend the space on the **result**, not the keywords. Compare the same [clock watcher](../../test/cli.t/invocation/Clocks.nite):

```midnite
fun watch() = let original = now() in fn () -> now() /= original
```

```midnite
fun watch() =
  let
    original = now()
  in
  fn () -> now() /= original
```

```midnite
fun watch() =
  let original = now() in
  fn () -> now() /= original
```

C used the last. The [revised proposal](#give-even-one-binding-a-frame) uses the middle shape with four spaces. One reading happens **now**, while the returned function reads again **later**. The same frame works for `Pair(a, b) = …`, `Unit = …`, `Some(x) <- …` and `Ok(x) <- …`. Don't indent the result again: a chain of nested `let`s shouldn't run off the page.

## Calls and callbacks

A real call from [CollectionsTest](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/test/Library/CollectionsTest.nite#L125). Three ways to break it. The first carries over the public-header punctuation; the second hangs from the first argument; the third keeps the call attached without depending on the length of the function name.

```midnite
fun check_lists(property, ~seed) =
  Fuzz.check_and_shrink
    ( short_list
    , property
    , ~smaller = Fuzz.shorter_lists
    , ~seed
    , ~count = 512
    )
```

```midnite
fun check_lists(property, ~seed) =
  Fuzz.check_and_shrink(short_list, property,
                        ~smaller = Fuzz.shorter_lists,
                        ~seed, ~count = 512)
```

```midnite
fun check_lists(property, ~seed) =
  Fuzz.check_and_shrink(
    short_list,
    property,
    ~smaller = Fuzz.shorter_lists,
    ~seed,
    ~count = 512
  )
```

**Choose the third.** Read `Fuzz.check_and_shrink` on its own: it's a perfectly good *value*. `Fuzz.check_and_shrink(` announces a call immediately. Renaming the module doesn't reindent the arguments. The price is a two-line diff when appending the last argument; Midnite has no final comma. Never turn `~seed` into `~seed = seed` or vice versa.

### A last callback with a body

A tempting special case, from [TimeZoneTest](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/test/Library/TimeZoneTest.nite#L89). Very little vertical cost, but count the parentheses on the last line.

```midnite
fun unknown_names() =
  let bad = ["", "america/New_York", "America/New_York ", "-05:00", "Mars/Olympus"] in
  Table.each(bad, fn (id) ->
    lookup(id)
    |> Result.map(TimeZone.name)
    |> Test.equal(~expected = Err(TimeZone.UnknownZone(id))))
```

**C: make the outer call do the work.** When it can't be flat, give each argument a line. Only break the `fn` after its arrow if its body still needs it. Now imagine adding another named argument after the callback.

```midnite
fun unknown_names() =
  let bad = ["", "america/New_York", "America/New_York ", "-05:00", "Mars/Olympus"] in
  Table.each(
    bad,
    fn (id) ->
      lookup(id)
      |> Result.map(TimeZone.name)
      |> Test.equal(~expected = Err(TimeZone.UnknownZone(id)))
  )
```

The reverse matters too. One long stage should **not** make all its siblings vertical calls. The `fn` below fits as soon as it's free of the `Result.map(` prefix:

```midnite
fun project(id, text, ~expected) =
  match Timestamp.parse(text) with
  | Err(_) -> Test.Fail("invalid instant: " <> text)
  | Ok(instant) ->
      lookup(id)
      |> Result.and_then(fn (zone) -> TimeZone.to_local(instant, ~zone))
      |> Result.map(
        fn (local) -> Pair(reading(local.date, local.time), local.offset_seconds)
      )
      |> Test.equal(~expected)
  end
```

## Data and separators

A list can be an argument, but it isn't an argument *list*. Compare the boundary tests in [DateTest](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/test/Library/DateTest.nite#L128), here named so they stand alone. The packed version preserves a useful grouping by **reason**:

```midnite
limits =
  [ Pair("0001-01-01", -1), Pair("9999-12-31", 1)
  , Pair("0001-01-01", -9223372036854775808), Pair("9999-12-31", 9223372036854775807)
  ]
```

Using the same delimiters as calls makes the list read as four arguments:

```midnite
limits = [
  Pair("0001-01-01", -1),
  Pair("9999-12-31", 1),
  Pair("0001-01-01", -9223372036854775808),
  Pair("9999-12-31", 9223372036854775807)
]
```

**C: leading commas on long lists**. No padding on short ones (`[]`, `[x]`, `[x, y]`). No column alignment of the numbers. If grouping is important, a comment can say why.

```midnite
limits =
  [ Pair("0001-01-01", -1)
  , Pair("9999-12-31", 1)
  , Pair("0001-01-01", -9223372036854775808)
  , Pair("9999-12-31", 9223372036854775807)
  ]
```

There's no separate record literal syntax. Use the call rule for a constructed value, including the copy source and named fields. Here's a complete script with a type, an update, field access, shorthand, a renamed field in a pattern, a wildcard and an immediate call:

```midnite
type Delivery =
  Delivery(
    recipient : String,
    attempts : Int,
    delivered : Bool,
    last_error : Option<String>
  )

fun failed(delivery, ~reason) =
  Delivery(
    ..delivery,
    attempts = delivery.attempts + 1,
    delivered = False,
    last_error = Some(reason)
  )

fun status(delivery) =
  let Delivery(recipient, attempts = count, _, last_error) = delivery in
  Pair(recipient, Pair(count, last_error))

initial =
  Delivery(recipient = "Ada", attempts = 0, delivered = False, last_error = None)

main = (fn (item) -> status(item))(failed(initial, ~reason = "unavailable"))
```

A long single constructor moves below `=` without acquiring a `|`. For a choice, the earlier Midnite design made a first `|` legal precisely so this could be regular. Compare:

```midnite
type Change = Updated | Unchanged
```

```midnite
type Change
    = Updated
    | Unchanged
```

```midnite
type Change =
  | Updated
  | Unchanged
```

I'd keep the third even for two names. Adding another case doesn't move the first one; `=` ends the head as it does everywhere else.

## Alternatives and effects

### A table, not aligned columns

Compare two layouts of [Indexer.summary](../../test/cli.t/index/Indexer.nite#L44). The syntax `("## " <> text) :: rest` is a string-prefix pattern inside a list pattern, not a comment.

```midnite
fun summary(lines, ~taken) =
  match lines with
  | ("## " <> text) :: rest -> summary(rest, ~taken = text :: taken)
  | _                       -> taken |> List.reverse() |> List.join(~separator = " ")
  end
```

```midnite
fun summary(lines, ~taken) =
  match lines with
  | ("## " <> text) :: rest -> summary(rest, ~taken = text :: taken)
  | _ ->
      taken
      |> List.reverse()
      |> List.join(~separator = " ")
  end
```

The second is C. A pattern can get longer without shifting every other answer. The [current layout](#where-a-paragraph-begins) also uses `|` to separate arms.

### The same landmarks for handle

[Replay](../../test/testing.t/test/Support/Replay.nite) exercises both handlers in one function. The first answers directly; the second carries state. A compact answer such as `| Console.read_line() -> let Unit = Task.sleep(ms) in Ok("s")` saves space but hides a suspension. In C:

```midnite
fun finish(ms) =
  let
    fun play() =
      handle Cli.run(Command.program) with
      | Cli.arguments() -> [Fixture.work]
      | Console.read_line() ->
          let Unit = Task.sleep(ms) in
          Ok("s")
      end

    fun record() =
      handle play() with lines = []
      | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
      end
  in
  Task.simulate(record)
```

A bigger target, from [the invocation tests](../../test/cli.t/invocation/state.nite). Keep the state with `with`, not with the first answer:

```midnite
fun nested() =
  handle
    let
      first = take()
      Unit = set(15)
    in
    Pair(first, take())
  with inner = take()
  | take() -> Pair(inner, inner + take())
  | set(to) -> Pair(Unit, to)
  end
```

### One complete effectful script

Read `uses e` twice: once on the callback, once on `changes`. The group `Meter` bounds `e`, but isn't the name of an operation. `take` is called with `~step`; its answer binds by **position**. No formatter should add a `~` to `step` in the branch.

```midnite
effect Meter =
  ## Read the counter and advance it.
  fun take(~step : Int) : Int
end

constraint Label<a> =
  fun label(value : a) : String
end

implement Label for Int = decimal

fun decimal(n) =
  Int.to_string(n)

fun changes(
  sample : () uses e -> a,
  ~separator : String
) uses e : String where a : Label, e fits (Meter) =
  label(sample()) <> separator <> label(sample())

fun replay(start) =
  handle changes(fn () -> take(~step = 2), ~separator = " to ") with count = start
  | take(step) -> Pair(count, count + step)
  end

main = replay(9)
```

It runs to `Pair("9 to 11", 13)`. The extra line under `fun decimal` is an intentional cost. `fun decimal(n) = Int.to_string(n)` is fine by itself, but interspersing one-line and block definitions makes a file harder to skim. `effect` and `constraint` use a block even with one member, so adding a doc comment or operation doesn't reshape the head. `implement` has a provider name, not a function body.

## Operators and literals

A long condition can look like part of the success path. Compare these tests adapted from [Timestamp](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/Timestamp.nite#L179):

```midnite
fun separators?(text, clock) =
  if String.at(text, ~index = 10) /= Some('T')
    or String.at(clock, ~index = 5) /= Some(':') then
    False
  else
    True
```

```midnite
fun separators?(text, clock) =
  if
    String.at(text, ~index = 10) /= Some('T')
      or String.at(clock, ~index = 5) /= Some(':')
  then
    False
  else
    True
```

I'd give a genuinely multiline condition that second frame, as for a multiline `match` subject. Keep a flat `if condition then` together. `else if` continues at the original column; never build a staircase of `else` blocks.

Consider the same expression with trailing breaks, a hand-grouped continuation, and a predictable leading break per operand:

```midnite
fun describe(error : Error) : String =
  Int.to_string(error.line) <> ":" <>
  Int.to_string(error.column) <> ": " <> error.message
```

```midnite
fun describe(error : Error) : String =
  Int.to_string(error.line)
    <> ":" <> Int.to_string(error.column)
    <> ": " <> error.message
```

```midnite
fun describe(error : Error) : String =
  Int.to_string(error.line)
    <> ":"
    <> Int.to_string(error.column)
    <> ": "
    <> error.message
```

I like the middle one most for [this message](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/Json.nite#L89). It groups punctuation by meaning. I would still ship the last: no guessing that a string is a separator. Break at the loosest operator first; keep each tighter expression together when it fits. A continuation is one step in, unlike a pipeline. Don't reassociate the tree to get a prettier line.

### A spacing test you can run

The input is legal, including both occurrences of `<-` and the `>=` after `Int`. One of the apparent arrows is a comparison.

```midnite
numbers:List<Int>= [0xFF,0b101,1_000]
fun small?(n)=n<-1
fun parse(s)=let Some(n)<-String.to_int(s) in Some(not small?(n))
main=Pair(parse("-2"),Pair((-2)^2,-2^2))
```

```midnite
numbers : List<Int> = [0xFF, 0b101, 1_000]

fun small?(n) =
  n < -1

fun parse(s) =
  let Some(n) <- String.to_int(s) in
  Some(not small?(n))

main = Pair(parse("-2"), Pair((-2) ^ 2, -2 ^ 2))
```

Both give `Pair(Some(False), Pair(4, -4))`. Keep even redundant parentheses. `not` takes a space, `-` and `-.` attach to the operand. Leave `-1.5`, `-.x`, `1.0e-3`, `-0x8000_0000_0000_0000`, `'\u{1F600}'` and `"😀"` in the author's spelling. Don't turn an escape into a character or vice versa. Don't split a dotted name, field access or `~label`.

## Comments

The plain `#` comments in the successfully parsed corpus were all standalone. **That is a coverage hole**, not permission to move a trailing comment. This script is a deliberate adversarial example, not a library convention:

```midnite
# Milliseconds, in order.
delays =
  [ 10 # first retry
  , 20
  , 40
  ]

main =
  [
    10, # first retry
    20,
    40
  ]
# The last retry is still below the deadline.
```

Same data. In the first list the comma is *after* the comment. In the second it is *before*. Keep the comment attached to the same token, even if that means switching the list to end-of-line separators. Don't slide it to a new line above `20` or to the top of the file. The same issue occurs before `)`, after `=`, on a branch arrow, between stages and at EOF. `###` is also plain text, not `##` documentation.

### A counterexample to “just line up the comments”

I ran `midnite test --examples` on this module. It passes. Notice the **two spaces before** the `##` on the `leaf` line.

````midnite
module Margin exposing (text)

## A page.
## ```
## """
  ##   leaf
##   """ == "  leaf"
## ```
text = "  leaf"
````

Moving that `##` to column one, **without changing any text after it**, makes the example fail: the left side becomes `"leaf"`. The example reader preserves source columns; the closing quotes set the amount of indent removed. Comparing just the doc strings in the AST would miss this. Normally the formatter aligns every `##` with its declaration. Here the markers start in different columns and a line could open a multiline string, so it keeps the original margins. In either case, everything from `##` onwards stays as written.

Likewise, in a program, the lines from the opening `"""` through the closing `"""` are one literal, including indentation, escapes, empty lines and apparent comments. Prefer an occasional odd margin to silently changing a string. Format around that token.

## Editing

**Append a case to an already expanded list.** With leading commas, even the old last line is untouched:

```diff
   [ Pair("0001-01-01", -1)
   , Pair("9999-12-31", 1)
   , Pair("0001-01-01", -9223372036854775808)
   , Pair("9999-12-31", 9223372036854775807)
+  , Pair("1970-01-01", 0)
   ]
```

End-of-line separators have the opposite advantage when changing the *first* item. With no legal final comma, appending looks like this:

```diff
-  Pair("9999-12-31", 9223372036854775807)
+  Pair("9999-12-31", 9223372036854775807),
+  Pair("1970-01-01", 0)
```

**Insert a stage.** No movement of the argument, the old stage, or the binding. Inlining a short pipe would make this a replacement of the whole line.

```diff
     Ok(names) <-
       File.list(sources)
+      |> Result.map(List.sort)
       |> Result.map_error(Reading)
```

**Shorten a table.** Suppose a longer list was laid out like the first version below. Delete everything after the third item, or start with the second version from scratch.

```midnite
cases =
  [ Pair(0, "none")
  , Pair(1, "one")
  , Pair(2, "many")
  ]
```

```midnite
cases = [Pair(0, "none"), Pair(1, "one"), Pair(2, "many")]
```

Three defensible answers:

- **Keep a deliberate split.** Both survive. Excellent for a little table. But the formatter can create that same split on overflow. Deleting the extra row won't undo it. With leading separators, a signal like “newline immediately after `[`” even disappears on the first print.
- **Recognise a table.** Make both vertical when the items are constructor calls. But a list of `Some`s isn't necessarily a table, and replacing a row with a named value could reflow everything.
- **Fit from scratch.** Both become the second. Least expressive for short tables; predictable after an edit and easy to explain. **My recommendation.** Preserve real comments and paragraph gaps, not arbitrary wraps. No magic comma or formatter directive.

## Original recommendation

**C: fixed shapes for decisions and steps, fit the data inside them.** The first study tried two-space steps and an 88-character target. Headers, alternatives, pipelines and choices have an outline even in a tiny file. Calls still look like calls. Use the same style in the starter, applications, library and tests.

One last test of the combination: [Json.collection](https://github.com/rhoskal/midnite/blob/2fa391d2e115b3118aee4d51258423108fcdc967/stdlib/Json.nite#L209), including its local recursive parser. Can you see where an empty collection is accepted, where a comma forces another item, and where parsing can fail? There are no special rules for `Result`, `Json` or parser code.

```midnite
# Only the initial position admits a closing delimiter instead of an item.
fun collection(
  chars : List<Char>,
  read : (List<Char>) -> Result<Parsed<a>, Failure>,
  build : (List<a>) -> Value,
  ~close : Char
) : Result<Parsed<Value>, Failure> =
  let
    fun more(input, ~taken) =
      let
        Ok(Parsed(item, after)) <- read(input)
        items = item :: taken
        next = space(after)
      in
      match next with
      | ',' :: rest ->
          rest
          |> space()
          |> more(~taken = items)
      | _ ->
          let
            message = "expected ',' or '" <> Char.to_string(close) <> "'"
            Ok(tail) <- expect(next, ~wanted = close, ~message)
            values = List.reverse(items)
          in
          Ok(Parsed(build(values), tail))
      end

    start = space(chars)
  in
  if List.first(start) == Some(close) then
    Ok(Parsed(build([]), List.drop(start, ~count = 1)))
  else
    more(start, ~taken = [])
```

Return to the [revised examples](#reading-in-paragraphs) or the [design proposal](design.md) for the current layout rules, how to protect the program and what `midnite fmt` would do on disk.
