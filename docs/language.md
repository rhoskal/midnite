# Midnite language reference

Save this as `numbers.nite`:

```midnite
fun double(n) =
    n * 2


main =
    List.range(~from = 1, ~through = 4)
    |> List.map(double)
    |> List.take(~count = 3)
```

`midnite run numbers.nite` prints `[2, 4, 6]`. `midnite check numbers.nite`
shows the types: `double` takes and returns an `Int`, and `main` is a
`List<Int>`.

`List.range` [names](#named-arguments) both ends of the range. Each
[pipe](#the-pipe-operator) `|>` passes a list as the first argument of the
next call. `List.map` applies `double` to each number. `List.take` keeps
the first three results: `numbers |> List.take(~count = 3)` means
`List.take(numbers, ~count = 3)`.

Run `midnite lint` for suggestions across the project or
`midnite lint numbers.nite` for just this file.

In the compiler repository, use `just run` in place of `midnite`.

- **Writing code:** [Source text](#source-text) · [Formatting](#formatting-source-files) ·
  [Declarations](#declarations) · [Named arguments](#named-arguments) ·
  [Expressions](#expressions) · [Functions as values](#functions-as-values) ·
  [Operators](#operators) · [Pipes](#the-pipe-operator)
- **Data:** [Types and literals](#types-and-literals) · [Exact decimals](#exact-decimals) ·
  [Bytes](#bytes) · [Type declarations](#type-declarations) · [Fields](#fields) ·
  [Pattern matching](#pattern-matching) · [Fallible bindings](#fallible-bindings) ·
  [Type inference](#type-inference) · [Constraints](#constraints)
- **Organising a program:** [Modules](#modules) · [Standard library](#the-standard-library) ·
  [Dates and timestamps](#dates-and-timestamps) · [Named time zones](#named-time-zones) ·
  [JSON](#json) · [Tests](#tests) · [Doc comments](#doc-comments) · [Running examples](#running-the-examples)
- **Effects:** [Invocation requirements](#invocation-requirements) ·
  [Handlers](#handlers) · [Command-line programs](#command-line-programs) ·
  [Arguments, environment and time](#arguments-environment-and-time) ·
  [File permissions](#files-and-permissions) · [HTTP servers](#http-servers) ·
  [Concurrency](#structured-concurrency)
- **Execution:** [Run-time failures](#failures-at-run-time) · [JavaScript output](#javascript-output)

For individual functions, see the [standard library reference](library/index.md).

## Source text

Source files are UTF-8 text with the extension `.nite`. Diagnostics count
columns in characters, not bytes. The first underline marks the error. A
labelled underline can show why, for example by pointing to a callback's
signature in another file.

If your editor supports the Language Server Protocol, configure it to run
`midnite lsp` over standard input and output. In Zed, the
[Midnite extension](https://github.com/rhoskal/zed-midnite) starts it for you.
The server checks open `.nite` files when you pause typing, open, save or close
a file. Editing an import can update errors in its callers before you save.
If your editor watches project files, changes to unopened imports count too.
Each check reports the first compiler error or, if the file passes, its lint
warnings. It never runs your code.

Completion suggests names in scope, even while an expression is unfinished.
Type `List.` to see public names such as `map` and `empty?`, or `Span.` after
`import Timer.Span as Span`. In a call, signature help shows which argument
comes next. For example, in `values |> List.take(` the [pipe](#the-pipe-operator)
already supplies the list, so completion offers `~count`. Type `~` to ask for
a [named argument](#named-arguments).

When a file checks, hover over a name to see its type at that use and any
[doc comment](#doc-comments). For example, if `fun id(x) = x`, hovering over
`id` at its declaration shows `fun id(x : a) : a`, but at `id(42)` it shows
`fun id(x : Int) : Int`. In an `exposing` list you see the public signature:
an opaque type doesn't show its constructors there.

**Go to Definition** follows a name to its declaration, including local
bindings and names from other files. In `Span.parse`, select `Span` for the
module or `parse` for the function. The editor can also list document symbols
in any file that parses, even if it has a type error.

**Find References** follows the binding, not the spelling. It includes
`exposing` lists and checked [examples](#examples-in-a-doc-comment), not
ordinary comments or strings. In `Span.parse`, select `Span` to find uses of
that file's alias or `parse` to find uses of the function. Open the project
root in your editor to include unopened callers in the same source and test trees
as [the formatter](#formatting-source-files). Otherwise the server can only
show references it can check from open files and their imports.

**Rename** checks the proposed change before offering edits. For example,
renaming a local `width` to `size` turns the shorthand `~width` into
`~width = size` without changing the function's parameter. If the search is
incomplete, a caller fails to check or a name would refer to something else,
the server declines the rename. It doesn't rename modules, the `main` entry
or public standard-library names.

Editors that support versioned edits can also offer **Quick Fixes** for lint
warnings. Replace an unused positional parameter with `_`, or add `?` to a
predicate's name and update its uses. Keep every file that needs an edit
open so the editor can check its version. The server never writes the files.

Applications use the compiler's embedded standard library. Its signatures and
docs are available on hover, but there are no files to jump to. If you're
[editing the library itself](../README.md#editing-the-standard-library), you
can opt into checking and navigating its sources separately.

Indentation and line breaks don't group expressions. `#` starts a comment
to the end of the line. A [doc comment](#doc-comments)
starts with `##` and belongs directly above a declaration.

Names use ASCII letters, digits and `_`, never a digit first. Values,
functions, fields and parameters start with a lowercase letter or `_`;
`snake_case` is conventional. Types, constructors, constraints, effect groups
and module names start with a capital. Type and effect variables start with a
lowercase letter. A function name can end in [a single `?`](#predicates).

Reserved words: `fun` `fn` `let` `in` `if` `then` `else` `and` `or` `not`
`div` `mod` `type` `match` `handle` `with` `end` `where` `module` `import`
`exposing` `as`. Adding `?` doesn't make one a name. `constraint`, `implement`,
`for`, `effect`, `uses`, `fits` and `foreign` are names outside their special forms.

### Formatting source files

Run `midnite fmt` in a project to format its sources in place. It prints
only the paths it changes. Use `--check` in CI or to see what would change.
Neither command loads imports, checks types, runs examples or needs Node.js.

```sh
midnite fmt                         # the current project
midnite fmt src/Main.nite test      # particular files or directories
midnite fmt --check                 # list differences without writing
midnite fmt --stdout src/Main.nite  # preview one file
midnite fmt --stdin < src/Main.nite # format a buffer, writing to stdout
```

With no paths the search starts in the current directory. A project selects
`src/` if present, otherwise the directory itself, plus `test/` if present.
Each tree includes visible `.nite` files, including scripts and helpers.
Only directories starting with an ASCII capital letter are searched below
those roots, excluding `*.t` fixtures. This isn't a Git ignore rule. Name
other directories such as `scripts/` explicitly. Overlapping paths select a
file once. No symbolic links are followed.

The formatter uses one style, with four spaces per step and an 88-character
target including indentation. See [Support.Table](../test/Support/Table.nite)
for a complete example.

In a module header, `midnite fmt` sorts the `exposing` list in two
alphabetical groups: types, constraints and effect groups first, then
values and functions. `(..)` and comments move with the name. For example,
`exposing (row, Row(..), each)` becomes `Row(..)`, `each`, `row`, one per line.
[Reference pages](#doc-comments) and [tests](#tests) follow header order.
Imports, including their `exposing` lists, and declarations stay in place.

Formatting preserves explicit parentheses, literal spellings and comments.
It aligns `##` with the declaration it documents, without changing the
text after `##`. It keeps uneven margins when a multiline string could
depend on them. It doesn't reflow examples or reindent the inside of a
multiline string. Such text can extend past the target. The formatter adds
the optional first `|` to a type with several constructors. A file using
CRLF keeps it; otherwise the formatter generates LF.

`--check` exits 0 when clean and 1 for differences. Invalid input or an I/O
error gives 123, incorrect command usage 124, and an internal failure 125.
An empty selection is an error. Only regular, singly linked files are
accepted. You can check a read-only file. To replace a file, Midnite must
be able to preserve its permissions and ownership; access controls or
extended attributes can prevent this.

Midnite parses every selected file and verifies and stages changes before
replacing any file. A syntax error leaves the entire selection alone.
Replacement is atomic **per file**, not across a project. If publication
fails partway through, already replaced files are reported and stay
formatted.

With `midnite lsp`, **Format Document** formats the current editor buffer,
even if it has type errors. A syntax error leaves the buffer alone. For editors
without a language server, use `midnite fmt --stdin` instead. In either case,
turn off automatic trailing whitespace removal on save: those spaces can be
part of a multiline string.

## Declarations

A file has an optional [module header and imports](#modules), then declarations
in any order, with no separators. Use `fun` for a named function and no
keyword for a value. A file can also declare [types](#type-declarations),
[constraints and implementations](#constraints) and [effects](#invocation-requirements).

```midnite
fun factorial(n : Int) : Int =
    if n <= 1 then
        1
    else
        n * factorial(n - 1)


main = factorial(5)
```

Annotate any parameter, result or value with `: Type`, or let the compiler
[infer it](#type-inference). A written result type without `uses` also
promises a pure call. Functions can call themselves or each other. A value
can't depend on itself, even through a function it mentions but never calls,
or inside an anonymous function.

A file without a header is a **script**. It must define `main` as a value,
not a function. `midnite run` prints that value unless it's a [command-line
program](#command-line-programs). A `String` prints as plain text. Inside
another value it keeps its quotes and escapes, as in `["a", "two\nlines"]`.
Numbers print as their module's `to_string` writes them. For example,
`Rational.fraction(6, ~over = -8)` prints `Ok(-3/4)`.
[Binary data](#bytes) prints as a byte count and a short hexadecimal preview,
not raw output. Other constructors print with their data, including field
names. A function inside a value prints as `<function>`.

### Predicates

`fun even?(n) = n mod 2 == 0` declares a function returning `Bool`. The `?`
is part of the name, including when passing `even?` to `List.filter`. It
promises a `Bool`, not purity. A function returning `Bool` needn't use `?`,
though the library does. A value, field or parameter can't use it.

### Named arguments

```midnite
fun clamp(n, ~low, ~high) =
    if n < low then
        low
    else if n > high then
        high
    else
        n


fun digit(n) =
    clamp(n, ~low = 0, ~high = 9)


main = List.map([-2, 3, 14], digit)
```

**Calling a function.** Name exactly the arguments marked `~` in the
signature. For `clamp`, pass `n` by position and name `~low` and `~high`.
Supply every argument in declaration order. There are no defaults.
Write `~low : Int` in a declaration and `~low = 0` in a call, with no
space after `~`. If a variable has the same name, `~low` is short for
`~low = low`.

This rule applies when you call a `fun` or operation by its own name,
including through an import or a [pipe](#the-pipe-operator). Names aren't
part of the function type. If `clamp` is passed as `f`, call `f(n, 0, 9)`
by position. [Constructor fields](#named-data) use names without `~`.

**Choosing which parameters to name.** You can name none, some or all.
Positional parameters come first. The body must use every named parameter.
The standard library chooses names by role, not by counting arguments:

- Put the value you're working on first, without a name. Leave an obvious
  callback positional too: `List.map(numbers, double)`.
- Pass two values playing the same role by position: `Order.compare(x, y)`
  or `Task.race(fetch_a, fetch_b)`.
- Name settings, units and distinct jobs: `List.take(numbers, ~count = 3)`,
  `Task.sleep(~milliseconds = 500)` and `Task.ensure(job, ~cleanup = close)`.
- When building something from distinct parts with no main input, name
  them all: `List.range(~from = 1, ~through = 4)`. This call can start a
  pipeline, but you can't pipe a value into `~from`.

## Expressions

An `if` has a `Bool` condition, a `then` and an `else`. Both branches give
the same type. A `let` introduces one or more local declarations or
[bindings](#patterns-in-a-let); the expression after `in` gives its result.

```midnite
fun sum_of_squares(a, b) =
    let
        fun square(n) =
            n * n

        total = square(a) + square(b)
    in
    total


main = sum_of_squares(3, 4)
```

Unlike top-level declarations, local declarations can use only earlier
bindings in the block. A local `fun` can also call itself. **No shadowing:**
a parameter, local declaration or pattern can't reuse a name already in
scope, including top-level names and unqualified imports.

### Underscore

`_` ignores a parameter or part of a pattern. It binds nothing and can be
repeated: `fun first(x, _, _) = x`. You can't use `_` as an expression,
argument placeholder or standalone binding. `_rest` is an ordinary name.

### Evaluation order

- A call evaluates the function first, then its arguments from left to
  right, even arguments for `_`, then runs the body. A [pipe](#the-pipe-operator)
  follows the same order as the corresponding call.
- Constructor arguments, list elements and binary operands run left to right
  even when they group to the right. An update evaluates the original record
  before the new fields. `and` skips its right side after `False`; `or`
  skips it after `True`.
- `if` and `match` evaluate the condition or subject once and run only the
  chosen branch. A `let` evaluates bindings in order unless a [failed
  step](#fallible-bindings) ends the block. Defining a function doesn't run it.

So `Pair(read(), read())` calls `read` twice; `let n = read() in Pair(n, n)`
calls it once. Waiting for an operation doesn't change this order.

## Functions as values

```midnite
fun adder(amount) =
    fn (n) -> n + amount


fun twice(f, x) =
    f(f(x))


add_three = adder(3)


main = [add_three(7), twice(fn (n) -> n * 2, 5)]
```

A name like `adder` is the function itself. `adder(3)` returns a function
that remembers `amount`; `adder(3)(7)` calls it and gives `10`.

### Function types

`(Int, Int) -> Int` takes two arguments at once. There is no currying.
`(Int) -> (Int) -> Int` takes one and returns a function: arrows group to
the right. `((Int) -> Int, Int) -> Int` takes a function and a number.
A function with no parameters has a type like `() -> Int` and is called
with `()`. Parentheses in a type list parameters; `(Int, Int)` alone isn't
a type. An arrow can also say [what the call needs](#invocation-requirements).

### Anonymous functions

Write `fn (x, y) -> x + y` or `fn () -> 42`. Parameters can have annotations
but not `~`; the result and requirements are inferred. A function can use
values in scope where it's made. To call it immediately, put parentheses
around it: `(fn (x) -> x + 1)(5)`. A value can hold a function as `add_three`
does above, but its entire definition can't be an `fn`. Use `fun` instead.

## Types and literals

| Type | Examples |
|---|---|
| `Int` | `42`, `-7`, `1_000_000`, `0b101`, `0o17`, `0x1F` |
| `Decimal.Decimal` | `3.14`, `-1.5`, `1_000.5`, `1.0e-3` |
| `Float64.Float64` | `3.14f64`, `-1.5f64`, `1_000.5f64`, `1.0e-3f64` |
| `Bool` | `True`, `False` |
| `String` | `"hello"`, `""`, `"a\nb"` |
| `Char` | `'a'`, `'\n'`, `'\u{1F600}'` |
| `Bytes` | `Bytes.empty()`, `Bytes.from_string("hello")` |
| `List<a>` | `[1, 2, 3]`, `[]` |

### Numbers

An `Int` is a signed 64-bit integer from `-9223372036854775808` to
`9223372036854775807`. **The result of each operator must fit.**
`9223372036854775807 + 1 - 1` [stops](#failures-at-run-time) at the addition.
Integers never wrap or silently lose precision: `2 ^ 53 + 1 == 2 ^ 53` is
`False`.

- The prefixes `0b`, `0o` and `0x` are lowercase. Hexadecimal digits can
  use either case. `010` is ten. `_` can separate digits in any base.
  Bases affect spelling only: `0xFF` and `255` match the same value.
- The minimum works in every base, including `-0x8000_0000_0000_0000`.
  Its positive magnitude is valid only as the entire operand of prefix `-`
  or after `-` in a pattern. `- 9_223_372_036_854_775_808` works;
  `0 - 9223372036854775808` and `-(9223372036854775808)` don't.
  Write `(-9223372036854775808) ^ 0` for `1`: without the parentheses the
  positive base would have to fit first.

### Qualified arithmetic

Ordinary arithmetic gives a number: `x + y` adds `Int`s and `x +. y`
adds [`Float64`](#approximate-numbers) values. Neither needs an import.

For arithmetic that can return an error, put `Int`, `Decimal`, `Rational`
or `Int.Wide` before a formula. The **whole formula** gives one `Result`:
the answer or the first error. The module selects the operations, not the
operand types. No numbers are converted for you. Like `x + y`,
[`Int.(x + y)`](#recoverable-integer-arithmetic) needs no import.

```midnite
import Decimal as D
import Int.Wide as W
import Rational as Q


fun total(price, quantity, ~tax) =
    D.(price * D.from_int(quantity) * (1.0 + tax))


fun weighted_mean(a, b, ~first, ~second) =
    Q.((a * first + b * second) / (first + second))


fun border(outer, inner) =
    W.(outer ^ 2 - inner ^ 2)


main = total(1.025, 3, ~tax = 0.0825)
```

This gives `Ok(3.3286875)`. Even `D.(x)` and `D.(-x)` give a
`Result<D.Decimal, D.Error>`. Each operation must fit. Operands run left
to right, stopping at the first error. `D.(a * b + c * d)` does the same
work as `sum_products` here:

```midnite
import Decimal as D


fun sum_products(a, b, c, d) =
    let
        Ok(left) <- D.multiply(a, b)
        Ok(right) <- D.multiply(c, d)
    in
    D.add(left, right)
```

An error stops the formula, not the surrounding function. To pass it
on, use a [fallible binding](#fallible-bindings) like
`Ok(amount) <- D.(price * count)`. A formula can also be the result of a
callback: `List.try_fold(xs, fn (sum, x) -> D.(sum + x * x), ~initial = 0.0)`
stops at the first square or sum that doesn't fit.

- All four modules support `+`, `-`, `*`, `^` and prefix `-`. Only
  `Rational` has `/`. For decimal or wide division, call `divide` and
  choose how to round. `div` and `mod` are for `Int`.
- Parentheses group operations in the same formula. `Int.(x ^ (a * b))`
  checks both the product and the power. In the other three modules the
  exponent is an **ordinary `Int` expression**. In `Q.(x ^ (a * b))`, an
  overflow in `a * b` stops the computation before the power runs. If the
  count might not fit, handle `Int.(a * b)` separately. Likewise, `-months`
  in `Q.((one + rate) ^ -months)` can stop if `months` is `Int.min_value`.
- A qualifier doesn't bring names into scope or extend into calls. For
  decimal arithmetic, **convert first, then calculate**:
  `D.(price * (D.from_int(quantity) + 1.0))`. Even `Int.max_value` can
  grow by one this way. `D.from_int(quantity + 1)` adds `Int`s first and
  can stop before the conversion.

If a call gives a `Result`, handle it before using the value in a formula.
Conversely, when a function argument needs its own formula, bind the answer
where that argument runs. The `-` in `D.(price + D.abs(x - y))` is ordinary
integer subtraction. For decimal values, write:

```midnite
import Decimal as D


fun adjusted(price, x, y) =
    let
        Ok(gap) <- D.(x - y)
    in
    D.(price + D.abs(gap))
```

If the price comes from a call, bind it before `gap` to keep the same
left-to-right order.

See the [runnable formulas](../test/values.t/arithmetic.nite).

### Recoverable integer arithmetic

`Int.(n * price + fee)` checks the product and then the sum. Its type is
`Result<Int, Int.Error>`. Each step must fit: `Int.(Int.max_value + 1 - 1)`
gives `Err(Int.Overflow)` at `+`. Division or remainder by zero gives
`Err(Int.DivisionByZero)` and a negative exponent gives `Err(Int.NegativeExponent)`.

**Every integer arithmetic operator written inside `Int.(…)` must belong to
a checked formula.** Grouping with parentheses is fine. A call, branch or
callback breaks the chain. In `Int.(read_header() + cap(width * height))`,
the `*` is inside an argument to `cap`. Rather than let that multiplication
stop the computation, Midnite points to it as an error. Check the product
separately, keeping the header read first:

```midnite
fun size(read_header, cap, width, height) =
    let
        header = read_header()
        Ok(area) <- Int.(width * height)
    in
    Int.(header + cap(area))
```

This rule applies even to harmless calculations like `n mod 4` in
`Int.(cost(n mod 4) + fee)`. If you want ordinary arithmetic, name the
value outside the formula: `let slot = n mod 4 in Int.(cost(slot) + fee)`.
Keep work in the branch or callback where it runs. Signed literals like
`-1` are fine as arguments.

A formula doesn't catch failures inside functions it calls. `Int.(-n)`
checks the negation, but `Int.(Int.negate(n))` can still stop. The
[`Int.checked_` functions](library/Int.md) remain useful as callbacks,
for example `List.try_fold(changes, Int.checked_add, ~initial = balance)`.
Their arguments run first: `Int.checked_add(n * price, fee)` won't catch
an overflow in `n * price`.

When only the final answer needs to fit, ask for it directly:

- `Int.checked_sum([Int.max_value, 1, -1])` gives `Ok(Int.max_value)`.
- `Int.mul_div(n, ~times = 3, ~over = 4, ~rounding = Rounding.NearestEven)`
  rounds three quarters of `n` once, even if `n * 3` would overflow. Write
  `import Rounding` to choose a [rule](library/Rounding.md), including
  `Rounding.Exact` to refuse fractions. To keep the remainder instead,
  `Int.product_parts` gives a quotient rounded towards zero, a signed
  remainder and the divisor.

If you need to **keep** a larger integer, use [wide integers](library/Int.Wide.md).
With `import Int.Wide as W`, `W.add(W.from_int(Int.max_value), W.from_int(1))`
gives `Ok(9223372036854775808)`. Widen the inputs before doing the work:
`W.from_int(Int.max_value + 1)` still stops at `+`.

A `W.Wide` can hold up to `W.max_digits` decimal digits (4,096), plus a
sign. Each sum, difference, product or power must fit or it gives
`Err(W.TooManyDigits)`. If you total a list with `W.add`, every running
total must fit, unlike `Int.checked_sum`, which checks only the final sum.
When building a type of your own,
[leave room for intermediate results](library/Int.Wide.md#max_digits).

`W.power(x, ~exponent = n)` takes a nonnegative `Int` exponent, just like
`Int.checked_power`. Both give one for zero to the power zero and
`NegativeExponent` for a negative exponent.

`W.from_string` counts leading zeros towards the input limit too.
`W.divide(x, y, ~rounding = Rounding.Exact)` refuses a fraction; choose
another rule to round to a whole number. `W.to_int` gives `None` if the
result won't fit back into an `Int`.

### Exact decimals

Use [`Decimal`](library/Decimal.md) when a number such as a price per unit
must keep its exact decimal value until you choose to round it. `42` is
an `Int`, `42.0` is a `Decimal` and `42.0f64` is a `Float64`, regardless
of the expected type. A decimal literal needs no import. The compiler
checks the digits directly, including any exponent, and rejects a number
that won't fit. Write `D.(price * 3.0)`, not `D.(price * 3)`. For text
read at run time, use `D.from_string`:

```midnite
import Decimal as D
import Rounding


fun line_total(price, quantity) =
    let
        Ok(each) <- D.from_string(price)
        Ok(total) <- D.(each * D.from_int(quantity))
    in
    D.to_units(total, ~places = 2, ~rounding = Rounding.NearestEven)


main = line_total("1.025", 3)
```

This gives `Ok(308)` cents. Rounding each item first would give 306 cents.
For a posted amount, keep the currency and the integer count of its units.
`D.from_units(308, ~places = 2)` gives the same result as `D.from_string("3.08")`.

- `D.add`, `D.subtract` and `D.multiply` give an exact result or an error.
  Each result must fit: up to 900 digits before the point and 1,100 places
  after it, not counting redundant fractional zeros. `D.from_string` also
  limits the input to 8,192 characters, including any sign and exponent.
- `D.power(x, ~exponent = n)` takes an `Int` exponent and never rounds.
  A negative exponent takes the reciprocal: two to the power `-3` gives
  `Ok(0.125)`. Three to the power `-1` gives `Err(D.Inexact)` because a
  third never terminates. A finite expansion that needs more than 1,100
  places gives `Err(D.TooPrecise)` instead. For example, `D.(1.0001 ^ 276)`
  needs 1,104 places even though the result is less than 1.03. In either
  case, [`Rational.power`](library/Rational.md#power) can keep the exact
  result if its reduced numerator and denominator fit.
- `D.divide(x, y, ~places = 2, ~rounding = Rounding.Exact)` refuses even
  one eighth: `0.125` needs three places. Choose another
  [rule](library/Rounding.md) to round once to the final places. `D.round`
  does the same for a number you already have.
- Equality and order are numerical. `1.0` and `1.00` give the same map key,
  and there is one zero. `D.to_string` writes the number without an exponent
  or trailing fractional zeros. To pad to two places or refuse extra digits,
  use `D.to_fixed(x, ~places = 2, ~rounding = Rounding.Exact)`.

### Exact fractions

Use [`Rational`](library/Rational.md) when you need to keep calculating
with the result of a division. No number of decimal places can hold a third
exactly. `Q.fraction(1, ~over = 3)` keeps the third, so multiplying it by
three gives exactly one.

For example, at 30,000/1,001 frames per second and 48,000 audio samples
per second, where does frame five start, counting from zero?

```midnite
import Rational as Q
import Rounding


fun sample_at(frame) =
    let
        Ok(rate) <- Q.fraction(30_000, ~over = 1_001)
        Ok(seconds) <- Q.divide(Q.from_int(frame), rate)
        Ok(position) <- Q.multiply(seconds, Q.from_int(48_000))
    in
    Q.to_int(position, ~rounding = Rounding.NearestEven)


main = sample_at(5)
```

This gives `Ok(8008)`. Rounding each frame to 1,602 samples first would
put the cut two samples late.

- `Q.add`, `Q.subtract`, `Q.multiply` and `Q.divide` never round. A zero
  divisor gives `Err(Q.DivisionByZero)`. Each result in lowest terms can
  have up to 2,047 digits in each part, or you get `Err(Q.TooManyDigits)`.
  Even a small value can outgrow this limit as denominators accumulate.
- `Q.power(x, ~exponent = n)` keeps an exact fraction for either sign of
  the `Int` exponent. For example, with a monthly growth factor `x`, use
  `360` to compound for 30 years or `-360` to discount a future amount.
  Round once at the end if that's when the contract says to post. Both
  `D.power` and `Q.power` give one for any base to the power zero and
  `DivisionByZero` for zero to a negative power.
- `Q.from_decimal` converts **every** `Decimal` exactly. In the other
  direction, choose places and a rule, just as for decimal division.
  `Q.to_decimal(x, ~places = D.max_places, ~rounding = Rounding.Exact)`
  refuses a third. To post cents directly, use
  `Q.to_units(x, ~places = 2, ~rounding = Rounding.NearestEven)`.
- `Q.from_string` accepts a whole number or a fraction like `"2/-6"`.
  `Q.to_string` writes `"-1/3"` for that value. Equality and order are
  numerical, so both spellings give the same map key.

Suppose a meter must round its running total to two places after **each**
reading. Save the decimal from
`Q.to_decimal(total, ~places = 2, ~rounding = Rounding.NearestEven)` and
start the next step with `Q.from_decimal(saved)`. Its denominator is at
most 100, but [adding a third three times](library/Rational.md#to_decimal)
now gives 0.99, not 1. If only the final total may be rounded, handle
`Q.TooManyDigits` rather than changing the calculation.

### Approximate numbers

Use [`Float64`](library/Float64.md) for measurements and numerical work
where a rounded answer is appropriate. The suffix `f64` and the dotted
[operators](#operators) choose IEEE 754 binary64. Neither needs an import:

```midnite
fun interpolate(a, b, t) =
    a +. t *. (b -. a)


main = interpolate(10.0f64, 14.0f64, 0.25f64)
```

The operators `+.`, `-.`, `*.`, `/.`, `^.` and prefix `-.` do the same
work as `add`, `subtract`, `multiply`, `divide`, `power` and `negate`.
To name the type or use one of these functions, import the module as usual:

```midnite
import Float64 as F exposing (Float64)


fun total(readings : List<Float64>) : Float64 =
    List.fold(readings, F.add, ~initial = 0.0f64)


main = total([0.1f64, 0.2f64])
```

This prints `0.30000000000000004`. Neither input is exact in binary.
With just `import Float64`, the type is `Float64.Float64` and the function
is `Float64.add`. With `import Float64 as F`, they're `F.Float64` and `F.add`.

- Write digits on both sides of the point, then an optional exponent,
  then `f64`. Use lowercase `e`, an optional `-` and decimal digits without
  underscores: `1.0e3f64`, not `1e3f64` or `1.0e+3f64`. Without the suffix,
  `1.0e3` is an exact decimal.
  `0x1f64` is still the hexadecimal **integer** 8036.
- Literals, arithmetic operators and `F.sqrt` each round separately to the
  nearest binary64 value, breaking ties towards an even last bit. Grouping
  matters. A literal can't overflow to infinity or round a nonzero value
  to zero. A calculation can do both. Gradual underflow keeps tiny values
  down to `5.0e-324f64` in magnitude.
- `1.0f64 /. -0.0f64` gives negative infinity and `0.0f64 /. 0.0f64` gives
  `NaN` (not a number). Neither stops the program. Use `F.finite?` or
  `F.nan?` to check the result and choose how to [compare](#comparing) it.
- `Int` and `Float64` never mix implicitly. `F.from_int` can lose precision:
  `F.from_int(Int.max_value)` rounds up to 2^63. `F.truncate(x)` drops the
  fraction. For another rule, `import Rounding` and use, for example,
  `F.to_int(x, ~rounding = Rounding.NearestEven)`. Both give `None` for
  non-finite inputs or results outside `Int`. `Rounding.Exact` also refuses
  a fraction. It checks the value you have, not the digits you started with.

Use `x ^. y` or [`F.power(x, ~exponent = y)`](library/Float64.md#power)
for two `Float64` values. A power rounds **once**. For `x = 1.01f64`,
`x ^. 3.0f64` gives `1.0303010000000001`, but `x *. x *. x` gives
`1.030301` because the square has already rounded. A zero exponent gives
one, even for a base of zero or NaN. A finite base below zero with a
finite fractional exponent gives NaN: raising it to `1.0f64 /. 3.0f64`
isn't a cube root.

On the JavaScript backend, a fractional power can be much slower than
multiplication. For a square root, use `F.sqrt(x)`. Unlike `x ^. 0.5f64`,
it preserves negative zero and gives NaN for negative infinity.

For a distance, `F.hypot(x, y)` avoids overflow and underflow from
squaring the components. `F.sin` and `F.cos` take radians. `F.ln` and
`F.log10` take logarithms to base e and base ten respectively. The last
bits of these five functions can differ between platforms.

For an `Int` exponent, use `F.power_int(x, ~exponent = n)`. It accepts
negative counts and keeps every bit. For `n = 9_007_199_254_740_993`,
`F.power_int(-1.0f64, ~exponent = n)` gives `-1.0`. Converting `n` with
`F.from_int` first would make it even and give `1.0` instead.

To cross between `Float64` and the other exact types, write
`import Float64.Convert as C`. [`C.to_decimal` and `C.to_rational`](library/Float64.Convert.md)
give the **exact value stored** or `None` for infinities and NaN. Both
signs of zero become zero. `C.to_wide` takes a rounding rule like
`F.to_int`. In the other direction, `C.from_decimal`, `C.from_rational`
and `C.from_wide` round once to nearest, ties to even. Overflow gives
`None`, and a tiny negative number can round to `-0.0f64`.

For example, `2.675f64` is slightly **below** 2.675. Its exact decimal
rounds to 2.67 at two places with `NearestEven`. `F.to_string` writes
`"2.675"` because those digits read back as the same `Float64`. If the
digits were the price you wanted, read them directly as a `Decimal`:
the exact tie rounds to 2.68.

### Reading a number

[`String.to_int`](library/String.md) reads a decimal integer.
[`Float64.from_string`](library/Float64.md) reads a finite number. Both
read the whole text and return an `Option`. Neither skips whitespace or
accepts `_` or `f64`. Unlike a source literal, a number in text can be
`"1"`, `"1e3"` or `"1E+3"` and can round to signed zero. Overflow,
`"Infinity"` and `"NaN"` give `None`. `Float64.from_string` rounds like a
literal, to nearest with ties to even. [`Float64.to_string`](library/Float64.md#to_string)
uses the fewest significant digits that preserve the value on reading it
back, including the sign of zero. Among equally short decimals it chooses
the nearest, breaking ties towards an even last digit.

[`Decimal.from_string`](#exact-decimals) accepts the same form of digits,
point and exponent, but gives a `Result` and never rounds. For example,
`"1e400"` fits in a `Decimal` but not in a `Float64`.

### Strings

A `String` is a sequence of Unicode scalar values. Join strings with `<>`;
convert other types explicitly, as in `"n = " <> Int.to_string(n)`. There is
no interpolation: `${` and `#{` are errors inside a string. To write a
literal `${`, use `"\u{24}{"`.

[`String.to_upper` and `String.to_lower`](library/String.md) use the full
[default case conversions of Unicode 18.0.0](https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G33992),
regardless of the machine's language. They can change the length:
`String.to_upper("Straße")` gives `"STRASSE"`. They work on the whole
string: `String.to_lower("ΟΣ")` gives `"ος"`, but `String.to_lower("ΟΣΑ")`
gives `"οσα"`.

An ordinary string starts and ends on the same line. For a **multiline
string**, put `"""` at the end of one line and at the start of another:

```midnite
help =
    """
    Usage: greet

    Options:
      --name    Your name
    """


main = help == "Usage: greet\n\nOptions:\n  --name    Your name"
```

Only spaces or tabs can follow the opening quotes or precede the closing
quotes on their lines. Code can follow the closing quotes. They set the
left edge of the text: each nonblank line must be indented at least that
far. That much indentation is removed; extra spaces stay. A space or tab
counts as one column. Blank lines can have any indentation and contribute
no spaces.

The lines **between** the delimiters are joined with `\n`, whether the
file uses LF or CRLF. To include a leading or trailing newline, leave an
empty line at that end.

The usual escapes work. One or two double quotes need no escape; write
`\"""` for three. Use `\t` for a tab in the text. A `#` doesn't start a
comment, and a backslash can't join two lines.

### Characters

A `Char` is one Unicode scalar value, not a one-character `String` or an
`Int`. `'é'` is one character; an `e` followed by a combining accent is two.
There is no normalisation. Positions and lengths count characters, not
bytes, display columns or UTF-16 units. `String.length("😀")` is `1`.

Strings and characters accept `\n`, `\t`, `\r`, `\\` and `\u{…}` with one to
six hexadecimal digits. Escape a quote as `\"` in an ordinary string or
`\'` in a character, not the other way round. Escape control characters too.
Scalar values range from `0` to `0x10FFFF` excluding `0xD800` through
`0xDFFF`. [`Int.to_char`](library/Int.md) gives `None` outside that set.
See [`Char`](library/Char.md) for conversions
and character tests. The [definition of `whitespace?`](../stdlib/Char.nite)
lists the exact characters that `String.trim` removes at either end.

### Bytes

[`Bytes`](library/Bytes.md) is an immutable sequence of bytes, distinct from
`String` and `List<Int>`. `Bytes.from_list` gives `Some(bytes)` if every `Int`
is between `0` and `255` inclusive, and `None` otherwise. `Bytes.to_list`
gives the integers back in order. Two sequences are equal if they have the
same length and the same byte at every position. `Bytes` supports
[`Eq`](#constraints), not `Comparable`.

`Bytes.from_string` encodes UTF-8. `Bytes.to_string` returns `Some(text)`
only for valid UTF-8. Neither conversion normalises text, adds or removes a
byte order mark, or treats a NUL as the end of the text.

`Bytes.length` counts bytes. `Bytes.at(bytes, ~index)` counts from zero
and gives `None` outside the sequence. `Bytes.take` and `Bytes.drop` clamp
the count between zero and the length. They can split one character:
`Bytes.from_string("é")` has two bytes, `0xC3` and `0xA9`.
Decoding either half gives `None`, not a replacement character. Join the
parts with `Bytes.concat([first, second])` before decoding.

### Lists

List elements have one type. Write `[1, 2]` without a trailing comma, or
`1 :: 2 :: []`. Prepending with `::` shares the tail; `left ++ right`
copies the left list, so repeatedly appending to a growing list is costly.
Use [`List.at`](library/List.md) for a zero-based position and `List.range`
for a range including both ends. There is no indexing syntax.

`List.filter_map(["2", "?", "1"], String.to_int)` gives `[2, 1]`, skipping
`None`s. To stop at the first error instead, use
[`List.try_map`](library/List.md#try_map). With `import Decimal`,
`List.try_map(["2", "?", "1"], Decimal.from_string)` gives
`Err(Decimal.InvalidFormat)` without parsing `"1"`. Use `List.map` with
the same function to keep a `Result` for every element.

[`List.try_fold`](library/List.md#try_fold) passes each successful value to
the next step and returns the first `Err` unchanged. For example,
`List.try_fold(changes, Int.checked_add, ~initial = balance)` stops as
soon as the balance would overflow.

`List.sort` puts elements in ascending order and `List.sort_by` sorts by a
key computed once per element, from first to last. Both keep input order on
ties. For distinct elements, use a [set](#sets-and-maps).

## Operators

Loosest binding first. Operators on a row bind equally and group from the
left unless noted. Dotted arithmetic operators work on
[Float64](#approximate-numbers). The others work on `Int` unless
[qualified](#qualified-arithmetic). Only a `Rational` formula allows `/`.

| Operators | Meaning |
|---|---|
| `or` | At least one operand is `True` |
| `and` | Both operands are `True` |
| `not` | Prefix; `not a == b` means `not (a == b)` |
| `==` `/=` `<` `<=` `>` `>=` | Comparisons; can't be chained |
| `\|>` | Pipe a value into a call |
| `::` `++` | Prepend, append lists; group right together |
| `<>` | Join strings; groups right |
| `+` `-` `+.` `-.` | Add, subtract |
| `*` `/` `div` `mod` `*.` `/.` | Multiply, divide; `mod` takes an integer remainder |
| `-` `-.` | Prefix negation |
| `^` `^.` | Power; groups right |
| `f(…)` `value.field` | Call, read a field |

`if`, `let` and `fn` extend as far right as possible. `if c then x else y + 1`
adds only in the `else` branch. `match` and `handle` stop at `end`.

- `div` rounds down. A nonzero `mod` has the divisor's sign: `-7 div 2`
  is `-4` and `-7 mod 2` is `1`. For the smallest `Int`, `div -1`
  overflows but `mod -1` gives `0`.
- Write `-x` to negate an `Int`, `-.x` or `-.(x +. y)` to negate a
  `Float64`. Signed literals like `-1.5` and `-1.5f64` need no qualifier.
  Each number module provides `negate` to pass as a function, as in
  `List.map(xs, Int.negate)`. If the list contains `Int.min_value`,
  `List.try_map(xs, Int.checked_negate)` gives `Err(Int.Overflow)` instead
  of stopping the computation.
- Powers bind more tightly than the minus. `-2 ^ 2` is `-4`, `(-2) ^ 2`
  is `4`. `(-2) ^ 63` gives the smallest `Int`; `-2 ^ 63` overflows.
  `0 ^ 0` is `1`. `2 ^ -1` stops the calculation; `Int.(2 ^ -1)` gives
  `Err(Int.NegativeExponent)`.
- Likewise `-2.0f64 ^. 2.0f64` gives `-4.0`. Put parentheses around a
  negative base: `(-2.0f64) ^. 2.0f64` gives `4.0`. A negative exponent
  is fine: `2.0f64 ^. -3.0f64` gives `0.125`.

### Bitwise

`and`, `or` and `not` work on `Bool`. For the 64 bits of an `Int` in two's
complement, `import Bitwise`. [Shifts](library/Bitwise.md) discard outgoing
bits; `Bitwise.shift_left(1, ~by = 63)` sets the sign bit without overflow.
`shift_right` fills with the sign bit, `shift_right_logical` with zeros.

`Bitwise.rotate_left` and `Bitwise.rotate_right` wrap outgoing bits around
to the other end. `Bitwise.rotate_right(1, ~by = 1)` sets the sign bit.
Rotating the result left by one gives `1` again. Shifts and rotations
both take `~by` from `0` through `63`. A count outside that range is a
[run-time failure](#failures-at-run-time).

`Bitwise.count_ones(n)` and `Bitwise.count_zeros(n)` count ones and zeros
across all 64 bits, including the sign bit. `Bitwise.leading_zeros(n)`
counts consecutive zeros from the left, `Bitwise.trailing_zeros(n)` from
the right. Both give `64` for `0`. A negative `Int` has no leading zeros.

`Bitwise.hamming_distance(n, m)` counts the positions where the
bits of `n` and `m` differ. For example, `-1` and `0` differ in all 64.

### Comparing

Both operands must fit one common type, just as in a call to
[`same?(x, y)`](#constraints). `==` needs `Eq`; `/=` negates that same
test. Lists compare in element order. A type with public
constructors compares **structurally**: same constructor, then equal fields
in declaration order, stopping at the first difference. Each part uses its
own equality, including [opaque values](#giving-an-opaque-type-equality).

Structural equality requires equality on every possible field, not just
those of the values at hand. Functions don't have it, so you can't compare
two `Option<() -> Int>`s, even two `None`s. A type parameter needs equality
only if comparing the fields needs it. In `type Marked<p, a> = Here(a) |
More(Marked<List<p>, a>)`, `a` needs `Eq` but `p` doesn't: no constructor
stores a value of type `p`.

`<`, `<=`, `>` and `>=` need `Comparable`. `Int`, `Char` and
`String` have built-in orders. Characters compare by scalar value. Strings
compare at the first different character, with a proper prefix first. This
isn't dictionary order: `"Z" < "a"` is `True`. A declared type can have
[an order of its own](#giving-a-type-an-order).

For the order used by sorting, maps and sets, `import Order` and write
[`Order.compare(x, y)`](library/Order.md). The result is `Order.Less`,
`Order.Equal` or `Order.Greater`.

`Float64` has neither `Eq` nor `Comparable`. Adding a `Float64` field can
therefore remove a type's structural equality. With `import Float64 as F`,
choose the comparison you need:

- **As numbers**, `F.equal?(-0.0f64, 0.0f64)` is `True`. `F.equal?`,
  `F.less?` and `F.at_most?` are all `False` if either input is `NaN`.
  `F.compare(x, y)` then gives `None`, otherwise `Some(order)`. To test
  whether the first of two readings is greater, bind the first to `x` and
  the second to `y` before calling `F.less?(y, x)`.
- **As data**, `F.key(x)` has both `Eq` and `Comparable`. Negative zero
  comes immediately before positive zero, since their reciprocals differ.
  All `NaN`s share one key after positive infinity. `List.sort_by(xs, F.key)`
  sorts the original numbers in that order. `F.value(k)` gets the number
  back from a key. If both zeros mean the same [measurement](library/Float64.md),
  give them the same key: `F.key(if F.equal?(x, 0.0f64) then 0.0f64 else x)`.

### The pipe operator

`value |> f(a, b)` means `f(value, a, b)`. The right side must be a call,
including its parentheses. The value always supplies the first positional
argument. This works with constructors such as `Some()` on the right, but
not with named fields or a first parameter marked `~`. The remaining
arguments obey the usual rules.

| Written | Meaning |
|---|---|
| `x \|> f() \|> g()` | `g(f(x))` |
| `xs ++ ys \|> List.length() == 3` | `List.length(xs ++ ys) == 3` |
| `xs \|> List.take(~count = 2)` | `List.take(xs, ~count = 2)` |
| `10 \|> adder(3)()` | `adder(3)(10)`, not `adder(10, 3)` |
| `read() \|> choose()(extra())` | `choose()(read(), extra())`: `choose()` runs first |

Write `(x |> f()) + 1` with parentheses. Without them the right side would
be `f() + 1`, not a call. Similarly, `(if c then x else y) |> f()` pipes
the whole conditional rather than just `y`.

## Type declarations

A top-level `type` introduces a distinct type and lists its constructors.
Types can refer to themselves and each other.

```midnite
type Tree<a> =
    | Leaf
    | Node(Tree<a>, a, Tree<a>)


fun size(tree) =
    match tree with
    | Leaf -> 0
    | Node(left, _, right) -> size(left) + 1 + size(right)
    end


main = size(Node(Leaf, "root", Leaf))
```

### Constructors

- Separate alternatives with `|`. The first `|` is optional with several
  constructors and forbidden with just one: `type Meters = Meters(Int)`.
- Angle brackets hold type arguments, parentheses hold constructor data.
  `Tree<Int>` takes all its arguments. Every type variable used in a
  constructor must be a parameter of the type, and every parameter must be
  used. `numbers : List<Int>= []` is valid even without a space before `=`.
- A constructor without data is a value (`Leaf`, not `Leaf()`). A constructor
  with data is a function. Both are generic in the type parameters.
- Each constructor belongs to one type in scope. It can share its own type's
  name. It can't mimic another type with the same number of arguments:
  `type Names = List(String)` is an error. There are no aliases. Write
  `type Names = Names(List<String>)` to wrap a list in a new type.

### Named data

A constructor names all its fields or none. A type with one constructor
and named fields is a record.

```midnite
type User = User(name : String, active : Bool)


type Company = Company(name : String)


fun label(user : User) =
    user.name


fun rename(user, ~name) =
    User(..user, name)


main =
    User(name = "Ada", active = True)
    |> rename(~name = "Grace")
    |> label()
```

Build and match by name, giving every field in order without `~`.
`User(name, active)` is shorthand for `User(name = name, active = active)`.
In a pattern this introduces new names. Use `User(name = other, active = _)`
to rename one and ignore the other. Passed as a function, the constructor
takes positional arguments.

### Fields

Read fields with `user.name` and call a function in a field with
`button.on_click(1)`. No spaces surround the dot. Only records support
field access and updates. Use `match` for types with several constructors.
An [opaque type](#what-a-module-exposes) hides its fields too.

`User(..user, name = "Grace")` makes a new value of the same type, including
its type arguments. List at least one but not all fields, in declaration
order. To replace everything or change a type argument, construct a fresh
value instead.

When a field name is shared, as `name` is above, the type of the value
decides. An annotation, pattern, update or other use anywhere in the same
declaration can settle it. A known type needs no separate import to read
its public fields. Otherwise a field can identify a record only if just
one record in scope has it (declared here or imported with `(..)`). Each
field is considered separately. If that still leaves a choice, annotate the
value as in `label`. Calls to `label` won't decide its parameter type.

## Pattern matching

```midnite
fun first_flag(arguments) =
    match arguments with
    | "--" <> flag :: _ -> Some(flag)
    | _ -> None
    end


main = first_flag(["--help", "topic"])
```

### Patterns

`match` takes one subject. Each branch starts with `|` and gives a pattern,
`->` and an expression. Names bind new values in that branch only, never
compare with an existing name. Use `_` to ignore a part. Patterns nest and
parentheses group them.

| Pattern | Matches |
|---|---|
| `-1`, `True`, `'a'`, `"yes"` | That exact value. No `Decimal` or `Float64` patterns or ranges. |
| `Some(Pair(x, _))` | A `Some` holding a pair; binds the first part |
| `[]`, `[x, y]` | Exactly zero or two elements |
| `x :: y :: rest` | At least two elements; `rest` is the remaining list |
| `"id:" <> id` | A string starting with `id:`; `id` is the remaining string, possibly empty |

For a prefix pattern use a nonempty string literal on the left and a name
or `_` on the right. `<>` binds more tightly than `::` as in the example.
There is no suffix pattern. To match several values together, match a `Pair`.

### Every case is covered

The first matching branch wins. All branches must give one type, cover
every possible value and be reachable. Put `"https:" <> rest` before
`"http" <> rest`, not after it. A list of nonempty prefixes still needs a
catch-all. There are no guards; use `if` in the branch to test a bound value.

### Patterns in a `let`

`let Pair(low, high) = bounds in high - low` takes a value apart without
branching. The pattern must start with a constructor and match **every**
value of the type, including nested parts. `Some(n) = option` could miss
`None`. Use `match` or `<-` instead.

There is no annotation on a pattern binding and no such binding at the top
level. Name at least one part. The exception is `Unit = step()`, which
checks that the whole answer is `Unit` and can be repeated. `_ = step()`
and `Pair(_, _) = pair` are errors.

### Fallible bindings

**`=` binds a value. `<-` binds a success. A failure answers that `let`,
not the whole function.**

```midnite
fun dimensions(width, height) =
    let
        Some(w) <- String.to_int(width)
        Some(h) <- String.to_int(height)
    in
    Some(Pair(w, h))


main = [dimensions("3", "4"), dimensions("?", "4")]
```

This prints `[Some(Pair(3, 4)), None]`. The first `None` skips the remaining
bindings and the expression after `in`. Similarly `Ok(x) <- read()` passes
on `Err(problem)` unchanged. To skip a second call after a failure, put the
calls in separate bindings, not in the arguments of one call.

- Give the successful answer explicitly. All fallible steps and the final
  expression must allow the same failure: all `Option`s, or all `Result`s
  with the same error type. Success types can differ. Use `match` or
  [`Result.map_error`](library/Result.md) to translate failures.
- Start with the standard `Some` or `Ok`, optionally qualified. The pattern
  must match every success. `Ok(Pair(x, Unit))` can do that; `Ok(Some(x))`
  misses `Ok(None)`. `Ok(_)` ignores any success; `Ok(Unit)` checks its type.
- `<-` belongs only in a `let` binding. In an expression `n<-1` means `n < -1`.

## Type inference

A declaration gets its type from its own definition, not from its callers.
`midnite check` prints the signatures of the entry file, private declarations
included. Use those signatures to see what an annotation would say.

### Generic functions

```midnite
fun identity(x) =
    x


fun apply(f, x) =
    f(x)


main = Pair(identity(1), apply(identity, True))
```

A `fun` is generic in what its definition leaves open. Each use can choose
different types. A local `fun` is generic only in its own variables, not in
those of the enclosing function. Parameters and ordinary values each have
one type. A local value can get it from the rest of its declaration, as in
`let id = identity in id(1)`. A top-level value must settle it immediately:
write `keep : (Int) -> Int = identity` or `empty : List<Int> = []`.

Mutually recursive functions are inferred together. Recursive calls use one
type until the group is complete, unless a function declares all parameter
and result types. Its full signature is then available even to itself.
For this purpose a predicate's `?` states the ordinary result type, but not
its [invocation requirements](#invocation-requirements).

### Type variables

`fun apply(f : (a) -> b, x : a) : b = f(x)` promises to work for **any**
`a` and `b`. Repeated names mean the same type; different names needn't.
`fun inc(x : a) : a = x + 1` breaks the promise because `+` needs an `Int`.

A `fun` signature introduces variables in scope throughout its body, including
local annotations. A local `fun` may introduce more. An annotation on a value
or an `fn` parameter can't introduce one. Type parameters of a `type` are
local to that declaration. Don't use `_` prefixes or lowercase spellings of
types like `int` for variables.

### Constraints

```midnite
fun larger(x : a, y : a) : a where a : Comparable =
    if x > y then
        x
    else
        y


fun same?(x : b, y : b) : Bool where b : Eq =
    x == y


main = Pair(larger(1, 2), same?("a", "b"))
```

`Eq` allows equality; `Comparable` allows order and includes `Eq`. See
[comparing](#comparing). Omit the annotations and both constraints are
inferred. If you write the type variable, state its constraint too. A
constraint can be stronger than the body needs; callers must still meet it.

`where` goes at the end of a signature, before any `=`. Separate constraints
with commas. Each names one variable introduced by that signature. A
variable can have several constraints, but don't repeat one or state both
`Eq` and `Comparable`.
[Effect bounds](#bounds-on-effect-variables) can share the clause.

#### Giving an opaque type equality

A module exposing `T` without `(..)` decides what counts as the same `T`.
There is **no automatic equality**, even inside that module.

When every field counts, ask Midnite to compare them with `implement Eq for T`.
For example, [Date](../stdlib/Date.nite) compares its day number. For a generic
type, state the requirements too: `implement Eq for Box<a> where a : Eq`.
Midnite checks that the fields can be compared with just those promises. If
changing a private field would require more, the declaration fails instead of
changing what callers have to provide.

When the fields don't say what equality means, name a pure function taking
two values and returning a `Bool`. For example, two reversed intervals are
both empty, whatever the endpoints:

```midnite
module Interval exposing
    ( Interval
    , between
    , contains?
    )

import Order


type Interval<a> = Interval(low : a, high : a)


fun between(low, high) =
    Interval(low, high)


fun contains?(range, x) =
    Order.compare(range.low, x) /= Order.Greater
        and Order.compare(x, range.high) /= Order.Greater


fun empty?(range) =
    Order.compare(range.low, range.high) == Order.Greater


implement Eq for Interval<a> where a : Comparable = equal?


fun equal?(left, right) =
    if empty?(left) then
        empty?(right)
    else
        left.low == right.low and left.high == right.high
```

Comparing `Interval<a>` needs `a : Comparable`, not just `a : Eq`.
So does comparing `List<Interval<a>>`. Conversely a [projection](../test/equality.t/Projection.nite)
can compare its path without comparing either the rows or the values it
reads. `implement Eq for Projection<row, value> = equal?` needs no `where`
clause. Write the prerequisites you promise callers; the compiler checks
that they're enough for the function, even if the function's own signature
is inferred.

Use the same equality everywhere. `left == right` on the two intervals
inside `equal?` would call `equal?` again. `midnite lint` warns about this
direct comparison of the inputs, not about comparing smaller parts such as
children in a tree. A type exposed with `(..)` can't replace structural
equality. A private type or a type in a script gets structural equality
when possible unless you supply its own.

`midnite check`, the module reference and editor hovers show automatic
equality as a comment below the type, for example `# derives Eq where a : Eq`.
That's a description, not another declaration to write.

Choose equality for the **value** your type represents. Different internal
caches shouldn't make two equal values different, and public functions
shouldn't tell equal values apart. Aim for a terminating, reflexive,
symmetric and transitive comparison. The compiler checks the types and
purity, not these laws. Use a separate predicate for questions like
“close enough?”.

#### Giving a type an order

```midnite
import Order


type Ticket = Ticket(number : Int)


implement Comparable for Ticket = compare


fun compare(left, right) =
    Order.compare(left.number, right.number)


main = List.sort([Ticket(number = 2), Ticket(number = 1)])
```

The implementing function takes two values of the type and returns
`Order.Less`, `Order.Equal` or `Order.Greater`. For a declared type, `x < y`
tests for `Less`, `x <= y` for `Less` or `Equal`, and similarly for `>` and
`>=`. The operands still run once, left to right. An order must make the
same `Eq` available wherever the order is available. For example, an order
on `Interval<a>` above must also require `a : Comparable`. The order doesn't
supply or replace the equality test.

Choose one consistent order for the **whole value**. Comparing a value
with itself must give `Equal`. Reversing the arguments swaps `Less` and
`Greater`. If `x` comes before `y` and `y` before `z`, `x` must come before
`z`. Values that tie must compare alike against every other value. A tie
counts as one key in a map or one element in a set. Equal values should
tie, and ties should be equal. Distinguish different values even if a report
would sort them together. Use `List.sort_by` for that report instead. The
compiler checks the types, not these laws.

For a value with several parts, compare the next part only if the previous
one gave `Order.Equal`. For a `Float64` part, compare its [key](#comparing)
in both the equality and the order.

#### Declaring a constraint

```midnite
type Value =
    | Number(Int)
    | Array(List<Value>)


constraint Encodable<a> =
    fun encode(value : a) : Value
end


implement Encodable for Int = number


implement Encodable for List<a> where a : Encodable = array


fun number(n) =
    Number(n)


fun array(items) =
    Array(List.map(items, encode))


fun sorted(items) =
    items
    |> List.sort()
    |> encode()


main = Pair(sorted([3, 1]), encode([[2]]))
```

This gives `Pair(Array([Number(1), Number(3)]), Array([Array([Number(2)])]))`.
The compiler infers `fun sorted(items : List<a>) : Value where a : Comparable,
a : Encodable`. Like any other function, `encode` can be called, piped into
or passed as a value. Its type is `(a) -> Value` with `a : Encodable`.

A `constraint` declares one pure function. Write all parameter and result
types. The constraint's one variable must occur in the signature, possibly
only in the result, as in `fun decode(value : Value) : Result<a, String>`.
The signature can't introduce other type variables or effect variables.

#### Choosing an implementation

- Except for `Eq` by fields, an `implement` declaration names a `fun` in the
  same file. It must fit the signature at the chosen type without effects.
  Its own argument labels don't change how callers use the constraint function.
- Only the module declaring the type or the constraint can implement it.
  For `Eq` and `Comparable`, that's the type's module. A script can do the
  same for its own declarations. There's at most one implementation per pair.
- Implement a whole named type. Use a different variable for each parameter,
  as in `Pair<a, b>`, not `Pair<a, a>` or `Pair<Int, b>`. A `where` clause
  can require constraints on those variables. In the example, encoding
  `List<List<Int>>` uses the list implementation twice, then the one for `Int`.
- The type at each use selects the implementation, never the contents of a
  value or the order of imports. A constraint must be settled there or passed
  on through the signature of a `fun`. Neither `encode([])` in this example
  nor `None == None` says what the element type is. Give it a type, as in
  `let empty : List<Int> = [] in encode(empty)`. The compiler won't guess
  even if only one implementation would fit.
- An implementation can reach you through another module's signature. You
  don't need to import the module that supplies it, but you do need an
  import to write a type or constraint from that module in an annotation.

## Modules

### Starting a project

`midnite init` creates `src/Main.nite`, `src/Greeting.nite` and
`test/GreetingTest.nite` in the current directory. It adds `README.md` with
commands and naming conventions unless there's already a `README` or
`README.*` file (ignoring case).

`midnite init DIR` uses `DIR` instead, creating it if its parent exists.
The generated `.nite` files are ordinary modules.
There's no manifest, dependency installation or Git setup. See
[Getting started](getting-started.md) for a walkthrough.

`DIR` is a path, not a module name. Spaces and Unicode are fine. Use a
physical path: `init` doesn't follow symbolic links. It never prompts or
overwrites files.

Start in a new or empty directory. Hidden entries such as `.git` and
ordinary files such as a README can stay. `init` refuses existing `src` or
`test` entries, visible `.nite` files and other visible subdirectories.
Adding `src/` could hide existing modules from [test discovery](#test-imports-and-effects).

### Files and modules

A module is one file with a header. Save this as `Geometry/Shape.nite`:

````midnite
## Areas of plane figures.
module Geometry.Shape exposing
    ( Shape(..)
    , area
    )


type Shape =
    | Square(Int)
    | Rectangle(Int, Int)


## The area of a shape.
##
## ```
## Geometry.Shape.area(Geometry.Shape.Rectangle(2, 3)) == 6
## ```
fun area(shape) =
    match shape with
    | Square(side) -> side * side
    | Rectangle(width, height) -> width * height
    end
````

Beside the `Geometry` directory, put this in `report.nite`:

```midnite
import Geometry.Shape as S exposing (Shape(..))


main = S.area(Rectangle(2, 3))
```

`midnite run report.nite` prints `6`. A script can import modules but
can't be imported. Only files reachable from the entry through imports are
read. Imports can't form cycles.

By convention, use `PascalCase` for modules and module directories and
`snake_case` for scripts without a module header. Module names **must**
match paths exactly, including case. A dot is a directory, not a nested
module.

Application imports are relative to one root: the entry's
directory for a script, or the directory above the path named by the entry
header. For `src/Geometry/Demo.nite` declaring `module Geometry.Demo`, the
root is `src`. Pass the command a path ending in `Geometry/Demo.nite`, even
if the imported file is in the same directory as `Demo.nite`. A [test
client](#tests) can additionally import modules from `test/`.

### Imports

Imports come after the header and before declarations. Import a module once
in each file that names it unless it's [in scope by default](#names-in-scope-without-an-import).

- `import Geometry.Shape` gives `Geometry.Shape.area`, not `Shape.area`.
  An `as S` replaces the full name in that file. The alias must be a fresh
  single capitalised name, not the name of any module in the program or
  standard library, even one the file doesn't import.
- `exposing` on an import **adds** unqualified names. In the example both
  `S.Rectangle` and `Rectangle` work. A type followed by `(..)` brings all
  its constructors. A constructor can't be listed separately.
- An import can list an effect group, individual operations or both.
  `import File exposing (Read)` adds just `Read`; `exposing (read)` adds
  just `read`; `exposing (Read(..))` adds `Read`, `read` and `list`.
- The same choices apply to constraints. `import Codec exposing (Encodable)`
  lets you write `where a : Encodable` and `Codec.encode(x)`. List
  `Encodable(..)` to bring in `encode` too, or `encode` for just the function.
- Unqualified names count as top-level names for clashes and shadowing.
  Qualified names don't. An unused import is allowed.

### Qualified names

There's no whitespace around a dot. A capitalised name before a dot always
names a module or part of its path. `S.origin.x` reads the field `x` of
`S.origin`. A module uses its own declarations without qualifying them.
Diagnostics and printed types use the spelling visible in that file, or
the original full module name for a type received indirectly.

### What a module exposes

Everything is private unless the header lists it. A header exposes only
its own declarations, not imports. There is no wildcard for a whole module.

- `Shape(..)` exposes a type and all constructors. `Shape` alone makes the
  type opaque. Clients can pass values around but can't construct, inspect
  or update them. Only the owner can [supply equality](#giving-an-opaque-type-equality).
  Listing just `Shape` on an **import** doesn't change its equality.
  `midnite run` can display the representation even when a program can't.
- Expose an effect group with all its operations, as in `Time(..)`, or keep
  it private. A header can't expose individual operations.
- Expose a constraint together with its function, as in `Encodable(..)`.
  An implementation is available wherever its type and constraint are
  public, even if a client gets the type through another module. Don't list
  implementations in a header. The implementing `fun` can stay private.
- Public signatures, including constructor data, callback requirements,
  implementation prerequisites and `fits` bounds, can mention only public
  types, constraints and groups. This applies to inferred signatures too.

### `main` in a module

`midnite check` and `midnite build` don't require `main` in a module with a
header. `midnite run` requires it in the entry's exposing list. Another file
can't refer to that `main`, even by qualification.

Every top-level value in the program is evaluated once, even if unused.
Dependencies come first, including imported modules. Don't rely on an order
between unrelated modules. Initialisation must be pure: importing a
[command-line program](#command-line-programs) builds the value but doesn't
launch it.

## The standard library

The compiler includes the [standard library](library/index.md). Its reference
has the signatures, examples and edge cases for each function. Look in the
module of the data you start with: `String.to_list(text)` goes one way and
`List.to_string(chars)` the other. For [binary data](#bytes), both directions
are in `Bytes`. The signature shows exactly which
[arguments to name](#named-arguments), as in `List.fold(numbers, add, ~initial = 0)`.

### Names in scope without an import

- `Int`, `String`, `Char`, `Bytes`, `List` and `Bool` (with `True`
  and `False`) are built in. All but `Bool` have [library modules](library/index.md).
- [`Option<a>`](library/Option.md) gives `Some(value)` or `None`.
  [`Result<value, error>`](library/Result.md) gives `Ok(value)` or `Err(error)`.
- [`Pair<a, b>`](library/Pair.md) holds two values, as in `Pair(3, "three")`.
  There isn't separate tuple syntax. [`Unit`](library/Unit.md) has one value,
  also called `Unit`.

Those modules, types and constructors need no import. Functions still need
the module name unless you explicitly add one, as in `import Char exposing
(digit?)`. A default module can't be aliased, and an import adding nothing,
such as `import Char`, is an error.

Import all other [library modules](library/index.md) explicitly. For
example, `import Function exposing (identity)` lets you write
`List.filter_map(options, identity)` to keep just the values inside the
`Some`s. All standard module names and `Bool` are reserved as module names
and path prefixes, including `List.Extra`. Only the library can declare
`foreign type`, `foreign fun` or `foreign effect`.

### Dates and timestamps

A [`Date`](library/Date.md) is a Gregorian calendar day in years 1 through
9999, without a time or time zone. Write `import Date`. Use `Date.parse`
for `YYYY-MM-DD` text or `Date.from_parts(~year = 2024, ~month = 2, ~day = 28)`
for numbers. An unquoted `2024-02-28` is subtraction.

```midnite
import Date


fun due_date(text) =
    let
        Ok(invoice) <- Date.parse(text)
        Ok(due) <- Date.add_days(invoice, ~count = 30)
    in
    Ok(Date.to_string(due))


main = due_date("2024-01-30")
```

This gives `Ok("2024-02-29")`. Both steps can fail with `Date.Error`:
`due_date("2023-02-29")` gives `Err(Date.InvalidDay)` and
`due_date("9999-12-31")` gives `Err(Date.OutOfRange)`. Use `==` for
equality and `<` for order. `Date`, `Time` and `Timestamp` are all
`Comparable`: `List.sort(dates)` puts days in chronological order and
`List.sort_by(events, Timestamp.date_utc)` keeps input order within a day.

A [`Time`](library/Time.md) is a time of day, not a duration. With
`import Time`, `Time.parse("09:30")` and `Time.parse("09:30:00.000")`
give the same result. Keep a local appointment as a date and a time.
Neither value implies a time zone.

A [`Timestamp`](library/Timestamp.md) identifies an instant. Its text needs
seconds and an explicit offset (`Z` or `±hh:mm`). Both `Time` and `Timestamp`
accept up to nine digits after the decimal point on the seconds. Neither
accepts leap seconds or rounds away extra digits.

```midnite
import Date
import Timestamp


main =
    Timestamp.parse("2026-01-01T00:30:00+01:00")
    |> Result.map(Timestamp.date_utc)
    |> Result.map(Date.to_string)
```

This gives `Ok("2025-12-31")`. Only the instant is kept: it's equal to
one parsed from `2025-12-31T23:30:00Z`. `Timestamp.to_string` writes UTC
with nine fractional digits and `Z`. Use `Timestamp.from_utc(~date, ~time)`
when the fields are already UTC. No conversion reads the
[wall clock](#arguments-environment-and-time) or consults a system time zone.

### Named time zones

An offset like `-04:00` tells you how to read one timestamp. To find out
which offset applies to an appointment, look up a [`TimeZone`](library/TimeZone.md)
by its IANA name and choose a [`Tzdb`](library/Tzdb.md) snapshot. Reuse
that zone for as many conversions as you need.

```midnite
module Appointments exposing
    ( suggest
    )

import TimeZone
import Timestamp
import Tzdb


fun suggest(~date, ~time) =
    let
        Ok(zone) <- TimeZone.lookup("America/New_York", ~rules = Tzdb.v2026f)
        Ok(answer) <- TimeZone.resolve(~date, ~time, ~zone)
    in
    match answer with
    | TimeZone.Gap -> Ok("Choose another time")
    | TimeZone.Unique(at) -> Ok(Timestamp.to_string(at))
    | TimeZone.Ambiguous(first, second) ->
        Ok(Timestamp.to_string(first) <> " or " <> Timestamp.to_string(second))
    end
```

In New York, `02:30` on March 9, 2025 never occurred. `01:30` on November
2 occurred twice, at `05:30Z` and `06:30Z`. `resolve` reports both, earlier
first. Neither case is an unknown zone (`Err(TimeZone.UnknownZone(name))`)
or a date outside the supported local years 1970–2099
(`Err(TimeZone.OutsideCoverage)`).

Going the other way, `TimeZone.to_local(instant, ~zone)` gives a `Result`
whose success has `date`, `time` and `offset_seconds` fields. The offset is
positive east of UTC. This direction covers one extra UTC day at each end
so every instant from `resolve` can be converted back.

The rules are part of the input. The same local appointment can give
[different answers in different releases](dates.md#where-a-numeric-offset-stops-working).
`Tzdb.v2026c` and `Tzdb.v2026f` are both available. No conversion chooses
a release or reads the host's rules. Using `Date`, `Time` or `Timestamp`
alone doesn't add the tables to the output.

### JSON

[`Json`](library/Json.md) and [`Json.Decode`](library/Json.Decode.md) are
**experimental**. For a document of unknown shape, write `import Json`.
`Json.parse(text)` gives a `Result<Json.Value, Json.Error>`. Objects keep
member order and repeated names. In `Json.Number(n)`, `n` is a `Json.Numeral`.
`Json.spelling(n)` gives the exact text of the number, even outside the
range of `Int` or `Float64`. Equality compares spellings, so `1`, `1.0`
and `1e0` are distinct. Write compact JSON with `Json.to_string` or indent
it with `Json.pretty(value, ~indent = 2)`.

For [decimal arithmetic](#exact-decimals), `Json.Decode.decimal` reads a
number directly from its digits. `Json.decimal` writes a number, not a
quoted string. The value survives the round trip but its spelling can
change: `1.00e2` becomes `100`.

For a known shape, pass a reader to `Json.Decode.parse`. A reader is a
pure function that takes a `Json.Value` and returns a `Result`. If you
already have the value, call the reader directly.

```midnite
import Json.Decode as Decode


type User = User(id : Int, name : String, email : Option<String>)


fun user(value) =
    let
        Ok(fields) <- Decode.fields(value)
        Ok(id) <- Decode.required(fields, Decode.int, ~key = "id")
        Ok(name) <- Decode.required(fields, Decode.text, ~key = "name")
        Ok(email) <- Decode.optional(fields, Decode.text, ~key = "email")
    in
    Ok(User(id, name, email))


fun users(value) =
    Decode.array(value, user)


main = Decode.parse("[{\"id\":1,\"name\":\"Sam\"}]", users)
```

This gives `Ok([User(id = 1, name = "Sam", email = None)])`. Only absence
makes `optional` give `None` or `defaulted` use its `~fallback`. A present
`null` goes to the reader; use `nullable` to accept it. Repeating a requested
key is an error. Unrequested keys are ignored after syntax checking.

`Decode.parse` calls `Json.parse` first. It builds the whole tree, with at
most 256 nested arrays and objects. Syntax errors take precedence and give
a line and column. Then readers check values in the order you call them.
For `[{"id":1,"name":0}]`, `Decode.describe` gives
`$[0].name: expected a string`.

### Sets and maps

Use a [`Set`](library/Set.md) for membership and a [`Map`](library/Map.md)
to look up a value by key. `Map.get` returns an `Option`.

```midnite
import Map
import Set


ports = Map.from_list([Pair("http", 80), Pair("https", 443)])


main =
    ["https", "unknown", "http", "https"]
    |> List.filter_map(fn (name) -> Map.get(ports, ~key = name))
    |> Set.from_list()
    |> Set.to_list()
```

This gives `[80, 443]`. Set elements and map keys must be
[`Comparable`](#constraints). Both collections keep ascending order and
use [`Order.compare`](library/Order.md) to decide which keys coincide.
In `Map.from_list` the last pair for a key wins. To use approximate numbers
as keys, choose [data identity](#comparing) with `Float64.key`.

Start with `Set.empty()` or `Map.empty()` and use `insert` or `remove` to
make a new collection. The current implementations use sorted lists: a
lookup or update can take time proportional to the size of the collection.
Prefer `from_list` to inserting a long list one element at a time.

### `Option` and `Result`

Use `Option` when absence is enough information and `Result` when the caller
needs to distinguish failures. The library uses declared error types that a
`match` can take apart. For either, `map` transforms success, `and_then`
chains a step that can itself fail and `with_default` supplies a fallback:

```midnite
fun first_number(texts) =
    texts
    |> List.first()
    |> Option.and_then(String.to_int)
    |> Option.with_default(~fallback = 0)


main = first_number(["17", "23"])
```

The callback is skipped on failure. The fallback, like any argument, is
evaluated even on success. Use `match` to compute it only when needed.

## Invocation requirements

An `effect` names a group of operations. A signature says what a call needs
with `uses`. An operation is a function; **holding it doesn't call it**.

```midnite
effect Time =
    fun now() : Int
end


fun snapshot() =
    let
        n = now()
    in
    fn (deadline) -> deadline <= n


fun live() =
    fn (deadline) -> deadline <= now()


main = [now]
```

`midnite check` gives these signatures:

```text
fun snapshot() uses Time : (Int) -> Bool
fun live() : (Int) uses Time -> Bool
main : List<() uses Time -> Int>
```

`snapshot()` needs a clock now. Its answer needs none. `live()` is pure,
but every call of its answer needs a clock. `main` stores an operation;
`main = [now()]` would require a [handler](#handlers) at initialisation.

- Declare a group at the top level with a name distinct from types and
  groups in scope. Each of its one or more operations declares fixed
  parameter and result types, without variables, a body, `where` or a
  `uses` of its own. Calling it needs its group. Same-named groups from
  different modules are distinct, regardless of aliases.
- `uses` follows the parameters, before the result. A `fun` with neither
  `uses` nor a written result infers requirements, as does an `fn`.
  Annotating parameters alone doesn't promise purity. A written result or
  function arrow without `uses` does.
- A call includes the needs of evaluating the function and arguments and
  invoking the function. All possible branches count even though only one
  runs. `List.map([], live())` still needs `Time`. A stored callback's
  requirements count when invoked, not simply because it's in a value.
- A declared allowance is a maximum for the implementation and a promise
  callers must honour. A pure function fits `() uses Time -> Int` if it
  returns an `Int`; `now` doesn't fit `() -> Int`. The direction reverses
  for function parameters: a function requiring a pure callback can't
  replace one accepting `now`. Lists and pairs preserve the direction.
- For declared types, Midnite checks each type parameter separately. In
  `type Reader<a, b> = Reader((a) -> b)`, `b` can widen as in a list. The
  callback takes `a`, so that argument must fit **both ways**. `midnite check`
  and the reference mark it `# invariant: a`, even if the constructor is
  private. Storing an unrelated `() -> Int` doesn't affect either parameter.

### Effect variables

A lowercase name in `uses` stands for a set of groups, possibly empty.
For example, the signature of `List.map` passes on whatever its callback needs:

```text
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
```

A `fun` introduces effect variables in its signature, in scope through the
body. Each use gets a fresh choice. Two callbacks sharing `e` needn't use
the same groups: `e` must cover their **union**. Results can combine several
contributions with `uses e, h`. A callback allowance such as `uses Time, e`
can have one unknown variable. Several are possible in a local function
when all are already fixed by enclosing signatures.

Values still have just one type. With `fun invoke(step) = step(1) + 1`, a
top-level `go = invoke` leaves the callback's allowance undecided. Write
`go : ((Int) -> Int) -> Int = invoke` for a pure callback, or define a `fun`
to stay generic.

### Bounds on effect variables

```midnite
effect Time =
    fun now() : Int
end


fun twice(step : () uses e -> Int) uses e : Int where e fits (Time) =
    step() + step()


main = twice(fn () -> 1)
```

`twice(now)` needs `Time`, but this `main` is pure. The definition must work
for **every** choice that fits, so `twice` can't call `now()` on its own.
Each call needs only the smallest choice that works there.

| Bound | Meaning |
|---|---|
| `e fits ()` | `e` is empty |
| `e fits (Time, Log)` | `e` may need either group, both or neither |
| `e fits (allowed)` | Everything in `e` must be allowed by `allowed` |
| `e fits (Time, rest)` | Anything in `e` not covered by `Time` must fit `rest` |

A bound introduces no names. Its left side belongs to this signature; its
right side lists groups and at most one effect variable, which may come from
an enclosing signature. Separate bounds with commas. All must hold. Don't
repeat a bound or a name within an allowance.

## Handlers

A `handle` supplies answers to operations during one expression. Without
state it gives that expression's result.

```midnite
effect Time =
    fun now() : Int
end


fun fixed(instant, job) =
    handle job() with
    | now() -> instant
    end


fun shifted(offset, job) =
    handle job() with
    | now() -> now() + offset
    end


main = fixed(40, fn () -> shifted(2, now))
```

This prints `42`. The nearest handler answers: `shifted` gets the first
call. **An answer runs outside the entire answering handler**, under the
handlers that surrounded it. Its own call to `now()` therefore reaches
`fixed`. This also bypasses any handlers installed inside the answering one.

- Answer at least one operation and every operation of each selected group
  exactly once. Other groups pass through. Use the declared operation name,
  qualified as usual, not a variable holding it.
- Bind its arguments in order with new names or `_`, without patterns,
  annotations or `~`. For `fun after?(instant : Int, ~limit : Int) : Bool`,
  a branch could be `| after?(n, bound) -> n > bound`.
- Each answer gives the result type of its operation and the caller
  continues. The handler needs the target's uncovered groups plus those
  of **all** answers, even unused ones.
- A returned function keeps the values in scope when made but uses the
  handlers in scope **when called**. Handling the creation of a function
  doesn't discharge the requirements of a later call.

### Handler state

```midnite
effect Counter =
    fun take() : Int
end


fun counting(start, job) =
    handle job() with n = start
    | take() -> Pair(n, n + 1)
    end


main = counting(7, fn () -> [take(), take(), take()])
```

This prints `Pair([7, 8, 9], 10)`.

1. The initializer runs once, before the target, under the enclosing
   handlers. The state name is in scope only in the answers. All groups of
   this handler share it; separate handlers have separate states.
2. Each branch gives `Pair(answer, next_state)`. The caller gets `answer`.
   The state changes only after the whole pair has been computed. All states
   have one type. A closure made in an answer keeps that turn's value,
   not a reference to later states.
3. The handler gives `Pair(result, final_state)`. `None` and `Err` don't
   roll back changes, even if a fallible binding ends a block early.

See the [in-memory filesystem](../test/docs.t/index/Memory.nite) and the
[indexer tests](../test/docs.t/index/Example.nite) for a larger example.

## Command-line programs

```midnite
import Cli
import Console


fun start() =
    match Console.write_line("Hello, Midnite!") with
    | Ok(Unit) -> Cli.Success
    | Err(_) -> Cli.Failure("Could not write the greeting.")
    end


main = Cli.program(start)
```

`main` has type `Cli.Program<() uses Console.Write -> Cli.Exit>`. Making the
program is pure. Only `midnite run` on an entry whose `main` has the standard
[`Cli.Program`](library/Cli.md) type launches an action. It checks it can
supply the required groups, then calls the action once after initialisation.
`check` and `build` don't require a particular host.

- `Cli.Success` exits with status 0. `Cli.Failure(message)` writes the
  message and a newline to standard error and exits with status 1.
  `main = Cli.Failure("stale")` alone is ordinary data, not a program.
- `Cli.run(app)` calls the action under the caller's handlers and returns
  the exit as data. This lets [a test](../test/process.t/command/Verify.nite)
  run a command without launching it at the host.
- `Ctrl-C` requests cancellation, waits for cleanup and exits with status
  130. A second interrupt can force termination without cleanup.

### Arguments, environment and time

`Cli.arguments()` needs `Cli.Arguments` and gives the command's arguments
as a `List<String>`, or `[]` when none were passed. The source file and
options of `midnite run` aren't arguments. Use `--` to pass options through
to the program. For example:

```sh
midnite run report.nite --allow-env=MODE -- --check "two words"
```

The arguments are `["--check", "two words"]`. They must be UTF-8. After
`--`, even `--allow-env=MODE` would be an argument, not a grant.

**Environment access is denied by default.** [`Env.get("MODE")`](library/Env.md)
needs `Env.Read`. Repeat `--allow-env=NAME` for each exact name to allow.
A name must be nonempty UTF-8 without `=`. An ungranted read gives
`Err(Env.Denied(name))` whether or not the variable is set. A granted name
can be missing (`Err(Env.Missing(name))`), set to empty text (`Ok("")`)
or contain invalid UTF-8 (`Err(Env.InvalidUtf8(name))`).
See the [lookup command](../test/process.t/command/lookup.nite).

[`Clock.now()`](library/Clock.md) needs `Clock.Read` and gives the number
of milliseconds since the Unix epoch as an `Int`. It needs no grant. The
wall clock can move backwards; use `Task.timeout` for a duration. It's
independent of [simulated time](#simulated-time). To test against a fixed
instant, handle the read just like any other operation:

```midnite
import Clock


fun expired?(deadline) =
    deadline <= Clock.now()


main =
    handle expired?(1000) with
    | Clock.now() -> 999
    end
```

With `import Timestamp`, `Clock.now() |> Timestamp.from_unix_milliseconds()`
gives [`Ok(timestamp)`](#dates-and-timestamps) or `Err(Timestamp.OutOfRange)`:
a handler can return any `Int`. Going back, `Timestamp.to_unix_milliseconds`
gives `Err(Timestamp.InexactMilliseconds)` for a fraction of a millisecond.

### The console

The host answers [`Console.Read` and `Console.Write`](library/Console.md).
A call needing a handler and a call that can fail are different things:
even a handler that writes nothing must answer `Console.write_line` with a
`Result`. To test the greeting, replace its `main` with:

```midnite
main =
    handle start() with lines = []
    | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
    end
```

This prints `Pair(Cli.Success, ["Hello, Midnite!"])`. Compare the
[interactive greeting](../test/process.t/command/Ask.nite) with its
[recorded transcript](../test/process.t/command/transcript.nite).

Input is UTF-8, one line per call, without the final `\n` or `\r\n`. A lone
`\r` and a byte order mark are data. A blank line gives `Ok("")`; end of
input gives `Err(Console.EndOfInput)`. An invalid line gives
`Err(Console.InvalidUtf8)` without consuming the next one. Readers take turns
in request order. Cancelling a waiting reader leaves even a partial line for
the next reader. Writes add a newline and don't interleave, but a failed
write may have written part of a line.

### Files and permissions

**File access is denied by default.** `uses File.Read` means a call needs
a handler, not permission to read any particular path. For example, from
the repository root, with a text file named `original`:

```sh
midnite run test/files.t/files/Copy.nite --allow-read=original --allow-write=copy.txt
```

- Repeat `--allow-read=PATH` and `--allow-write=PATH` independently. An
  existing directory grants its tree; a file grant covers just that name,
  even if it doesn't exist yet. It doesn't allow listing the parent. `.`
  grants the working directory and its descendants.
- Relative paths start at the command's working directory, not the source
  file. Absolute paths start at `/`. The host reduces `.` and `..` and
  compares whole components. A grant for `src` covers neither `src-old`
  nor `src/../other`. Empty paths and paths containing NUL are denied.
- Grants pin directories (the parent for a file). The host follows no
  symlinks, even in a grant. Use physical paths. The host accepts only
  directories and regular files with a single hard link. An unusable grant
  gives no access.
- A refusal gives `Err(File.Denied(path))` with the supplied path, without
  revealing whether it exists. For `File.create` and `File.publish` it is
  `Err(File.CannotCreate(File.Denied(path)))`. A permitted lookup of a
  missing file gives `Err(File.Missing(path))`. This differs from an
  unsupported effect group, which prevents the action from starting.

[`File`](library/File.md) has two groups that use read grants:

- `File.kind(path)` needs `File.Inspect`. It gives `Ok(File.Regular)` or
  `Ok(File.Directory)` without reading the contents or listing the parent.
  A regular file can contain binary data.
- `File.list` and `File.read` need `File.Read`. They list names in a
  directory and read a whole file as UTF-8 text. An inspection doesn't
  guarantee that either will succeed: permissions can differ and the path
  can change between calls.

All three ways to save UTF-8 text need an existing directory and a write
grant. None needs a read grant.

- `File.write(path, ~contents)` needs `File.Write`. It creates the file
  or replaces its contents.
- `File.create(path, ~contents)` needs `File.Create`. It never replaces a
  file. If another creator takes the name first, the result is
  `Err(File.AlreadyExists(path))`. Other failures give
  `Err(File.CannotCreate(error))` with the usual `File.Error`. Checking
  first and then calling `File.write` would leave time for another writer
  to create the file in between.
- `File.publish(path, ~contents)` needs `File.Publish`. It never replaces a
  file either, and gives the same errors as `File.create`. It writes the
  text privately before taking the name. Readers see either no file from
  this call or the complete file, never a prefix. With `write` and `create`,
  readers can see a partial file, even after a failure.

`midnite run` needs file system support for publication. On Linux it needs
an unnamed temporary file that it can link into the destination directory.
On macOS it needs a file system that can clone a file without following
links, with the command's temporary directory on the same volume. If the
host can't publish this way, it returns `Err(File.CannotCreate(File.WriteFailed(path)))`
rather than falling back to `create` or `write`.

Within one `midnite run`, inspections and reads can overlap. Each file
change waits for earlier inspections and reads to finish and runs alone.
Cancellation doesn't undo a change: even a cancelled job may have published
a complete file. Success doesn't guarantee that the data will survive a
system crash.

The [index checker](../test/docs.t/index/Check.nite) needs only read grants;
the [updater](../test/docs.t/index/Update.nite) needs a write grant only
when it actually changes the index.

`File.describe(error)` gives a short reason such as `"permission denied"`.
`File.error_path(error)` gives the original path separately, so the program
can quote or escape it. Both take a `File.Error`, including the one inside
`File.CannotCreate(error)`. Match on the error itself, not the message, to
decide what to do next.

Grants apply to `File`, `Env` and `Http.Server` under `midnite run`.
**They aren't a sandbox for untrusted code.** They don't restrict the
compiler, Node.js or standard streams. Forwarding an operation and starting
a job confer no extra access. A handler can simulate a denial but isn't a
security boundary.

## HTTP servers

Write the application as a function from an [`Http.Request`](library/Http.md)
to an `Http.Response`. Pass that function to [`Http.Server.serve`](library/Http.Server.md)
inside a command. This API is experimental.

```midnite
import Cli
import Http
import Http.Server as Server


fun respond(request : Http.Request) =
    match request.path with
    | [] -> Http.ok("Hello, Midnite!")
    | ["health"] -> Http.ok("Healthy")
    | _ -> Http.not_found()
    end


fun start() =
    match Server.serve(Server.local(~port = 8080), respond) with
    | Ok(Unit) -> Cli.Success
    | Err(error) -> Cli.Failure(Server.describe(error))
    end


main = Cli.program(start)
```

Save this as `hello.nite`. Run `midnite run hello.nite --allow-listen=127.0.0.1:8080`
and open `http://127.0.0.1:8080/health`. To test the route, call
`respond(Http.request(~method = Http.Get, ~path = ["health"]))` and check
that it returns `Http.ok("Healthy")`. No port, grant or simulated clock
is needed.

- **Listening is denied by default.** `serve` needs `Server.Listen`,
  `Task.Concurrent` and whatever `respond` needs. Repeat `--allow-listen`
  for each exact numeric IPv4 address and port. No wildcards, hostnames,
  ranges or implicit grants. `Server.local(~port = 0)` with
  `--allow-listen=127.0.0.1:0` lets the OS choose a loopback port, not
  the program. Read the bound endpoint on standard error. Denial and an
  occupied address are different `Err` values; match them in the action.
  Importing and building don't bind.
- **Route on decoded segments.** `/a/` gives `["a", ""]`.
  `Http.parse_target(~method = Http.Get, ~target = "/a/?x=1")` splits
  the path and query before decoding UTF-8 escapes. It rejects dot
  segments and encoded path separators. Escape characters such as `[`, `]`
  and `|` in queries as `%5B`, `%5D` and `%7C`. Don't decode again.
  `Http.values` gives all values of a header in order. `Http.json` makes a
  JSON response; use [`Json.Decode`](#json) to read `request.body`.
- **Use HTTP/1.1.** Serve on loopback or behind a trusted TLS front end
  configured to use HTTP/1.1 upstream, not HTTP/1.0. The host answers only
  the first request on a connection, ignores upgrade offers and closes after
  the reply. No streaming or compression. Leave framing and connection
  headers to the server.
- **Bound the work.** The host accepts at most 16 KiB of request head, 100
  fields and 8 KiB of target. It checks body limits in UTF-8 **bytes**.
  Incomplete uploads take a connection but no application slot. A full
  server can drop connections or return 503. The host rejects oversized
  bodies before dispatch. It sends 413 and discards a bounded amount of
  incoming data to give the client a chance to read the reply.
- **Return expected errors as responses.** For a divisor from a request,
  use [`Int.checked_div`](#recoverable-integer-arithmetic) and turn the
  `Err` into a response. An [arithmetic failure](#failures-at-run-time)
  in `respond`, its child jobs or their cleanup stops just that request.
  The server cancels the request's other jobs, waits for cleanup and sends
  an empty 500 if it can still reply. It won't replace a timeout response.
  This isn't an `Err` from `serve`. The host reports the failure on standard
  error, not to the client. An invalid or oversized response also gets an
  empty 500 and a diagnostic.
- **Share state deliberately.** Install a [stateful handler](#handlers-in-jobs)
  around `serve` to share it across requests. Keep each turn short. Neither
  cancellation nor a 500 undoes a completed change. If a request reserves
  a seat and then fails, the seat is still taken. A write finishing doesn't
  prove the client received the reply.
- **Stop the server.** SIGTERM stops admission and drains active requests.
  If the grace period expires, the host cancels remaining requests and
  `serve` returns `Err(Server.DrainTimedOut)` after cleanup. If a command
  needs `Server.Listen` but has no listener to drain (for example during
  startup), SIGTERM cancels the command. Ctrl-C or loss of the command
  holding the grants cancels the command without draining. [Cancellation
  is cooperative](#waiting-and-cancellation) and waits for cleanup.

If a background job should stop when `serve` returns, use
`Task.race(listen, background)` with two jobs returning the same type.
The first to finish cancels the other, so if `background` finishes first
it also stops the server. `Task.both` waits for **both** jobs, even after
SIGTERM has drained the listener.

The [reservations application](../test/http.t/src/Reservations.nite) handles
`POST /reservations` and `GET /reservations/A1`. A single operation checks
and claims a seat. The [command](../test/http.t/src/Main.nite) installs one
in-memory store. Its [tests](../test/http.t/test/ConcurrencyTest.nite) run
competing claims and cancel before and after commit without starting a server:

```sh
midnite test test/http.t
midnite run test/http.t/src/Main.nite --allow-listen=127.0.0.1:8080
```

From another terminal, try the POST twice. The first returns 201, the
second 409. Seats are A1 to A9. This example limits request bodies to 4 KiB,
has no authentication and clears the store on restart.

```sh
curl -i -H 'Content-Type: application/json' -d '{"seat":"A1","name":"Ada"}' http://127.0.0.1:8080/reservations
curl -i http://127.0.0.1:8080/reservations/A1
```

## Structured concurrency

A job is an ordinary function. Waiting for I/O can let another job proceed;
it doesn't change the result type or automatically start work in parallel.
[`Task`](library/Task.md) supplies the operations for running jobs together.

### Starting and joining jobs

The call owns all the work it starts. When it returns, every child and its
descendants have stopped, including cleanup. Arguments such as `make_job()`
in `Task.both(make_job(), other)` are evaluated before either job starts.

- `Task.both` returns a pair in argument order. `Task.map` starts calls in
  list order and keeps answers in that order. Each completion frees a slot;
  `~limit` counts calls including cleanup, not their children. A limit below
  one means one. `List.map` remains sequential.
- `Task.race` takes the first answer, even `None` or `Err`, cancels the
  other job and waits for it to stop. Don't rely on tie order at the host.
  An [arithmetic failure](#failures-at-run-time) stops the group even if
  it happens in the losing job's cleanup. The winner can't hide it.
- These calls need `Task.Concurrent` in addition to the jobs' requirements,
  even if the jobs are pure. It has no operations to handle yourself. The
  host supplies it to a command; `Task.simulate` supplies it in pure code.

### Handlers in jobs

Jobs inherit the handlers at the call that starts them. An answer runs in
the requesting job. Answers can overlap unless their handler has state.
A stateful handler takes one turn at a time in arrival order **across all
its groups**, holding the turn even while waiting. An interrupted answer
that hasn't produced a pair makes no state change, but doesn't undo effects
already forwarded. Put a handler inside each job for independent states.

### Waiting and cancellation

`Task.sleep(~milliseconds)` needs only `Task.Wait`, an ordinary group that
can be handled or forwarded. `Task.timeout` races a job against the caller's
`Task.sleep`. For example, `Task.timeout(Console.read_line, ~milliseconds = 1500)`
returns `None` for a timeout, `Some(Ok(line))` for a line or
`Some(Err(problem))` for a read error. A nonpositive timeout never starts
the job.

Cancellation reaches descendants and stops admission of new work. It's
cooperative, not a failure value. An outer cancellation stops an inner
timeout rather than letting it return `None` and continue. `Task.yield()`
gives other jobs and cancellation a turn. A loop that never yields or an
operation that must finish can delay return well beyond a timeout.

Once `Task.ensure(job, ~cleanup)` starts the job, it calls `cleanup()` once
on success, cancellation or runtime failure. Cleanup returns `Unit`. Nested
cleanups run inside out and can themselves wait. Enclosing cancellation
waits for cleanup; forced termination or resource exhaustion may prevent it.

### Simulated time

```midnite
import Task


fun slow() =
    let
        Unit = Task.sleep(~milliseconds = 1000)
    in
    42


main = Task.simulate(fn () -> Task.timeout(slow, ~milliseconds = 5))
```

This gives `None` without waiting five real milliseconds. The simulation
provides `Task.Concurrent` and `Task.Wait` only. Handle other operations
**inside** the simulation. Ready jobs take turns in queue order, left first.
Yielding or sleeping for zero or less goes to the back. Time advances to
the next timer only when no job is ready. Ties wake in registration order;
`Task.timeout` registers its wait first, so a sleep of exactly five would
also time out. A job yielding forever prevents time from advancing.

## Tests

For the [shape module](#files-and-modules), put this in
`test/Geometry/ShapeTest.nite`:

```midnite
module Geometry.ShapeTest exposing
    ( rectangle
    , square
    )

import Geometry.Shape as Shape
import Test


fun square() =
    Shape.area(Shape.Square(3))
    |> Test.equal(~expected = 9)


fun rectangle() =
    Test.equal(Shape.area(Shape.Rectangle(2, 5)), ~expected = 10)
```

Run `midnite test` from the directory containing `test/`. No manifest or
`main` is needed. Each `*Test.nite` module under `test/` is a suite. List
at least one test in its header. Each value listed directly must be a test:
a pure `fun` taking no arguments and returning a [`Test.Check`](library/Test.md)
of a known type. A private function with that shape is an error, to catch
accidentally omitted tests.

The [usual rules for public signatures](#what-a-module-exposes) apply. For
example, if `reads` returns `Test.Check<Result<Edit, String>>` and the suite
declares `Edit`, write `module EditTest exposing (Edit(..), reads)` to
compare by constructor and fields. Only `reads` runs. With `Edit` instead
of `Edit(..)`, [define its equality](#giving-an-opaque-type-equality) to
use `Test.equal`. The suite can see the fields in its failure reports while
other modules see an opaque type. Types, effect groups, constraints and
members exposed with `(..)` don't register tests.

- `Test.equal(actual, ~expected)` uses `==` and keeps both values on failure.
  The runner shows them without evaluating the test again.
- `Test.expect(condition, ~message = "…")` reports the message if the
  condition is false. A branch can also return `Test.Pass` or
  `Test.Fail("…")` directly. If nothing settles the type of the check,
  annotate the result, for example `fun ready() : Test.Check<Unit> = …`.
- Keep helpers private or share them through modules such as
  `test/Support/Fixture.nite` (`import Support.Fixture as Fixture`).
  A helper module doesn't need a `Test` suffix or any registration.

One test can check many inputs. The [time suite](../test/Library/TimeTest.nite)
checks all 86,400 whole seconds, then uses fixed seeds to sample fractional
times. Its [table helper](../test/Support/Table.nite) keeps the first
mismatching input with both outputs. Its [generator](../test/Support/Fuzz.nite)
handles its own draws, so `--exact` repeats the same inputs without a clock
or random host state. The [collection tests](../test/Library/CollectionsTest.nite)
also try shorter lists on a mismatch. They show the smaller failing input
with the original sample's index. These helpers are ordinary test modules
in this repository, not part of the standard library.

### Reading failures

For small values, the runner shows both values in full. For a long list,
string or nested value it looks for a visible difference. For example, if
only the last event in a long transcript differs, you might see:

```text
difference at list index 9999 → field message
expected: "complete"
actual:   "skipped"
```

List, character and byte indices start at zero, as in `List.at`, `String.at`
and `Bytes.at`. Constructor arguments are numbered from one. `…` marks
omitted text or parts of a value. The search is bounded, so a very large or
deep value may show only its outer shape. Long failure messages are
shortened too.

Tests show wide integers, decimals and fractions as numbers, just as
`midnite run` does. Other values with private constructors appear by type,
not by constructor. To see why two durations differ, for instance, compare
their public millisecond counts.
`Test.equal_by(actual, Float64.key, ~expected)` compares the
[keys](#comparing) but shows the original numbers on failure. For a
tolerance test, check a predicate instead.

### Test imports and effects

A test client can import modules from `test/` and `src/`. If there's no
`src/` directory, use the directory containing `test/` as the application
root instead. Paths in **each** tree must match module names: there's no
`Test.` prefix. If both trees supply the same import, rename one. Even
when testing, application modules can't import from `test/`.

Tests see the same public interface as any other client. They can't call
private helpers, use hidden constructors or import a script or another
file's `main`. To test a one-file script, give it a module header exposing
the functions to check, or move them into a module.

To exercise a command, expose its `Cli.Program` in a module and bind `main`
to that same value. Use `Cli.run` under [handlers](#handlers) in the test.
The test runner supplies no host effects. For an [HTTP server](#http-servers),
call the application directly. To exercise startup, pass a finite serving
function to the [program constructor](../test/http.t/test/CommandTest.nite).
Use [simulated time](#simulated-time)
for waiting and concurrency. See the [timer command](../test/testing.t/src/Timer/Command.nite),
[console replay](../test/testing.t/test/Support/Replay.nite) and
[deadline tests](../test/testing.t/test/Integration/CommandTest.nite).

### Running tests

```sh
midnite test                              # current project
midnite test path/to/project
midnite test test/Geometry                # suites in one subtree
midnite test test/Geometry/ShapeTest.nite # one suite
midnite test Geometry/Shape.nite          # examples and companion suites
midnite test --list
midnite test --list --filter ShapeTest
midnite test --filter square
midnite test --exact Geometry.ShapeTest.square
```

A project run selects suites from `test/` and documentation examples from
application sources, including modules not imported by `main`. A source file
selects the companion suite of each application module in its import graph,
including itself: `Geometry.Shape` selects `Geometry.ShapeTest` if present.
The spelling must match, including case. Within each tree, discovery accepts
linked files and descends through capitalised module directories, but not
through directory links or `test/fixtures/`.

A suite selects its own tests, not the tests of its imports.
Reachable [documentation examples](#running-the-examples) run once, after
the suites. `--examples` selects just examples. Use `--verbose` for a
summary per suite.

To work on a subset, use the full names shown by `midnite test --list`:

- `--exact Geometry.ShapeTest.square` looks for just `Geometry/ShapeTest.nite`
  under `test/`. An error in an unrelated suite won't block this run.
- `--filter square` matches a case-sensitive substring of the full name.
  It reads the suite headers and skips the imports and declarations of
  suites with no matching names. Missing, malformed or misplaced headers
  still need fixing.
- `--list` works with either filter. It checks the selected suites and
  lists their matching tests in run order, without generating JavaScript
  or starting Node.js.

These options select named tests, not examples. A name only narrows the
selection made by the path. Midnite still checks each selected suite in
full, including its imports. It also checks any file you name explicitly
and the sources in a source subtree you select. Run `midnite test` without
a filter to check the whole project.

`midnite check test/Geometry/ShapeTest.nite` checks the suite without
running it. Explicit `run` and `build` commands can also name clients in
`test/`, for example a driver with its own `main`. Use `-o` when building
one so the output has a directory of its own. Production commands never
discover tests.

All selected entries must compile before execution. Tests run sequentially
with Node.js, by module name and then in header order. Each suite has its
own modules: even when two suites run in the same process, each initialises
its own copy of a shared fixture. A failed check or runtime error in one
test doesn't prevent later tests from running. A failure during module
initialisation stops the run.

The exit status is `0` on success, `1` for failed tests or examples, `123`
for a compilation, discovery or runner error, `124` for a command-line
parsing error and `130` on interrupt. A missing or incomplete report is a
runner error, not a pass.
An empty project or unmatched filter is an error. An explicit file with
nothing to run still succeeds.

## Doc comments

See [the `Geometry.Shape` example](#files-and-modules). Each line starts
with exactly `##` followed by a space or the end of the line. Use `##` for
an empty line within a comment. `###` starts an ordinary comment.

Put a doc comment directly above a module header, type, constraint,
constraint function, effect group, operation, top-level function or value,
without a blank line or ordinary comment in between. Private declarations
can have docs too. Imports, implementations, local declarations, constructors
and fields can't. A script has no module doc.

The text is Markdown. The first paragraph is the summary; the first and
last lines must contain text. Put applied types like `List<a>` in backticks
so the angle brackets won't be read as HTML. Outside code blocks a line
beginning with `@` and a lowercase letter is reserved. Close all fenced
blocks before the end of the comment.

### Examples in a doc comment

An unlabelled fenced block contains examples. Each is a `Bool` expression
that should give `True`. Start each on its own line; indent continuations
relative to the opening fence. Blank lines are ignored outside multiline
strings. Label the block `midnite`, `text` or another language to show
code without checking it.

Write an example as a **client** of the module. It sees the default imports
and the module itself under its full name, not the module's own imports or
private names. Only modules and exposed declarations can have examples.
When checking the standard library itself (`--library`), the client imports
all standard modules by their full names. A program using one of those
examples still needs the corresponding imports.
`check`, `run` and `build` don't type-check or run examples.

## Generated documentation

```sh
midnite docs Geometry/Shape.nite -o reference
midnite docs --library --format markdown -o library
```

`midnite docs` requires an output directory and a module with a header,
or `--library`. It checks the program and all example types before writing
anything. It doesn't run the examples. A module gets a page, as does each
reachable program module. Library pages are generated separately.

Pages sit beside the index (`Geometry.Shape.html`, not a subdirectory).
Names can't collide with `index` or each other ignoring case. Pages show
public declarations in header order with their signatures and docs. HTML
links recognised names in backticks and omits raw HTML. `--format markdown`
writes `.md` files with the original Markdown.

## Running the examples

```sh
midnite test --examples report.nite
midnite test --library
```

`midnite test` runs examples alongside [tests](#tests) by default. Use
`--examples` for examples alone. A script can be the entry: its imports
supply the examples. Use `--library` for the standard library. No
command-line action is launched.

An example that returns `False` or stops with a runtime error fails the
command but doesn't prevent later examples from running. Diagnostics point
into the doc comment. When the example itself is an `==`, the runner
evaluates the operands once, left to right. On failure it shows those
values as `left` and `right`, with the same [limits on what it shows](#reading-failures)
as for `Test.equal`. Failure during top-level initialisation stops the run
before any examples.

## Failures at run time

Unlike `None` or `Err`, these failures stop the computation. A handler
can't catch them:

- overflow in an ordinary integer operator, including negating the smallest `Int`;
- ordinary `div` or `mod` by zero, or `^` with a negative exponent;
- a shift count outside `0` through `63`.

Use [`Int.(…)`](#recoverable-integer-arithmetic) to get an `Err` for the
first two kinds of failure instead.

The first such failure in [evaluation order](#evaluation-order) stops the
expression, even if its value is unused. `let unused = 1 div 0 in 2 ^ -1`
fails at the division. The power never runs. This rule doesn't order
separate jobs or skip [cleanup](#waiting-and-cancellation).

An arithmetic failure normally stops the command after cleanup. During
an [HTTP request](#http-servers) it stops at that request instead. Calling
`respond` directly doesn't set up this boundary, and a failure in a job
running alongside `serve` still stops the command.

[Float64 arithmetic](#approximate-numbers) doesn't trap. Host faults and
resource exhaustion aren't arithmetic failures. Running out of memory,
stack or space for a `String` or `Bytes` value can still stop the server.

## JavaScript output

`midnite build report.nite` writes ES modules beside their sources. With
`-o out/app.mjs` the entry goes there and imported modules go under `out`
by module path, such as `out/Geometry/Shape.mjs`. Used library modules go
under `midnite/`. Keep these files together. Output paths mustn't collide,
even ignoring case. A build doesn't include the `run` launcher or its host
handlers.

A script exports its top-level declarations. A module exports the values,
functions, constructors and operations its header makes public. In both
cases, functions with type constraints are for Midnite callers only. An
exported `empty?` is named `empty$q` in JavaScript. Argument labels aren't
passed.

| Midnite | JavaScript caller |
|---|---|
| `Int` | In-range `bigint`, even for small integers, arguments inside data and callback results |
| `Int.Wide.Wide` | `bigint` with at most 4,096 decimal digits, excluding the sign |
| `Float64.Float64`, `Char` | `number` (a Unicode scalar number for `Char`) |
| `Bool`, `String` | Boolean, string of whole Unicode characters |
| `Bytes` | Opaque value. Pass it between Midnite functions from the same build; use `Bytes` in Midnite to construct or inspect it. |
| Constructor | Use the exported value or call the constructor with data in declaration order. The tag is `$`, the parts `$0`, `$1`, … |
| List | Linked cells tagged `"::"` ending in `"[]"`, not a JavaScript array |

For `fun next(n) = n + 1`, call `next(41n)` and expect `42n`, not `42`.
A generic function like `fun first(xs) = List.first(xs)` works too. But
`fun same?(x, y) = x == y` needs `Eq`, and JavaScript values don't identify
the right comparison. For **any** type constraint, inferred or written,
export a wrapper that settles the constrained types. For example, write
`fun same_ints?(x : Int, y : Int) = same?(x, y)` or
`fun sort_dates(xs : List<Date.Date>) = List.sort(xs)`. Leave names starting
with `$` to the compiler.

Rebuild modules together when changing compiler versions. A call that can
need operations takes the caller's handlers after the ordinary arguments;
use `midnite run` to supply the standard command-line host.

### Backend limits

- A direct self-call in tail position runs as a loop. This includes the
  branches of `if` and `match`, the result of `let`, the right of `and`
  or `or`, and a final piped call. Mutual recursion, work after the call
  and installing a fresh handler around each call can still use stack.
- `midnite run` gives the program a 256 MB stack. A built module has its
  JavaScript caller's stack. Deeply nested expressions and data can hit
  that limit. Prefer a list literal over a long chain of `::` in source.
- JavaScript limits string size in UTF-16 units, about 536 million on
  Node.js 24. Midnite still measures positions in characters. A printed
  `Float64` can use exponent notation like `1e+21`; in source write
  `1.0e21f64`.
