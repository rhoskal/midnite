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
shows that `double` takes and returns the same [numeric type](#numeric-constraints):
`fun double(n : a) : a where a : Numeric`. Here `List.range` supplies `Int`s,
so `main` is a `List<Int>`.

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
- **Data:** [Types and literals](#types-and-literals) · [Bytes](#bytes) ·
  [Type declarations](#type-declarations) · [Fields](#fields) ·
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

Hover over a [number](#numbers) in an expression or pattern to see its
inferred type. For example, `0.1` can be a `Rational`, a `Float` or a
variable with a `Fractional` constraint.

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

Reserved words: `fun` `fn` `let` `assert` `in` `if` `then` `else` `and` `or` `not`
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
[Binary data](#bytes) prints as a byte count and a short hexadecimal preview,
not raw output. Constructors print with their data, including field names.
A function inside a value prints as `<function>`.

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
the same type. A `let` has one or more steps before `in`: local declarations,
[pattern bindings](#patterns-in-a-let) or [assertions](#assertions).
The expression after `in` gives its result if all the steps succeed.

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

### Assertions

Use `assert` to check an invariant your code is responsible for maintaining.
For example, after filtering a list and counting how many items you kept
and dropped, `assert kept + dropped == List.length(items)` checks the total.
For ordinary invalid input, return an `Option` or `Result` instead.

`assert` is a step in a `let`, not an expression. It binds no names.
`let assert True in 42` gives `42`. `let assert False in 42` stops with a
[runtime failure](#failures-at-run-time) showing the location and failed
condition. Assertions run in every build, including in pure functions.

The condition must be a `Bool` and has the same effect requirements as it
would in an `if`. The assertion itself needs no effect group. The compiler
checks the rest of the block even after `assert False`. After a successful
assertion, [arithmetic](#checking-divisors-and-exponents) can rely on the
same facts as in the `then` branch of an `if` with that condition.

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
  chosen branch. A `let` runs its steps in order. Each `assert` evaluates
  its condition once if reached. A [failed `<-`](#fallible-bindings) skips
  every remaining step, including assertions. Defining a function doesn't run it.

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
| `Rational` | `1 / 3`, `3.14`, `-1.5`, `1_000.5`, `1.0e-3` |
| `Float` | `1 /. 3`, `Float.approximate(7)` |
| `Bool` | `True`, `False` |
| `String` | `"hello"`, `""`, `"a\nb"` |
| `Char` | `'a'`, `'\n'`, `'\u{1F600}'` |
| `Bytes` | `Bytes.empty()`, `Bytes.from_string("hello")` |
| `List<a>` | `[1, 2, 3]`, `[]` |

### Numbers

Numbers are exact by default. A literal takes its type from the surrounding
program. If nothing else decides, `2` is an `Int` and `2.0` is a `Rational`.
A point rules out `Int`, even when the number is whole.

```midnite
price = 19.99 # Rational


quantities = [1, 2, 0.5] # List<Rational>


approximate : Float = 0.1 + 0.2


main = Pair(0.1 + 0.2, approximate)
```

This prints `Pair(0.3, 0.30000000000000004)`. The annotation makes the
second sum a binary64 addition. A literal can take the type of its
neighbour: `price * 2` works. A value that already has a type **doesn't
convert implicitly**. For `count : Int`, write `price * Int.to_rational(count)`.

A top-level value gets its type from its definition alone. A local value
has one type across **all** its uses in the enclosing declaration, even
later ones:

```midnite
main =
    let
        total = 0.1 + 0.2
        same = total == 0.3
    in
    Pair(same, Float.to_string(total))
```

This gives `Pair(False, "0.30000000000000004")`. `Float.to_string` needs a
`Float`, so the addition and comparison both use binary64. To keep the
calculation exact, write `total : Rational = 0.1 + 0.2` and use
`Rational.to_string(total)`. To round only for display, use
`Float.to_string(Float.approximate(total))`.

An `Int` is a signed integer of arbitrary precision. There is no largest
or smallest `Int`. Intermediate results are exact too: `2 ^ 100 + 1 - 2 ^ 100`
is `1`. Large integers cost time and space; a program that runs out of
resources stops rather than rounding or wrapping the answer.

- The prefixes `0b`, `0o` and `0x` are lowercase. Hexadecimal digits can
  use either case. `010` is ten. `_` can separate digits in any base.
  Bases affect spelling only: `0xFF` and `255` match the same value.
- A high bit never implies a minus sign. `0xFFFF_FFFF_FFFF_FFFF` is
  `18446744073709551615`, not `-1`. Put `-` before a number to negate it,
  in any base. The pattern `-0x1_0000_0000_0000_0000` matches `-2 ^ 64`.
- A decimal point needs a digit on each side. An optional lowercase `e`
  takes an optional `-` and decimal digits, with no `+` or underscores in
  the exponent. Write `1.0e3`, not `1e3`. The compiler limits the exponent
  of a nonzero literal that needs an exact value to −1,000,000 through
  1,000,000. Zero needs no expansion.

In a `Float` context a decimal-point literal rounds directly to the nearest
binary64 value, breaking ties toward the even neighbour. It can overflow
to infinity or underflow to signed zero. An **integer literal must be exact**:
`9007199254740993` can't be a `Float`, but `9007199254740994` can.
Use [`Float.approximate`](library/Float.md) to allow rounding explicitly.

### Exact fractions

A [`Rational`](library/Rational.md) is an exact ratio of integers. Its
numerator and denominator are in lowest terms, the denominator is positive
and zero is `0/1`. Use `/` to divide exactly, even when no finite decimal
can give the answer.

```midnite
price = 19.99


third = price / 3


remaining = price - third


main = Pair(remaining, remaining == 2 * third)
```

This prints `Pair(1999/150, True)`. No rounding has taken place. To split
the price into whole cents, the application still has to choose who gets
the extra cent.

`midnite run` and `Rational.to_string` use a
terminating decimal when possible (`0.125`, `5.0`, `19.9`) and a reduced
fraction otherwise. The result doesn't remember how many decimal places
were written: `19.90` and `19.9` give the same number.

A small value can still need a large fraction. Starting at zero and
replacing `x` with `(x + 1) / 2` gives `1/2`, `3/4`, `7/8` and so on.
The denominator doubles at every step. The result stays below one, but
storing it takes more space and each step can cost more time. Midnite
never rounds it to save space.

When the denominator might be zero, use `Rational.divide(n, d)`. Each
operand can be an `Int` or a `Rational`. The result is `Some(n / d)` if
`d` is nonzero and `None` otherwise. See
[checking divisors and exponents](#checking-divisors-and-exponents).

### Converting numbers

Conversions between number types preserve the value. `Int.to_rational`
always succeeds. The others give `Some` of the same number in the new
type, or `None` if that isn't possible:

- `Int.to_float` and `Rational.to_float` require an exact binary64 value.
  `Rational.to_float(0.5)` gives `Some(0.5)` but `Rational.to_float(0.1)`
  and `Int.to_float(9007199254740993)` give `None`.
- `Rational.to_int` and `Float.to_int` require a finite whole number.
- `Float.to_rational` gives the exact value stored in any finite `Float`.
  For `0.1` that's `Some(3602879701896397 / 36028797018963968)`, not
  `Some(1 / 10)`. Both floating zeros become exact zero.

[`Float.approximate(x)`](library/Float.md) **allows** rounding, overflow
and underflow. It takes any number and gives a `Float`. It doesn't make
its argument a `Float` first: `Float.approximate(0.1 + 0.2)` rounds the
exact sum once to `0.3`. A `Float` annotation on the sum itself would give
`0.30000000000000004`.

### Rounding and formatting

To round, choose a [`Rounding.Mode`](library/Rounding.md). The nearest
modes differ only at ties: `NearestEven` chooses the even neighbour,
`NearestAway` goes away from zero and `NearestTiesPositive` chooses the
greater neighbour. `Floor`, `Ceiling` and `Truncate` go towards negative
infinity, positive infinity and zero respectively.

```midnite
mode = Rounding.NearestEven


rounded = Rational.round(19.995, ~places = 2, ~mode)


main = Pair(rounded, Rational.format(19.995, ~places = 2, ~mode))
```

This gives `Pair(20.0, "20.00")`. `Rational.round` returns a number;
`Rational.format` returns text with the requested number of digits after
the point. Zero places means units. Negative places round to tens,
hundreds and so on. At zero or fewer places the text has no point:
`Rational.format(1250, ~places = -2, ~mode = Rounding.NearestEven)` gives
`"1200"`.

`Float.format` takes the same arguments but rounds the **stored binary
value**. With two places and `NearestEven`, `Rational.format` prints
`2.675` as `"2.68"`, but `Float.format` prints `"2.67"`: the nearest
`Float` is slightly below the tie. A rounded zero keeps the input's sign.

For a whole number use `Rational.round_to_int(x, ~mode)` or
`Float.round_to_int(x, ~mode)`. The first gives an `Int`; the second gives
an `Option<Int>` because an infinity or `NaN` has no integer answer.
`Float.round(x, ~mode)` keeps the result a `Float`. It preserves infinities
and `NaN`, and a zero result keeps the input's sign. `Float.to_string`
and `midnite run` show negative floating zero as `-0.0`.

### Reading a number

Source literals and numbers in text have different rules. The [number
readers](library/String.md) read the whole text and return an `Option`.
None skips whitespace or accepts `_`, `"Infinity"` or `"NaN"`.

- `String.to_int` reads decimal integers exactly, including a leading `-`
  if present.
- `String.to_rational` also accepts a decimal point with digits on both
  sides, an exponent (`"1e3"`, `"1.2E-3"`) or a ratio of integers (`"-2/4"`).
  A zero denominator gives `None`. So does an exponent below −10,000 or
  above 10,000, unless the number is zero. This limit doesn't count digits
  written out: reading `Rational.to_string(x)` gives `Some(x)` even for a
  decimal with more than 10,000 places.
- `String.to_float` accepts the same decimal and exponent spellings without
  that exponent limit. It doesn't read ratios. Infinite results give `None`.
  A very small number can round to zero.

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
`None`s. `List.sort` puts elements in ascending order and `List.sort_by`
sorts by a key computed once per element, from first to last. Both keep
input order on ties and put any `NaN`s last. `List.minimum` and `List.maximum`
use that order without sorting. They keep the first of any ties and give
`None` for an empty list. For distinct elements, use a [set](#sets-and-maps).

`List.sum` and `List.product` work from left to right in the element type,
starting at zero and one respectively. `List.average` takes a list of
`Int`s or `Rational`s and gives an `Option<Rational>`. For a `Float` result
or a list of `Float`s, use `Float.average`. It adds in the element type
before dividing, so with exact inputs only the final quotient rounds.
Both averages give `None` for an empty list.

## Operators

Loosest binding first. Operators on a row bind equally and group from the
left unless noted.

| Operators | Meaning |
|---|---|
| `or` | At least one operand is `True` |
| `and` | Both operands are `True` |
| `not` | Prefix; `not a == b` means `not (a == b)` |
| `==` `/=` `<` `<=` `>` `>=` | Comparisons; can't be chained |
| `\|>` | Pipe a value into a call |
| `::` `++` | Prepend, append lists; group right together |
| `<>` | Join strings; groups right |
| `+` `-` | Add, subtract |
| `*` `/` `/.` `div` `mod` | Multiply, divide, take a remainder |
| `-` | Prefix negation |
| `^` | Power; groups right |
| `f(…)` `value.field` | Call, read a field |

`if`, `let` and `fn` extend as far right as possible. `if c then x else y + 1`
adds only in the `else` branch. `match` and `handle` stop at `end`.

### Arithmetic

Negation `-x`, addition, subtraction and multiplication keep the type of
their operands. Both sides of `+`, `-` and `*` must have the same numeric
type. [`Numeric.abs`](library/Numeric.md) gives the magnitude in that
same type. For division, choose the result you want:

| Expression | Operands | Result |
|---|---|---|
| `7 div 2` | Two `Int`s | `3` (`Int`, rounded down) |
| `7 mod 2` | Two `Int`s | `1` (`Int`, remainder) |
| `7 / 2` | Each an `Int` or `Rational` | `3.5` (`Rational`, exact) |
| `1 /. 3` | Any two numbers | `0.3333333333333333` (`Float`, approximate) |

A nonzero `mod` has the divisor's sign: `-7 div 2` is `-4` and `-7 mod 2`
is `1`. For any nonzero `b`, `a == b * (a div b) + a mod b`.
[`Int`](library/Int.md) also provides `even?`, `odd?`, `gcd` and `lcm`.

The operands of `/` and `/.` can be different types. For `price : Rational`
and `count : Int`, `price / count` needs no conversion. The divisor of `/`,
`div` or `mod` must be nonzero. A `Float` result annotation can't turn
`/` into `/.`. Even two `Float`s divide with `/.`, never `/`.

`/.` rounds the quotient **once** to binary64, nearest with ties to even.
It uses the actual value of each operand, including the stored binary value
of a `Float`. For example, `(10 ^ 400) /. (10 ^ 400)` is `1.0`. Converting
both operands to `Float` first would give two infinities and a `NaN` quotient.
`1 /. 0` gives `Infinity`. For `z : Float = -0`, `1 /. z` gives `-Infinity`;
without that context `-0` is the integer zero.

[`Float`](library/Float.md) provides `sqrt`, `exp`, the natural logarithm
`log` and trigonometric functions in radians. The last digits of a
transcendental function can vary by platform. For an absolute tolerance,
write `Float.close?(Float.sin(Float.pi), 0, ~within = 1.0e-15)`.
Use `Float.finite?`, `Float.infinite?` and `Float.nan?`
to distinguish finite values, infinities and `NaN`.

### Powers

`x ^ n` takes an `Int` exponent and keeps the type of `x`. Powers bind
more tightly than negation: `-2 ^ 2` is `-4`, `(-2) ^ 2` is `4`. An
exponent of zero gives one, even for `0 ^ 0`.

- An `Int` base needs a nonnegative exponent. `2 ^ -1` is a compile error.
- A nonzero `Rational` also allows negative exponents: `2.0 ^ -1` is
  exactly `0.5` and `3.0 ^ -1` is exactly `1/3`.
- A `Float` allows any integer exponent. Even for a very large exponent
  the odd and even cases stay distinct: for `x : Float = -1`,
  `x ^ 9007199254740993` is `-1.0`. For a floating-point exponent use
  [`Float.pow`](library/Float.md), as in `Float.pow(4, ~exponent = 0.5)`.

### Checking divisors and exponents

Midnite checks `/`, `div`, `mod` and `^` **where you write them**, after
inferring the types. It won't choose a different type to make an operation
safe. For example, `fun power(x, n) = x ^ n` is rejected even if you only
call it with `Float`s. The base could be an `Int`, so the exponent must be
nonnegative. For a `Rational`, either a nonnegative exponent or a nonzero
base is enough. `0.0 ^ -1` is rejected.

When failure is an ordinary possibility, use a function that gives an
`Option`. Each gives `None` exactly when its operator has no answer:

| Call | Like | Result |
|---|---|---|
| [`Int.divide(x, y)`](library/Int.md) | `x div y` | `Option<Int>` |
| [`Int.modulo(x, y)`](library/Int.md) | `x mod y` | `Option<Int>` |
| [`Rational.divide(x, y)`](library/Rational.md) | `x / y` | `Option<Rational>` |
| [`Numeric.power(x, n)`](library/Numeric.md) | `x ^ n` | `Option` of the base type |

For example, `Numeric.power(2, -1)` gives `None`, but `Numeric.power(2.0, -1)`
gives `Some(0.5)`. A `Float` base always gives `Some`, even for `NaN` or
infinity.

You can also check the input yourself:

```midnite
fun share(total, count : Int) =
    match count with
    | 0 -> None
    | n -> Some(total / n)
    end


fun gcd(a : Int, b : Int) : Int =
    if b == 0 then
        a
    else
        gcd(b, a mod b)
```

The checker follows comparisons through `if`, `and`, `or`, `not` and
[assertions](#assertions). For example, `count >= 1` establishes that
`count` is positive, and `d /= 0 and n mod d == 0` checks `d` before the
remainder. Where paths meet, only guarantees shared by all of them survive.
Matching zero rules it out in later branches, but arithmetic facts never
excuse a missing pattern.

Midnite tracks signs in exact arithmetic, not ranges. For `x : Int`,
`x * x + 1` is positive, but `x > 1` doesn't tell the checker the sign of
`x - 1`. Bind the difference once and check that name. Aliases share the
same facts, and constants keep their known signs across imports. If `Config`
exposes `rate = 1.08`, you can write `100 / Config.rate`.

The checker doesn't look inside arbitrary predicates or assume two calls
return the same value. If a nonnegative exponent is an internal invariant,
`let assert places >= 0 in 10 ^ places` checks it at run time. Don't assert
away an error the caller should be able to handle.

To validate once and pass the proof to another function, use
[`NonZero.from`](library/NonZero.md). It takes an `Int` or `Rational` and
gives `None` for zero:

```midnite
fun per_person(total : Rational, count : NonZero<Int>) =
    total / count


fun shares(subtotal, tax, people) =
    let
        Some(count) <- NonZero.from(people)
    in
    Some(Pair(per_person(subtotal, count), per_person(tax, count)))
```

Use either kind of `NonZero` on the right of `/`, and `NonZero<Int>` on
the right of `div` and `mod`. The wrapper isn't a number. For other
operations, `NonZero.value(count)` gives back the original number.

### Bitwise

`and`, `or` and `not` work on `Bool`. For integers, `import Bitwise`.
Think of two's complement with as many bits as needed: zeros extend to
the left for nonnegative numbers, ones for negative numbers. A left shift
loses no high bits: `Bitwise.shift_left(1, ~by = 100)` gives `2 ^ 100`.
`Bitwise.shift_right(-3, ~by = 1)` gives `-2`. A negative count reverses
direction: `Bitwise.shift_left(-3, ~by = -1)` also gives `-2`.

For an unsigned word, specify how many low bits to use with `~width`.
A width of zero or less selects no bits. For example:

- `Bitwise.shift_right_logical(-1, ~width = 8, ~by = 1)` gives `127`.
  A negative count shifts left **within** the word. Shifting by the width
  or more in either direction gives zero.
- `Bitwise.rotate_right(1, ~width = 8, ~by = 1)` gives `128`. Rotations
  wrap around; a negative count rotates in the opposite direction.
- `Bitwise.count_ones(-1, ~width = 8)` gives `8`. The other
  [bit counts](library/Bitwise.md) and `hamming_distance` also take a width.

### Comparing

Both operands must fit one common type, just as in a call to
[`same?(x, y)`](#constraints). `==` needs `Eq`; `/=` negates that same
test. Lists compare in element order. A type with public
constructors compares **structurally**: same constructor, then equal fields
in declaration order, stopping at the first difference. Each part uses its
own equality, including [opaque values](#giving-an-opaque-type-equality).
`NaN` is unequal to itself even inside a structural comparison.

Structural equality requires equality on every possible field, not just
those of the values at hand. Functions don't have it, so you can't compare
two `Option<() -> Int>`s, even two `None`s. A type parameter needs equality
only if comparing the fields needs it. In `type Marked<p, a> = Here(a) |
More(Marked<List<p>, a>)`, `a` needs `Eq` but `p` doesn't: no constructor
stores a value of type `p`.

`<`, `<=`, `>` and `>=` need `Comparable`. `Int`, `Rational`, `Float`, `Char`
and `String` have built-in orders. Fractions compare by exact value.
Characters compare by scalar value. Strings compare at the first different
character, with a proper prefix first. This isn't dictionary order:
`"Z" < "a"` is `True`. A declared type can have
[an order of its own](#giving-a-type-an-order).

All four operators give `False` if either `Float` is `NaN`. For the order
used by sorting, maps and sets, `import Order` and write
[`Order.compare(x, y)`](library/Order.md). The result is
`Order.Less`, `Order.Equal` or `Order.Greater`. `NaN`s come last and tie
with one another. `Order.min` and `Order.max` use that same order and keep
the left value on a tie. `Order.clamp(x, ~low, ~high)` keeps `x` inside
those inclusive bounds, giving `None` if `low` comes after `high`.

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
  constructors and forbidden with just one: `type Meters = Meters(Float)`.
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
| `-1`, `0.5`, `True`, `'a'`, `"yes"` | A value equal to the literal. No ranges. |
| `Some(Pair(x, _))` | A `Some` holding a pair; binds the first part |
| `[]`, `[x, y]` | Exactly zero or two elements |
| `x :: y :: rest` | At least two elements; `rest` is the remaining list |
| `"id:" <> id` | A string starting with `id:`; `id` is the remaining string, possibly empty |

A numeric pattern follows the same [literal rules](#numbers) as an
expression and compares with `==` at the subject's type. `1`, `0x1` and
`1.0` match the same `Rational`. For a `Float`, the two zeros match each
other, and different decimal spellings can round to the same value. `NaN`
never matches a number. Always include a catch-all for numbers.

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
steps and the expression after `in`. Similarly `Ok(x) <- read()` passes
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
`fun inc(x : a) : a = x + 1` breaks the promise because `+` needs a number.
Write `fun inc(x : a) : a where a : Numeric = x + 1` or let Midnite infer it.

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
variable can have several constraints, but don't repeat one or state one
that another includes. [Effect bounds](#bounds-on-effect-variables) can
share the clause.

#### Numeric constraints

| Constraint | Types | Needed for |
|---|---|---|
| `Numeric` | `Int`, `Rational`, `Float` | `1`, `+`, `-`, `*`, the base of `^`, either operand of `/.` |
| `Exact` | `Int`, `Rational` | `/` and integers a `Float` can't represent exactly |
| `Fractional` | `Rational`, `Float` | A decimal point, as in `1.0` |

`Exact` and `Fractional` each include `Numeric`. Neither includes the
other. `fun square(x) = x * x` keeps the type of `x` and needs `Numeric`.
`fun halve(x) = x / 2` returns a `Rational` and needs `Exact` on `x`, not
`Fractional`. These constraints are built in: you can't implement them for
your own types. They don't imply `Eq` or `Comparable`. For example, matching
`0` also needs equality:

```midnite
fun zero?(x : a) : Bool where a : Numeric, a : Eq =
    match x with
    | 0 -> True
    | _ -> False
    end


fun half() =
    0.5


values = List.map([], zero?)


main = Pair(half(), Float.round(half(), ~mode = Rounding.NearestEven))
```

`half` has the inferred signature `fun half() : a where a : Fractional`.
Its first call defaults to `Rational`; the second returns a `Float` because
`Float.round` needs one. A numeric type that can't stay generic defaults to
`Int`, or to `Rational` if it needs `Fractional`. This applies even without
any digits: in `values` the input list is a `List<Int>`. The default must
meet **all** the constraints. Midnite doesn't search for another type or
pick a type for an unrelated unknown like the element of `[]`.

Only `Rational` satisfies **both** `Exact` and `Fractional`. For example,
in `fun step(x) = (x + 0.5) / 2`, the decimal point rules out `Int` and `/`
rules out `Float`. The inferred signature keeps both constraints on `x`,
so a generic caller can pass a variable with both promises. Write
`x : Rational` instead if the body needs a concrete `Rational`, for example
to call `Rational.numerator(x)`.

When mutually recursive functions are inferred together, a numeric type
can stay generic only if it appears in every signature in the group. For
example, if only one function takes a depth counter and another starts it
at `0`, the counter defaults to `Int`. A numeric parameter they share can
still be generic.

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
purity, not these laws. Mind the exceptions for `Float`: `NaN` isn't equal
to itself and opposite zeros compare equal despite different reciprocals.
Use a separate predicate for questions like “close enough?”.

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
tie, and ties should be equal, subject to the `Float` exceptions. Distinguish
different values even if a report would sort them together. Use `List.sort_by`
for that report instead. The compiler checks the types, not these laws.

For a value with several parts, compare the next part only if the previous
one gave `Order.Equal`. Use `Order.compare` on parts that might be `NaN`:
testing just `<` and `>` would tie a `NaN` with *every* number.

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
    | Square(Float)
    | Rectangle(Float, Float)


## The area of a shape.
##
## ```
## Geometry.Shape.area(Geometry.Shape.Rectangle(2.0, 3.0)) == 6.0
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


main = S.area(Rectangle(2.0, 3.0))
```

`midnite run report.nite` prints `6.0`. A script can import modules but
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

- `Int`, `Rational`, `Float`, `String`, `Char`, `Bytes`, `List` and `Bool`
  (with `True` and `False`) are built in. All but `Bool` have
  [library modules](library/index.md).
- [`Numeric`](library/Numeric.md) provides `power`.
  [`NonZero<a>`](library/NonZero.md) is an opaque, validated divisor.
  Use [`Rounding`](library/Rounding.md) by its module name, as in
  `Rounding.Mode` and `Rounding.Floor`.
- [`Option<a>`](library/Option.md) gives `Some(value)` or `None`.
  [`Result<value, error>`](library/Result.md) gives `Ok(value)` or `Err(error)`.
- [`Pair<a, b>`](library/Pair.md) holds two values, as in `Pair(3, "three")`.
  There isn't separate tuple syntax. [`Unit`](library/Unit.md) has one value,
  also called `Unit`.

Those modules, types and constructors need no import. Functions still need
the module name unless you explicitly add one, as in `import Float exposing
(round)`. A default module can't be aliased, and an import adding nothing,
such as `import Float`, is an error.

Import all other [library modules](library/index.md) explicitly. For
example, `import Function exposing (identity)` lets you write
`List.filter_map(options, identity)` to keep just the values inside the
`Some`s. All standard module names and `Bool` are reserved as module names
and path prefixes, including `List.Extra`. Only the library can declare
`foreign fun` or `foreign effect`.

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
member order and repeated names. `Json.Decimal` holds the original spelling
of a number, not an arithmetic value. Write compact JSON with `Json.to_string`
or indent it with `Json.pretty(value, ~indent = 2)`.

- `Json.int` and `Json.Decode.int` write and read integers exactly. The
  reader rejects a decimal point or exponent, even in `1.0` and `1e0`.
- `Json.Decode.rational` reads any of those spellings exactly, with the
  [exponent limit of `String.to_rational`](#reading-a-number). `Json.rational(x)`
  gives a number in `Some` if its decimal expansion ends, otherwise `None`.
  For `1 / 3`, choose whether to round or use a different encoding.
- `Json.Decode.float` allows rounding, including to signed zero, but
  rejects overflow. `Json.float` writes a finite `Float` with just enough
  digits to read it back, preserving the sign of zero. It gives `None` for
  infinities and `NaN`.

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
In `Map.from_list` the last pair for a key wins. All `Float` `NaN`s count
as one key for lookup or membership;
[as usual](#comparing), `==` is false for a value containing a `NaN`.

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
- **Return errors as responses.** An invalid or oversized response gets
  a 500 and a diagnostic on standard error. A [runtime failure](#failures-at-run-time)
  such as a failed assertion in a single request instead cancels the other
  requests and stops the whole command after cleanup. It isn't a 500 or an
  `Err` from `serve`.
- **Share state deliberately.** Install a [stateful handler](#handlers-in-jobs)
  around `serve` to share it across requests. Keep each turn short. A lost
  connection or application deadline cancels the job, not a completed change.
  A write finishing doesn't prove the client received the reply.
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
  A runtime failure instead stops the group and ends the program after
  cleanup, even if the failure happened in cleanup.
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
    Shape.area(Shape.Square(3.0))
    |> Test.equal(~expected = 9.0)


fun rectangle() =
    Test.equal(Shape.area(Shape.Rectangle(2.0, 5.0)), ~expected = 10.0)
```

Run `midnite test` from the directory containing `test/`. No manifest or
`main` is needed. Each `*Test.nite` module under `test/` is a suite. List
at least one test in its header. Each value listed directly must be a test:
a pure `fun` taking no arguments and returning a [`Test.Check`](library/Test.md)
of a known type. The runner applies the usual [numeric defaults](#numeric-constraints)
when calling the test. A private function with that shape is an error, to
catch accidentally omitted tests.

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
deep value may show only its outer shape. An integer too long to show in
full can appear with just its sign and last digits. Long failure messages
are shortened too.

Values opaque to the test appear by type, not by constructor. To see
why two durations differ, for instance, compare their public millisecond
counts. Even without opaque types, two values can look alike and still
[compare unequal](#comparing) if they contain `NaN`.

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

Unlike `None` or `Err`, a [failed assertion](#assertions) stops the program.
A handler can't catch it.

The first such failure in [evaluation order](#evaluation-order) stops the
expression, even if its value is unused. For example, in
`let unused = (let assert 1 == 2 in 0) assert False in 42`, the assertion
`1 == 2` fails before `assert False` runs. This rule doesn't order separate
jobs or skip [cleanup](#waiting-and-cancellation).

Floating-point arithmetic itself doesn't trap: `1.0 /. 0.0` is `Infinity`
and `0.0 /. 0.0` is `NaN`. A program can also exhaust memory, the stack or
the backend's maximum size for an `Int`, `Rational`, `String` or `Bytes` value.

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
| `Int` | `bigint`, even for small integers, arguments inside data and callback results |
| `Rational` | Opaque value. Use Midnite functions from the same build to construct, inspect and compare fractions. |
| `Float`, `Char` | `number` (a Unicode scalar number for `Char`) |
| `Bool`, `String` | Boolean, string of whole Unicode characters |
| `Bytes` | Opaque value. Pass it between Midnite functions from the same build; use `Bytes` in Midnite to construct or inspect it. |
| Constructor | Use the exported value or call the constructor with data in declaration order. The tag is `$`, the parts `$0`, `$1`, … |
| List | Linked cells tagged `"::"` ending in `"[]"`, not a JavaScript array |

For `fun next(n : Int) = n + 1`, call `next(41n)` and expect `42n`, not `42`.
A generic function like `fun first(xs) = List.first(xs)` works too. But
`fun same?(x, y) = x == y` needs `Eq`, and JavaScript values don't identify
the right comparison. Even `fun one() = 1` needs `Numeric`; write
`fun one() : Int = 1` to choose the representation. For **any** type
constraint, inferred or written, export a wrapper that settles the
constrained types. For example, write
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
- JavaScript engines limit the size of a `bigint`. A power or a left shift
  can hit that limit even with small inputs. Bound sizes from untrusted
  input before doing the work, including the number of places when rounding
  or formatting. For the [number readers](#reading-a-number), bound the text
  length too: `String.to_rational` limits the exponent, not the number of
  digits in the input.
- JavaScript limits string size in UTF-16 units, about 536 million on
  Node.js 24. Midnite still measures positions in characters. A printed
  `Float` can use JavaScript exponent notation like `1e+21`; in source
  write `1.0e21`.
