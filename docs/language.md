# Midnite language reference

This describes what the compiler implements today: functions over `Int`,
`Float` and `Bool`, compiled to JavaScript. Features that are designed but not
built yet, such as anonymous functions, are
[at the end](#designed-not-implemented-yet). For why things are the way they
are, and for what is still undecided, see [decisions.md](decisions.md).

```
# Line comments start with a hash.

fun square(n : Int) : Int =
  n * n

fun factorial(n : Int) : Int =
  if n <= 1 then 1 else n * factorial(n - 1)

fun sum_of_squares(a : Int, b : Int) : Int =
  let
    a2 = square(a)
    b2 = square(b)
  in
  a2 + b2

main : Int =
  factorial(5) + sum_of_squares(3, 4)
```

`midnite run math.mn` prints `145`. `midnite build math.mn` writes `math.mjs`,
an ES module that exports every top-level declaration.

## Source text

- Source files end in `.mn`.
- Whitespace, including newlines and indentation, is not significant.
- `#` starts a comment that runs to the end of the line.
- Names of values, functions and parameters start with a lowercase letter or
  `_` and continue with letters, digits and `_`. The convention is
  `snake_case`.
- Names of types and constructors start with an uppercase letter.
- Reserved words: `fun` `fn` `let` `in` `if` `then` `else` `and` `or` `not`
  `xor` `div` `mod`. `fn` is reserved for
  [anonymous functions](#anonymous-functions), which are not implemented yet.

## Types and literals

| Type | Literals | Notes |
|---|---|---|
| `Int` | `42`, `1_000_000`, `-7` | Underscores may sit between digits. |
| `Float` | `3.14`, `1_000.5`, `-1.5` | Needs digits on both sides of the point. No exponent form yet. |
| `Bool` | `True`, `False` | |

`Int` and `Float` never mix implicitly. The
[built-in functions](#built-in-functions) convert between them.

## Declarations

A file is a list of declarations. They need no separators, and they can refer
to each other in any order.

```
fun name(param : Type, other : Type) : Type = expression

name = expression
name : Type = expression
```

- Every parameter needs a type, and every function needs a return type.
- A value's type annotation is optional; without one, the value has the type
  of its expression.
- Functions can be recursive and mutually recursive.
- A value cannot be defined in terms of itself, whether directly or through a
  function it calls.
- Every file must define a value named `main`. It is the program's entry
  point, and for now `midnite run` prints it: an `Int` as digits, a `Float`
  always with a decimal point, a `Bool` as `True` or `False`.

## Expressions

| Form | Example |
|---|---|
| Literal | `42`, `3.14`, `True` |
| Name | `total` |
| Function call | `add(1, 2)`, `one()` |
| Operator | `a + b`, `not ready`, `-n` |
| Parentheses | `(a + b) * c` |
| Conditional | `if n < 0 then 0 else n` |
| Local declarations | `let a = 1 b = a + 1 in a + b` |

An `if` always has an `else`, and both branches must have the same type.

A `let … in` block holds one or more declarations, written exactly as they are
at the top level, followed by the expression that uses them. A helper function
inside a block is a `fun`:

```
fun sum_of_squares(a : Int, b : Int) : Int =
  let
    fun square(n : Int) : Int = n * n
    total = square(a) + square(b)
  in
  total
```

Inside a block, each declaration can use the ones above it, and a `fun` can
call itself.

A name cannot be redefined while another definition of it is in scope: no
shadowing of top-level names, parameters or enclosing `let` bindings.

Functions are [not values yet](#functions-as-values). A function name can
only be called.

## Operators

Arithmetic follows one rule: a plain operator takes `Int`s and gives an `Int`,
and the same operator with a dot takes `Float`s and gives a `Float`.

| | `Int` | `Float` |
|---|---|---|
| Add, subtract, multiply | `+` `-` `*` | `+.` `-.` `*.` |
| Divide | `div` | `/.` |
| Remainder | `mod` | |
| Power | `^` | `^.` |
| Negate | `-n` | `-.x` |

- **Division.** `div` rounds down: `7 div 2` is `3` and `-7 div 2` is `-4`.
  `mod` is the remainder that goes with it, so its sign follows the right
  operand: `-7 mod 2` is `1`. For any `b` other than zero,
  `(a div b) * b + a mod b == a`. There is no plain `/`.
- **Negative literals.** A `-` written in front of a `Float` literal negates a
  `Float`, so `-1.5` needs no dot. Anything else that is a `Float` is negated
  with `-.`: `-.x`, `-.(a +. b)`.
- **Powers** bind tighter than a minus sign in front of them: `-2 ^ 2` is `-4`
  and `-2.0 ^. 2.0` is `-4.0`. Write `(-2) ^ 2` for `4`. `0 ^ 0` is `1`.

Precedence, loosest binding first. Operators on the same row bind equally and
group from the left unless noted.

| Operators | Operands | Result | Notes |
|---|---|---|---|
| `or` | `Bool` | `Bool` | |
| `xor` | `Bool` | `Bool` | |
| `and` | `Bool` | `Bool` | |
| `not` (prefix) | `Bool` | `Bool` | `not a == b` means `not (a == b)` |
| `==` `/=` | any two of the same type | `Bool` | Cannot be chained |
| `<` `<=` `>` `>=` | two `Int`s or two `Float`s | `Bool` | Cannot be chained |
| `+` `-` | `Int` | `Int` | |
| `+.` `-.` | `Float` | `Float` | |
| `*` `div` `mod` | `Int` | `Int` | |
| `*.` `/.` | `Float` | `Float` | |
| `-` (prefix) | `Int` | `Int` | Negates a `Float` when a `Float` literal follows it |
| `-.` (prefix) | `Float` | `Float` | |
| `^` | `Int` | `Int` | Groups from the right: `2 ^ 3 ^ 2` is `2 ^ 9` |
| `^.` | `Float` | `Float` | Groups from the right |
| call `f(…)` | | | Binds tightest |

`if` and `let` extend as far to the right as they can, so
`if c then 1 else 2 + 3` adds inside the `else` branch.

Operators from other languages are reported with the Midnite spelling: `/`,
`//`, `%`, `**`, `!=`, `&&` and `||` are errors that say what to write instead.

## Built-in functions

These are in scope everywhere. Like any other name in scope, they cannot be
redefined.

| Function | Type | Result |
|---|---|---|
| `to_float(n)` | `(Int) -> Float` | The same number as a `Float` |
| `round(x)` | `(Float) -> Int` | The nearest `Int`; halves go away from zero, so `round(2.5)` is `3` and `round(-2.5)` is `-3` |
| `floor(x)` | `(Float) -> Int` | The nearest `Int` at or below `x`: `floor(-2.5)` is `-3` |
| `ceiling(x)` | `(Float) -> Int` | The nearest `Int` at or above `x`: `ceiling(-2.5)` is `-2` |
| `truncate(x)` | `(Float) -> Int` | `x` without its fraction: `truncate(-2.5)` is `-2` |

```
fun average(a : Int, b : Int) : Float =
  to_float(a + b) /. 2.0
```

## Grammar

```
program     = { declaration } ;
declaration = function | value ;
function    = "fun" lower "(" [ param { "," param } ] ")" ":" type "=" expr ;
param       = lower ":" type ;
value       = lower [ ":" type ] "=" expr ;
type        = upper ;

expr        = "if" expr "then" expr "else" expr
            | "let" declaration { declaration } "in" expr
            | prefix-op expr
            | expr binary-op expr
            | expr "(" [ expr { "," expr } ] ")"
            | "(" expr ")"
            | int | float | lower | upper ;
```

Operator precedence is given by the table above rather than by the grammar.

## JavaScript output

| Midnite | JavaScript |
|---|---|
| File | ES module; every top-level declaration is exported |
| `fun f(a, b) = …` | `function f(a, b) { return …; }` |
| Top-level value | `const`, emitted after the functions, in the order the values need each other |
| `let` in a function body | `const` declarations, then `return` |
| `let` inside a larger expression | An arrow function that is called on the spot |
| `if` | `? :`, or an `if` statement when a branch holds a `let` |
| `Int`, `Float` | JavaScript number |
| `True`, `False` | `true`, `false` |
| `==` `/=` `xor` | `===` `!==` `!==` |
| `and` `or` `not` | `&&` `\|\|` `!` |
| `+.` `-.` `*.` `/.` `^.` | `+` `-` `*` `/` `**` |
| `a div b`, `a mod b`, `a ^ b` | `$div(a, b)`, `$mod(a, b)`, `$pow(a, b)`: helpers that keep the result a whole number and throw where there is no answer |
| `to_float(n)` | `n + 0` |
| `round(x)` | `$round(x)` |
| `floor(x)`, `ceiling(x)`, `truncate(x)` | `$int(Math.floor(x))`, with `Math.ceil` and `Math.trunc` for the others; `$int` throws when the result is not an `Int` |
| A name JavaScript reserves, such as `class` | `class$`, still exported as `class` |

A module only contains the `$` helpers it uses. A `$` cannot appear in a
Midnite name, so they cannot clash with a program's own names.

Limits that come from the JavaScript backend, not from the language:

- An `Int` is exact only up to 2^53 - 1. A larger integer literal is a compile
  error; arithmetic that grows past it silently loses precision, which `^`
  makes easy to reach (`10 ^ 21` prints as `1e+21`).
- Deep recursion can overflow the JavaScript stack. There is no tail-call
  optimisation yet.

## Failures at run time

There is no `Result` type yet, so an operation with no answer stops the
program with a one-line error:

- `div` or `mod` by zero;
- `^` with a negative exponent;
- `round`, `floor`, `ceiling` or `truncate` of a `Float` that is not a number,
  is infinite, or is too large for an `Int`.

`Float` arithmetic never stops the program: `1.0 /. 0.0` is `Infinity` and
`0.0 /. 0.0` is `NaN`.

## Designed, not implemented yet

The compiler rejects everything in this section today. The design is settled
enough to write down, so that new work heads the same way. The points still
open are in [decisions.md](decisions.md).

### Anonymous functions

`fn` is the anonymous counterpart of `fun`:

```
fn (x) -> x * 2
fn (a : Int, b : Int) -> a + b
fn () -> 42
```

- Parameters sit in parentheses, as in a `fun`, and each may carry a type
  annotation.
- There is no return type annotation; the body decides the type. To pin the
  type down, annotate the value the lambda is bound to, or write a `fun`.
- The body can use every name in scope where the `fn` is written.
- `fun` stays the way to define anything with a name:
  `fun double(x : Int) : Int = x * 2`, not `double = fn (x) -> x * 2`.
- The arrow is `->`. The branches of pattern matching are expected to use
  the same one.

### Functions as values

A function, named or anonymous, is a value like any other: it can be passed
as an argument, returned from a function, and bound in a `let` block.

```
fun adder(n : Int) : (Int) -> Int =
  fn (x) -> x + n

fun twice(f : (Int) -> Int, x : Int) : Int =
  f(f(x))

main : Int =
  twice(adder(3), 10)
```

A function type lists the parameter types in parentheses, then `->` and the
result type: `(Int) -> Int`, `(Int, Float) -> Bool`, `() -> Int`. It mirrors a
call. Nothing is curried, so `(Int, Int) -> Int` takes two arguments at once;
it is not a function that returns a function.

### Type declarations and generics

`Bool` is built into the compiler today. It is meant to be an ordinary type,
declared the way any other will be, alongside `Unit`:

```
type Bool = True | False
type Unit = Unit
```

A type that takes parameters applies them in parentheses, like a call, and
type variables are lowercase: `List(a)`, not `List a` and not `'a`.

### Lists and strings

| Operator | Meaning |
|---|---|
| `::` | Put an element in front of a list |
| `++` | Append two lists |
| `<>` | Append two strings |
| `..` | Range |

Membership is a function such as `List.contains(xs, x)`, not an operator.

### Failures, effects and inference

- **Failures are values:** `Result` and `Option` types, not exceptions. Which
  of today's [run-time failures](#failures-at-run-time) turn into a `Result`
  is not decided.
- **The language is pure, with managed side effects as in Elm.** That is why
  `main` is a value and not a function. How effects are described is not
  designed.
- **Full type inference, as in Elm and OCaml, is the goal.** The annotations
  that functions require today become optional then.
- **Native code is the real target,** generated by hand rather than through
  LLVM. JavaScript is the stepping stone, and its limits are not the
  language's.

### Not designed yet

Strings, tuples, pattern matching, types whose constructors carry data,
modules and visibility, named arguments, foreign functions, and how numbers
are represented. The early sketches and open questions for some of these are
in [decisions.md](decisions.md).
