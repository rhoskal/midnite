# Midnite language reference

This describes what the compiler implements today: named and anonymous
functions over `Int`, `Float` and `Bool`, compiled to JavaScript. Features
that are designed but not built yet, such as lists and strings, are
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
  `xor` `div` `mod`.

## Types and literals

| Type | Literals | Notes |
|---|---|---|
| `Int` | `42`, `1_000_000`, `-7` | Underscores may sit between digits. |
| `Float` | `3.14`, `1_000.5`, `-1.5` | Needs digits on both sides of the point. No exponent form yet. |
| `Bool` | `True`, `False` | |

`Int` and `Float` never mix implicitly. The
[built-in functions](#built-in-functions) convert between them.

A function has a [function type](#function-types), such as `(Int) -> Int`.

## Declarations

A file is a list of declarations. They need no separators, and they can refer
to each other in any order.

```
fun name(param : Type, other : Type) : Type = expression

name = expression
name : Type = expression
```

- Every parameter of a `fun` needs a type, and every `fun` needs a return
  type.
- A value's type annotation is optional; without one, the value has the type
  of its expression.
- Functions can be recursive and mutually recursive.
- A value cannot be defined in terms of itself: not directly, not through a
  function its definition uses, and not inside an `fn`. A function counts as
  used wherever it is mentioned, even if it is only passed along and never
  called.
- A function with a name is a `fun`. A value whose whole definition is an
  [`fn`](#anonymous-functions) is an error.
- Every file must define a value named `main`. It is the program's entry
  point, and it cannot be a function. For now `midnite run` prints it: an
  `Int` as digits, a `Float` always with a decimal point, a `Bool` as `True`
  or `False`.

## Expressions

| Form | Example |
|---|---|
| Literal | `42`, `3.14`, `True` |
| Name | `total` |
| Function call | `add(1, 2)`, `one()`, `adder(3)(10)` |
| Operator | `a + b`, `not ready`, `-n` |
| Parentheses | `(a + b) * c` |
| Conditional | `if n < 0 then 0 else n` |
| Local declarations | `let a = 1 b = a + 1 in a + b` |
| Anonymous function | `fn (x) -> x * 2` |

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

## Functions as values

A function is a value like any other. A `fun`, a
[built-in function](#built-in-functions) or an `fn` can be passed as an
argument, returned from a function and bound to a name. Anything whose type is
a function type can be called, so the function that `adder(3)` returns can be
called at once: `adder(3)(10)`.

```
fun twice(f : (Int) -> Int, x : Int) : Int =
  f(f(x))

fun adder(n : Int) : (Int) -> Int =
  fn (x) -> x + n

fun square(n : Int) : Int =
  n * n

main : Int =
  twice(adder(3), 10) + twice(square, 2) + twice(fn (x) -> x * 2, 5)
```

`midnite run` prints `52`.

Two things a function cannot do: be compared with `==` or `/=`, which is a
compile error, and be `main`.

### Function types

A function type lists the parameter types in parentheses, then `->` and the
result type: `(Int) -> Int`, `(Int, Float) -> Bool`, `() -> Int`. It mirrors a
call. Nothing is curried, so `(Int, Int) -> Int` takes two arguments at once;
it is not a function that returns a function.

- `->` groups to the right: `(Int) -> (Int) -> Int` takes an `Int` and
  returns a function.
- A function that takes a function lists it among its parameters:
  `((Int) -> Int, Int) -> Int` is the type of `twice`.
- Parentheses in a type are only for parameters, so `->` always follows them.
  `(Int)` and `(Int, Float)` are not types on their own.
- Two function types are the same when their parameter types and their result
  types are the same.

### Anonymous functions

`fn` is the anonymous counterpart of `fun`:

```
fn (x) -> x * 2
fn (a : Int, b : Int) -> a + b
fn () -> 42
```

- Parameters sit in parentheses, as in a `fun`, and each may carry a type
  annotation.
- A parameter without an annotation takes its type from where the `fn` is
  written, when that place already states a function type: the parameter the
  `fn` is passed to, the return type of the `fun` it is the result of, or the
  annotation of the value it defines. That type reaches an `fn` through the
  branches of an `if`, the body of a `let` and the body of an enclosing `fn`,
  and through nothing else. It does not come from how the body uses the
  parameter, from the other branch of an `if`, or from how the function is
  used later. Where nothing states the type, the parameter needs its
  annotation:

  ```
  twice(fn (x) -> x * 2, 5)      # `twice` takes an `(Int) -> Int`, so `x` is an `Int`
  (fn (x : Int) -> x * 2)(5)     # nothing here says what `x` is, so it is written out
  ```

- A parameter that is annotated has to agree with the type stated there.
- There is no return type annotation; the body decides the type. To state the
  type, write a `fun`.
- The body extends as far to the right as it can, like `if` and `let`. Calling
  an `fn` on the spot therefore needs parentheses around it:
  `(fn (x : Int) -> x + 1)(5)`. Without them, `fn (x) -> x(5)` calls `x`.
- The body can use every name in scope where the `fn` is written.
- The parameters follow the [no-shadowing rule](#expressions) like every other
  name: `fn (x) -> …` is an error where an `x` is already in scope.
- `fun` is the way to define anything with a name:
  `fun double(x : Int) : Int = x * 2`. A value whose whole definition is an
  `fn`, as in `double = fn (x : Int) -> x * 2`, is an error at the top level
  and in a `let` block. A value can still hold a function that comes from
  somewhere else, as in `add_three = adder(3)`.
- The arrow is `->`. The branches of pattern matching are expected to use
  the same one.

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
| `==` `/=` | any two of the same type, except functions | `Bool` | Cannot be chained |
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

`if`, `let` and `fn` extend as far to the right as they can, so
`if c then 1 else 2 + 3` adds inside the `else` branch.

Spellings from other languages are reported with the Midnite one: `/`, `//`,
`%`, `**`, `!=`, `&&`, `||`, `=>`, a `\` in front of a function's parameters
and a function type without parentheses, such as `Int -> Int`, are errors that
say what to write instead.

## Built-in functions

These are in scope everywhere. Like any other name in scope, they cannot be
redefined. They are functions like any other, so `round` can be passed where
a `(Float) -> Int` is expected.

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
type        = upper
            | "(" [ type { "," type } ] ")" "->" type ;

expr        = "if" expr "then" expr "else" expr
            | "let" declaration { declaration } "in" expr
            | "fn" "(" [ fn-param { "," fn-param } ] ")" "->" expr
            | prefix-op expr
            | expr binary-op expr
            | expr "(" [ expr { "," expr } ] ")"
            | "(" expr ")"
            | int | float | lower | upper ;
fn-param    = lower [ ":" type ] ;
```

Operator precedence is given by the table above rather than by the grammar.
The `expr` of a `value` cannot be an `fn` on its own, with or without
parentheses around it.

## JavaScript output

| Midnite | JavaScript |
|---|---|
| File | ES module; every top-level declaration is exported |
| `fun f(a, b) = …` | `function f(a, b) { return …; }` |
| Top-level value | `const`, emitted after the functions, in the order the values need each other |
| `let` in a function body | `const` declarations, then `return` |
| `let` inside a larger expression | An arrow function that is called on the spot |
| `fn (x) -> …` | `(x) => …`, with a block for a body when the body holds a `let` |
| A function used as a value | The JavaScript function itself |
| A built-in function used as a value | An arrow function around what a call compiles to, such as `(x) => $round(x)` |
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
  that a `fun` requires today become optional then, and the parameter of an
  `fn` no longer depends on where the `fn` is written for its type.
- **Native code is the real target,** generated by hand rather than through
  LLVM. JavaScript is the stepping stone, and its limits are not the
  language's.

### Named arguments

Only one point is designed: the name of an argument will not be part of a
function's type. A name belongs to the `fun` that declares it and can be used
where that function is called by name. A function that is passed as a value
takes its arguments by position, so `(Int, Int) -> Int` stays the only shape
a function type has. The syntax is [not decided](decisions.md).

### Not designed yet

Strings, tuples, pattern matching, types whose constructors carry data,
modules and visibility, foreign functions, and how numbers are represented.
The early sketches and open questions for some of these are in
[decisions.md](decisions.md).
