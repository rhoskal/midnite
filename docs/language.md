# Midnite language reference

This describes what the compiler implements today. It is the first working
slice of the language: functions over `Int`, `Float` and `Bool`, compiled to
JavaScript. For why things are the way they are, and for what is still
undecided, see [decisions.md](decisions.md).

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
  `xor` `mod`. (`fn` is reserved for anonymous functions, which do not exist
  yet.)

## Types and literals

| Type | Literals | Notes |
|---|---|---|
| `Int` | `42`, `1_000_000` | Underscores may sit between digits. |
| `Float` | `3.14`, `1_000.5` | Needs digits on both sides of the point. No exponent form yet. |
| `Bool` | `True`, `False` | |

There is no conversion between `Int` and `Float` yet, and the two never mix
implicitly.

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
  point, and for now `midnite run` prints it.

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

Functions are not values yet. A function name can only be called.

## Operators

Loosest binding first. Operators on the same row bind equally and group from
the left unless noted.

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
| `*` | `Int` | `Int` | |
| `/` | `Int` | `Float` | `7 / 2` is `3.5` |
| `mod` | `Int` | `Int` | Remainder; the sign follows the left operand |
| `*.` `/.` | `Float` | `Float` | |
| `-` (prefix) | `Int` | `Int` | |
| `-.` (prefix) | `Float` | `Float` | `-1.5` is an error; write `-.1.5` |
| `**` | `Float` | `Float` | Groups from the right; `-.a ** b` means `-.(a ** b)` |
| call `f(…)` | | | Binds tightest |

`if` and `let` extend as far to the right as they can, so
`if c then 1 else 2 + 3` adds inside the `else` branch.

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
| `a mod b` | `$mod(a, b)`, a helper that throws on zero |
| A name JavaScript reserves, such as `class` | `class$`, still exported as `class` |

Limits that come from the JavaScript backend, not from the language:

- An `Int` is exact only up to 2^53 - 1. A larger integer literal is a compile
  error; arithmetic that grows past it silently loses precision.
- Deep recursion can overflow the JavaScript stack. There is no tail-call
  optimisation yet.

Failures at run time: `mod` by zero stops the program with an error. Dividing
by zero with `/` or `/.` does not; it gives `Infinity` or `NaN`, as floats do.

## Not in the language yet

Anonymous functions and functions as values, strings, lists and tuples, type
declarations, `Unit`, pattern matching, generics, named arguments, modules and
visibility, foreign functions, effects, and type inference for function
signatures.
