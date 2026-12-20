# Midnite language reference

This describes what the compiler implements today: named and anonymous
functions over `Int`, `Float`, `Bool`, `String`, `Char`, lists and the types
a program declares, with pattern matching, inferred types, generic functions
and constraints on what they are generic in, in one file or in several
[modules](#modules), with a small [standard library](#the-standard-library)
and [doc comments](#doc-comments) on what a file declares, compiled to
JavaScript. The compiler checks [what a call needs](#invocation-requirements)
and compiles operations as functions. [Handlers](#handlers) answer them.
A [command-line program](#command-line-programs) can use the console,
read and write [files with permission](#files-and-permissions),
[run jobs together](#structured-concurrency) and return an exit status.
[`midnite test`](#tests-and-examples) runs named tests and examples in
[doc comments](#doc-comments).
Features that are designed but not built yet, such as a string
that spans lines and
[a doc comment on a constructor](#a-doc-comment-on-a-constructor),
are [at the end](#designed-not-implemented-yet).
For why things are the way they are, and for what is still undecided, see
[decisions.md](decisions.md).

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

`midnite run math.nite` prints `145`. `midnite build math.nite` writes `math.mjs`,
an ES module that exports every top-level declaration.

Every type annotation in this program could be left out: types are
[inferred](#type-inference). `midnite check math.nite` compiles nothing and
prints the type of every declaration, written the way its annotations would
be:

```
fun square(n : Int) : Int
fun factorial(n : Int) : Int
fun sum_of_squares(a : Int, b : Int) : Int
main : Int
```

## Source text

- Source files end in `.nite` and are UTF-8 text. An error message counts a
  column in characters, not in bytes.
- Whitespace, including newlines and indentation, is not significant. A
  [string](#strings) is one token, and it ends on the line it starts on.
- `#` starts a comment that runs to the end of the line.
- `##` and a space start a line of a [doc comment](#doc-comments), which
  belongs to the declaration on the line below it. It is the one comment that
  cannot stand anywhere.
- Names of values, functions and parameters start with a lowercase letter or
  `_` and continue with letters, digits and `_`. The convention is
  `snake_case`.
- The name of a function can end in one `?`, as in `empty?`. It says that the
  function is a [predicate](#predicates): it returns a `Bool`.
- `_` on its own is not a name. It stands for
  [something that is not used](#underscore).
- Names of types, constructors and effect groups start with an uppercase
  letter. A lowercase name where a type is expected is a
  [type variable](#type-variables).
- A name of another [module](#qualified-names) has the module in front of it
  and a dot between the two, as in `Shape.area`.
- Reserved words: `fun` `fn` `let` `in` `if` `then` `else` `and` `or` `not`
  `xor` `div` `mod` `type` `match` `handle` `with` `end` `where` `module`
  `import` `exposing` `as`. A `?` after one does not make it a name.

## Types and literals

| Type | Literals | Notes |
|---|---|---|
| `Int` | `42`, `1_000_000`, `-7`, `0x1F` | Underscores may sit between digits. `0x` starts a number in hexadecimal. |
| `Float` | `3.14`, `1_000.5`, `-1.5`, `1.0e3` | Needs digits on both sides of the point. An exponent can follow them. |
| `Bool` | `True`, `False` | Declared as `type Bool = True \| False` before every program. |
| `String` | `"hello"`, `""`, `"a\nb"` | Text. See [strings](#strings). |
| `Char` | `'a'`, `'\n'`, `'\u{e9}'` | One character. See [characters](#characters). |
| `List<a>` | `[1, 2, 3]`, `[]` | Any number of values of one type. See [lists](#lists). |

`Int` and `Float` never mix implicitly, and neither becomes a `String` by
itself. The functions of [`Int` and `Float`](#int-and-float) convert between
them. A `Char` is neither a `String` nor an `Int`, and its
[functions](#characters) convert it.

An `Int` is written in decimal, or in hexadecimal after `0x`: `0x1F` is `31`.

- **The `x` is lowercase, and the digits are in either case,** as
  [`\u{…}`](#strings) takes them: `0xff` and `0xFF` are both `255`, and
  `0XFF` is an error.
- **Underscores sit between digits there too:** `0xFF_FF`, and neither
  `0x_FF` nor `0xFF_`.
- **It is an `Int` like any other.** It is a [pattern](#patterns) wherever a
  number in decimal is one, the `-` in front of `-0x10` is the
  [minus](#operators) in front of any other number, and it is as large as an
  `Int` can be. There is no `Float` in hexadecimal: `0x1.8` is an error.
- **Only a literal is in hexadecimal.** `midnite run` and `Int.to_string`
  write an `Int` in decimal, and
  [`String.to_int("0x1F")`](#reading-a-number) is `None`. A message of the
  compiler that is about the number and not about how it is written, such
  as the one for a branch that can never be chosen, writes it in decimal
  too.
- **There is no other base.** `0b101` and `0o17`, as other languages write a
  number in binary and in octal, are errors that give the number in decimal
  and in hexadecimal: `5` or `0x5`, and `15` or `0xF`. A zero in front of a
  number in decimal means nothing: `010` is ten.

A `Float` can have an exponent after its digits: `1.0e3` is `1000.0`, and
`2.5e-3` is `0.0025`.

- **The point stays.** It is what tells a `Float` from an `Int` everywhere
  else, so `1e3` is an error that says to write `1.0e3`.
- **An exponent is an `e`, a `-` or nothing, and one digit or more.** There
  is no `E` and no `+`, as no number has a `+` in front of it anywhere else,
  and no underscore after the `e`: `1.0E3`, `1.0e+3` and `1.0e1_0` are
  errors that write the number as the language does. The digits before the
  `e` keep their underscores, as in `1_000.5e3`, and zeros in front of the
  exponent mean nothing: `1.0e03` is `1.0e3`.
- **A literal writes a number that a `Float` holds.** One beyond the largest
  `Float`, such as `1.0e400`, is an error, and so is one that is not zero
  and too small to tell from it, such as `1.0e-400`. That goes for a
  literal without an exponent too. The largest `Float` is
  `1.7976931348623157e308`, and the smallest above zero is `5.0e-324`.
- **A text is read more freely than a literal is written.**
  [`String.to_float`](#reading-a-number) reads `"1e3"` and `"1E+3"`, and
  [`Float.to_string`](#int-and-float) writes a large `Float` as the backend
  does, `"1e+21"` on JavaScript, where the literal is `1.0e21`.

A program declares further types with [`type`](#type-declarations). `Bool` is
one of those in every way but where it is written: `True` and `False` are its
constructors, and a [`match`](#pattern-matching) takes it apart like any other.
There is no other built-in type. `Option`, `Result`, `Pair` and [`Unit`](#unit)
are declared in the [standard library](#the-standard-library), which every
file has.

A function has a [function type](#function-types), such as `(Int) -> Int`.
The type of a [generic function](#generic-functions) has
[type variables](#type-variables) in it, as in `(a) -> a`.

## Declarations

A file is a list of declarations, after its
[header and its imports](#modules) if it has them. They need no separators,
and they can refer to each other in any order.

```
fun name(param, other) = expression
fun name(param : Type, other : Type) : Type = expression
fun name(param, ~named : Type) = expression

name = expression
name : Type = expression

type Name =
  | Constructor(Type)
  | Other
```

The last form declares a type, and has [a section of its own](#type-declarations).
An [`effect`](#invocation-requirements) declares the operations of one group.
A [named test](#named-tests) can go among the declarations but introduces
no name. By convention the tests go at the end of the file.

- Type annotations are optional, each on its own: on any parameter of a
  `fun` with a definition, on its result, and on a value. What is left out
  is [inferred](#type-inference), and what is written has to agree with the
  definition. A written return type also says that the call is pure unless
  a [`uses`](#invocation-requirements) says otherwise.
- Functions can be recursive and mutually recursive.
- A value cannot be defined in terms of itself: not directly, not through a
  function its definition uses, and not inside an `fn`. A function counts as
  used wherever it is mentioned, even if it is only passed along and never
  called.
- A function with a name is a `fun`. A value whose whole definition is an
  [`fn`](#anonymous-functions) is an error.
- A parameter that the body does not use can be written
  [`_`](#underscore): `fun first(x, _) = x`.
- A call gives every parameter of a function an argument, and no parameter
  has a default value: `fun pad(text, ~width = 3)` is an error. Settings that
  most calls leave alone are a [record](#named-data) with a value that holds
  the usual ones, and a call [changes](#fields) what it needs to:
  `Server.start(Server.Config(..Server.defaults, port = 8080))`. An `Option`
  is not a parameter that can be left out: its `None` is written at the call
  like any other argument.
- A file with no header must define a value named `main`, and
  [a module](#main-in-a-module) can. It is the program's entry
  point, and it cannot be a function. `midnite run` runs a
  [command-line program](#command-line-programs) and prints any other value. A
  `main` that is a `String` is what the program has to say, so its text is
  printed as it is. Anything else is printed the way it would be written: an
  `Int` as digits, a `Float` the way
  [`Float.to_string`](#int-and-float) writes it, a list in brackets, and
  a value of a declared type as its constructor and what that carries, as in
  `True`, `Some(Circle(1.0))` or `Point(x = 0.0, y = 0.0)`. A `String` inside
  such a value keeps its
  quotes and escapes, as in `["a", "two\nlines"]`, and a function is printed
  as `<function>`.

### Predicates

A function that answers a question with `True` or `False` is a predicate, and
its name can end in `?`:

```
fun even?(n) = n mod 2 == 0

fun between?(n, low, high) = low <= n and n <= high

main = List.range(1, ~through = 10) |> List.filter(even?)
```

- **The `?` is part of the name.** `even?` and `even` are two names. A call
  is `even?(n)`, the function is passed along as `even?`, and a
  [module](#modules) exposes it and an import lists it under the same name:
  `exposing (even?)`.
- **The `?` states the result,** the way `: Bool` after the parameters does.
  A body of another type is an error, and so is a return type that says
  something else: `fun count?(list) = List.length(list)` does not compile.
  Writing both, `fun even?(n : Int) : Bool`, is fine. The `?` alone does
  not promise [purity](#invocation-requirements).
- **Only a function has such a name.** A `Bool` that has been worked out is
  an answer, not a question, so a value, a parameter and a name in a
  [pattern](#patterns) cannot end in `?`, and neither can a
  [type variable](#type-variables). `ready? = True` is an error that says to
  call it `ready`.
- **One `?`, at the end.** `is?empty` is an error, the second `?` of
  `empty??` is not part of the name, and `_?` is not a name. A reserved word
  stays reserved, so `if?` and `match?` are errors as well.
- **A function that returns a `Bool` does not have to end in `?`.**
  `fun is_even(n) = n mod 2 == 0` compiles. The `?` is the spelling to
  prefer: it fits where `is_` does not, as in `contains?`, `starts_with?` and
  `any?`, and the [standard library](#list-and-string) ends every function
  that returns a `Bool` with it. Asking for it is the work of a linter, which
  is [not built](#not-designed-yet).
- **A `?` means nothing anywhere else.** `a ? b : c` is an error that points
  to `if`, and `Int?` one that points to `Option<Int>`.

### Named arguments

A `~` in front of a parameter gives it a name that a call has to write:

```
fun pad(text : String, ~width : Int, ~fill : String) : String =
  if width <= 0 then text else pad(fill <> text, ~width = width - 1, ~fill)

fun column(text, ~width) =
  let
    fill = "."
  in
  pad(text, ~width, ~fill)

main = [pad("7", ~width = 2, ~fill = "0"), column("total", ~width = 3)]
```

`midnite run` prints `["007", "...total"]`, and `midnite check` prints the
`~` with each signature:

```
fun pad(text : String, ~width : Int, ~fill : String) : String
fun column(text : String, ~width : Int) : String
main : List<String>
```

- **The parameters with a `~` come after the ones without,** so what a
  function works on stays first and unnamed. A `fun` can have them, at the
  top level or in a `let` block, and so can an
  [operation](#invocation-requirements) or a [`foreign fun`](#foreign-functions).
  An [`fn`](#anonymous-functions) cannot: it has no name to be called by.
- **A call gives such an argument by name:** `~width = 3`. The named
  arguments come after the others, every one of them, in the order the
  function declares them. `pad("7", 3, "0")` is an error that says what to
  write, and so are a name that is left out, one that is out of order and one
  that the function does not have.
- **A variable with the name of the parameter needs no `=`:**
  `pad(text, ~width, ~fill)` means `pad(text, ~width = width, ~fill = fill)`.
- **The `~` stands right in front of its name,** where it is declared and
  where it is passed.
- **A name is a check and nothing more.** The arguments of a call are passed
  in the order they are written, which is the order of the declaration.
  Nothing is matched up or moved.
- **The name is not part of the type.** `pad` is a
  `(String, Int, String) -> String`, and `(Int, Int) -> Int` stays the only
  shape a [function type](#function-types) has. A name can be written only
  where a function is called by its own name: a `fun` of the file or of a
  `let` block, an operation, or one of another module, as in
  `Text.pad("7", ~width = 2, ~fill = "0")`. A call on the right of a
  [`|>`](#the-pipe-operator) is such a call, with its first argument on the
  left: `"7" |> pad(~width = 2, ~fill = "0")`. A function that is passed
  along, held in a value or returned from a call takes its arguments by
  position.
- **A parameter without a `~` takes no name.** `column(~text = "total", …)`
  is an error that says to write the value on its own.
- **A use is written the way its declaration is.** A parameter is declared
  `~width : Int` and passed `~width = 3`. The
  [data of a constructor](#named-data) is declared `x : Float` and given
  `x = 0.0`, with no `~` in either place, and a `~` there is an error that
  says so.
- **The [no-shadowing rule](#expressions) holds for a named parameter as for
  any other,** so a file that declares `pad` cannot also have a top-level
  value called `width`. A variable to pass with the `~` alone is a local one,
  or the function is in another module.

Spellings from other languages are errors that say what to write:
`pad("7", width = 2)` and `pad("7", width: 2)` without the `~`, and
`pad("7", ~width:2)` with a colon.

## Expressions

| Form | Example |
|---|---|
| Literal | `42`, `3.14`, `"hello"` |
| List | `[1, 2, 3]`, `[]` |
| Name | `total` |
| Constructor | `True`, `None`, `Circle(1.0)` |
| Function call | `add(1, 2)`, `one()`, `adder(3)(10)` |
| Pipe | `numbers \|> List.length()` |
| Operator | `a + b`, `not ready`, `-n`, `first :: rest` |
| Parentheses | `(a + b) * c` |
| Conditional | `if n < 0 then 0 else n` |
| Local declarations | `let a = 1 b = a + 1 in a + b` |
| Anonymous function | `fn (x) -> x * 2` |
| Match | `match option with \| Some(x) -> x \| None -> 0 end` |
| [Handler](#handlers) | `handle run() with \| now() -> 42 end` |

An `if` always has an `else`, and both branches must have the same type. It
means the same as a [`match`](#pattern-matching) on a `Bool`:
`if c then a else b` is `match c with | True -> a | False -> b end`.

A `let … in` block holds one or more bindings, followed by the expression
that uses them. Values and functions are declared just as they are at the
top level. A helper function inside a block is a `fun`:

```
fun sum_of_squares(a : Int, b : Int) : Int =
  let
    fun square(n : Int) : Int = n * n
    total = square(a) + square(b)
  in
  total
```

Inside a block, each declaration can use the ones above it, and a `fun` can
call itself. Annotations are optional here as everywhere:
`let fun square(n) = n * n in square(a) + square(b)`.

A block is also where a value is [taken apart](#patterns-in-a-let) without a
`match`: `let Pair(low, high) = bounds(numbers) in high - low`. A
[fallible binding](#fallible-bindings) takes just the success:
`let Some(n) <- String.to_int(text) in Some(n + 1)`.

A name cannot be redefined while another definition of it is in scope: no
shadowing of top-level names, parameters, enclosing `let` bindings or the
names that a [pattern](#patterns) introduces.

### Evaluation order

`Pair(read(), read())` calls `read` twice, the call on the left first.
`let n = read() in Pair(n, n)` calls it once. Each time an expression is
reached, each of its parts is worked out once unless skipped. A
[run-time failure](#failures-at-run-time) stops the program there.

- **A call works out the function first, then its arguments from left to
  right, then calls it.** Even an argument for `_` is worked out. A
  [pipe](#the-pipe-operator) has the order of the call it stands for.
- **Constructor arguments and list elements go from left to right.** An
  [update](#fields) works out the old value first, then the new field
  values in the order written.
- **A binary operator other than `|>` works out the left side first,** even
  when it groups from the right: `a() :: b() :: rest()` calls `a`, `b`,
  then `rest`. `and` skips the right side when the left is `False`, and
  `or` skips it when the left is `True`. `xor` needs both.
- **An `if` works out its condition and a `match` its subject,** then only
  the chosen branch.
- **A [handler](#handlers) works out its initial state, if any, then
  installs the handler for its target.** It works out an answer only
  when a call reaches it, after all the arguments of that call.
- **A `let` works out its bindings in order,** then the expression after
  `in`, unless a [fallible binding](#fallible-bindings) fails first.
  Defining a `fun` or making an `fn` does not run its body.

### Underscore

`_` on its own says that something is there and is not used. It can stand
where a parameter is declared and inside a [pattern](#patterns), and nowhere
else:

```
fun first(x, _, _) = x                    # takes three arguments, uses one

fun leaf?(tree) =
  match tree with
  | Leaf -> True
  | _ -> False
  end
```

- It can be repeated, since it is not a name: each `_` is its own unused
  thing, with its own type.
- It has no value, so `_` in an expression is an error, and neither a value
  nor a function can be called `_`.
- A longer name that starts with `_`, such as `_rest`, is an ordinary name.

## Functions as values

A function is a value like any other. A `fun`, an `fn`, a function of the
[standard library](#the-standard-library) or an
[operation](#invocation-requirements) can be passed as an argument, returned
from a function and bound to a name. Anything whose type is a function type
can be called, so the function that `adder(3)` returns can be called at once:
`adder(3)(10)`.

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

A function type lists the parameter types in parentheses, what the call
[needs](#invocation-requirements) if anything, then `->` and the result type:
`(Int) -> Int`, `(Int, Float) -> Bool`, `() uses Time -> Int`. It mirrors a
call. Nothing is curried, so `(Int, Int) -> Int` takes two arguments at once;
it is not a function that returns a function.

- `->` groups to the right: `(Int) -> (Int) -> Int` takes an `Int` and
  returns a function.
- A function that takes a function lists it among its parameters:
  `((Int) -> Int, Int) -> Int` is the type of `twice`.
- Parentheses in a type are only for parameters, so an arrow always follows
  them, with or without a `uses` before it. `(Int)` and `(Int, Float)` are
  not types on their own.
- Two function types are the same when their parameter types, invocation
  requirements and result types are the same. A function can be passed
  where one that needs more is allowed.

### Anonymous functions

`fn` is the anonymous counterpart of `fun`:

```
fn (x) -> x * 2
fn (a : Int, b : Int) -> a + b
fn () -> 42
```

- Parameters sit in parentheses, as in a `fun`, and each may carry a type
  annotation.
- A parameter without an annotation is [inferred](#type-inference) like any
  other type: from the body, from where the `fn` is passed, or from how the
  function is used later in the same declaration.

  ```
  twice(fn (x) -> x * 2, 5)      # `*` takes Ints, so `x` is an `Int`
  (fn (x) -> x)(True)            # called with a `Bool`, so `x` is a `Bool`
  ```

- A parameter that is annotated has to agree with how the `fn` is used.
- There is no return type annotation; the body decides the type. To state the
  type, write a `fun`.
- The body extends as far to the right as it can, like `if` and `let`. Calling
  an `fn` on the spot therefore needs parentheses around it:
  `(fn (x) -> x + 1)(5)`. Without them, `fn (x) -> x(5)` calls `x`.
- The body can use every name in scope where the `fn` is written.
- The parameters follow the [no-shadowing rule](#expressions) like every other
  name: `fn (x) -> …` is an error where an `x` is already in scope.
- `fun` is the way to define anything with a name: `fun double(x) = x * 2`. A
  value whose whole definition is an `fn`, as in `double = fn (x) -> x * 2`,
  is an error at the top level and in a `let` block. A value can still hold a function that comes from
  somewhere else, as in `add_three = adder(3)`.
- A parameter that is not used can be written [`_`](#underscore).
- The arrow is `->`, the same one the branches of a
  [`match`](#pattern-matching) use.

## Type inference

The compiler works out every type that is not written, from how things are
used:

```
fun double(x) = x * 2                  # (Int) -> Int: `*` takes Ints
fun average(a, b) = (a +. b) /. 2.0    # (Float, Float) -> Float
fun zero?(n) = n == 0                  # (Int) -> Bool: `0` is an Int
fun scale(x : Float, factor) = x *. factor
```

- The type of a declaration comes from its own definition and from the types
  of what it mentions. It never comes from the places that use it: how a
  function is called does not change its type.
- Inside a declaration, types are settled in reading order. When two uses of a
  name disagree, the later one is reported, with the type the earlier one
  gave. A [comparison](#comparing) and the read of a [field](#fields) wait
  for the end of the declaration to learn the type of what they work on.
- No type contains itself, so a function cannot be passed to itself or return
  itself: `fun f(x) = x(x)` is an error. Neither can a value be one of its own
  parts: `Some(x) == x` is an error, because `x` would be an `Option` of
  itself. A [type that refers to itself](#type-declarations) is how a value
  holds smaller values of its own kind.

### Generic functions

A `fun` is generic in whatever its definition leaves open: it works for every
type that could go there.

```
fun identity(x) = x

fun compose(f, g) = fn (x) -> f(g(x))

fun twice(f, x) = f(f(x))

fun apply(f : (a) -> b, x : a) : b = f(x)

main : Int =
  twice(compose(fn (x) -> x + 1, fn (x) -> x * 2), 5)
  + (if identity(True) then identity(1) else 0)
  + Float.round(apply(Int.to_float, 2))
```

`midnite run` prints `26`, and `midnite check` shows what was inferred:

```
fun identity(x : a) : a
fun compose(f : (a) uses e -> b, g : (c) uses e -> a) : (c) uses e -> b
fun twice(f : (a) uses e -> a, x : a) uses e : a
fun apply(f : (a) -> b, x : a) : b
main : Int
```

As a value, `identity` is an `(a) -> a` and `twice` is an
`((a) uses e -> a, a) uses e -> a`. The `e` stands for
[whatever `f` needs](#invocation-requirements). The written signature of
`apply` takes only a pure function.

- Each use of a generic function picks its own types, so `identity(True)` and
  `identity(1)` sit side by side.
- **Only a `fun` and a [constructor](#constructors) are generic.** A `fun` is,
  at the top level or in a `let` block. A local `fun` is generic in what is
  its own, not in the types of the function around it.
- **A value has one type.** `inc_twice = compose(inc, inc)` is an
  `(Int) -> Int` when `inc` is. The definition of a top-level value has to
  settle its whole type: `keep = identity` is an error, because nothing says
  which type `keep` works on. Annotate it, as in
  `keep : (Int) -> Int = identity`, or declare a `fun`. A value in a `let`
  block can leave part of its type to the rest of the declaration it is in,
  but it still has one type there: after `let id = identity in id(1)`, `id` is
  an `(Int) -> Int`.
- **A parameter has one type inside its function.**
  `fun both(f) = if f(True) then f(1) else 0` is an error, whatever is passed
  as `f`.
- **Functions that call each other** get their types together and are generic
  only afterwards: among themselves, each has one type. A function whose
  signature states the type of every parameter and the result is the
  exception. Its signature is its type everywhere, its own definition
  included. For a [predicate](#predicates), the `?` states the ordinary
  result type, so the function can call itself at different types. Without
  a `uses` or a written return type its invocation requirements are still
  inferred with the rest of the group.

### Type variables

A lowercase name in a type is a type variable. It stands for any type, and
the same name stands for the same type throughout a signature:
`fun apply(f : (a) -> b, x : a) : b` takes a function and something that
function accepts, and returns what the function returns.

- Any lowercase name will do: `a`, `b`, `elem`. It cannot start with `_`, and
  it cannot spell a type in lowercase: `x : int` is an error that points to
  `Int`.
- Types and values have separate names, so `fun f(a : a) : a = a` is fine.
- **A type variable is a promise** that the function works whatever type is
  put in its place. `fun f(x : a) : a = x + 1` is an error: `+` needs an
  `Int`, and `a` could be anything. Two different variables are two types that
  need not be the same, so `fun f(x : a, y : b) : a = y` is an error too.
- **Only the signature of a `fun` introduces a type variable.** It stays in
  scope through the body, where the same name means the same type: in an
  annotation on a local value, on a parameter of an `fn`, or in the signature
  of a local `fun`. A local `fun` can also introduce variables of its own.
- The parameters of a [`type`](#type-declarations) are type variables as well,
  in scope in that declaration and nowhere else.
- A type variable that is not in scope is an error in the annotation of a
  value or of an `fn` parameter, such as `keep : (a) -> a = identity`.
- An error message calls the types that nothing names `a`, `b`, `c` and so
  on.

### Constraints

A function can compare values of a type that it leaves open. What it needs of
that type is a constraint on a type variable, written in a `where` clause
after the signature:

```
fun max(a : t, b : t) : t where t : Comparable =
  if a > b then a else b

fun same?(x : a, y : a) : Bool where a : Eq =
  x == y

main = max(1, 2) + Float.round(max(0.5, 1.5))    # 4
```

- **There are two constraints on types,** and both are built in. `Eq` holds for every
  type that [`==` works on](#comparing), which is every type that holds no
  function. `Comparable` holds for `Int`, `Float`, `Char` and `String`, the
  types that `<` works on, and a `Comparable` type is `Eq` as well. Declared
  types get no order, and neither do lists.
- **A `where` clause** comes after the parameters, any `uses` and any
  return type, and before the `=`. It lists one constraint for each type
  variable that needs one, separated by commas:
  `where a : Eq, b : Comparable`. A type variable takes one constraint, and
  it has to be a variable that this signature introduces: a local `fun`
  cannot add a constraint to a type variable of the function around it.
  The same clause can give [bounds on what a callback needs](#bounds-on-effect-variables):
  `where a : Eq, e fits (Time)`.
- **A type variable that is written states its constraint.** It is a promise
  to the callers, and what the type can do is part of the promise:
  `fun same?(x : a, y : a) : Bool = x == y` is an error until it says
  `where a : Eq`. A constraint that the body does not need is allowed, and it
  binds the callers all the same, the way an annotation can make a type
  narrower than the body requires.
- **What is not written is inferred, constraint included.**
  `fun max(a, b) = if a > b then a else b` works for anything that has an
  order, and `midnite check` prints
  `fun max(a : a, b : a) : a where a : Comparable`. A constraint travels with
  the type: a function that hands its parameter to `max` has the constraint
  too.
- **Each use has to meet the constraint.** `max(True, False)` is an error at
  the first argument, and so is `same?(Float.round, Float.round)`. Inside a
  function, a
  type variable meets a constraint only if its own signature states it.
- **A comparison of a type that is known adds no constraint.**
  `fun zero?(n) = n == 0` is an `(Int) -> Bool`.
- **A comparison constrains a type variable in the type of a `fun`,** so
  that each use says what the variable stands for. Nothing else is generic,
  so where a comparison is left open and no function is generic in it,
  nothing would ever say what is compared, and that is an error.
  `main = None == None` does not say what the `Option` holds, and neither do
  `same(None, None)` and `fun f() = same(None, None)`. An annotation on a
  value settles it, as in `empty : Option<Int> = None`, and so does a
  `match`, which needs to know none of this.

## Invocation requirements

An `effect` names a group of operations. The declaration says what each
operation takes and what it gives, not how it gets the answer:

```
effect Time =
  fun now() : Int
end

fun snapshot() =
  let n = now() in
  fn (deadline) -> deadline <= n

fun live() = fn (deadline) -> deadline <= now()

main = [now]
```

`midnite check` prints the group and these signatures:

```
fun snapshot() uses Time : (Int) -> Bool
fun live() : (Int) uses Time -> Bool
main : List<() uses Time -> Int>
```

`snapshot()` needs a clock **now**. Its answer needs none. `live()` makes
its function without a clock, and every call of that function needs one.
`main` stores an operation without calling it. `main = [now()]` is an
error: **computing any top-level value must be pure**, including an unused
value of an imported module.

- **The group is declared at the top level.** It has a name distinct from
  the types and other groups in scope, and one or more operations. Each
  operation is a function of the file, with the usual rules for names,
  [predicates](#predicates), [named arguments](#named-arguments) and
  [pipes](#the-pipe-operator). No body, no `where`, and no `uses` on the
  operation itself: calling it needs its group. Each parameter and the
  result have a fixed type, with no type or effect variables. They can
  themselves hold functions. The library can also name a requirement
  supplied by the runtime, [without operations](#foreign-functions).
- **`uses` describes one call.** It follows the parameters, before the
  result. A `fun` with neither `uses` nor a written result gets its
  requirements from its definition, as an `fn` always does. Annotating a
  parameter alone does not promise purity. A written result with no `uses`
  does, and so does each arrow without `uses` in a function type.
- **An annotation says at most what can be needed.** A definition may need
  less, but callers must still allow what it says. A pure function fits
  where `() uses Time -> Int` is expected. `now` does not fit where
  `() -> Int` is expected. For a function taking a function the direction
  reverses: one that insists on a pure argument cannot stand in for one
  that promises to take `now`. This also works for lists, pairs and other
  data types whose declarations hold no functions. In a type declared to
  hold a function, requirements in its type arguments must agree both ways:
  `type Consumer<a> = Consumer((a) -> Int)` can *take* an `a`, not give one.
- **A call counts what it takes to compute the function and each argument,
  and then to call the function.** In a `let`, that includes the right sides
  of `=` on values and of `<-`, not the bodies of local functions that are
  only being defined. Both branches of an `if` count, and every branch of
  a `match`. Requirements say neither how often an operation runs nor in
  [what order](#evaluation-order). The compiler does not try to prove that
  an operation never runs. Calling `List.map([], live())` still needs `Time`.

A function can pass on the requirements of a callback without naming a
single group. Here are three signatures:

```
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
fun both(x : () uses e -> a, y : () uses e -> b) uses e : Pair<a, b>
fun stage(x : () uses e -> a, y : () uses h -> b) uses e : Pair<a, () uses e, h -> b>
```

- **A lowercase name in `uses` is an effect variable.** Like a
  [type variable](#type-variables), it is introduced by a `fun` signature
  and stays in scope in the body. The definition works for every set of
  groups that it could stand for, including the empty set. Each use of the
  function gets a fresh choice. This is how the functions of `List`,
  `Option` and `Result` that apply a callback work, including when they
  are passed along as values.
- **A shared `e` does not ask for the same effects.** Both callbacks of
  `both` have to fit, so the call needs their union. In `stage` only `x`
  runs now; the function that comes back can call both. Several variables
  can contribute to one result, as in `uses e, h`. A callback allowance
  such as `uses Time, e` can have one variable: what `Time` does not cover
  must fit `e`. With two, nothing would say which should take it. A local
  function can use several together there if **all** come from enclosing
  signatures: they are already fixed for that call.
- **A value still has one type.** With `fun invoke(step) = step(1) + 1`,
  the definition `go = invoke` at the top level is an error. Even though
  all the numbers are `Int`s, nothing says what `go` allows its callback
  to need. Write `go : ((Int) -> Int) -> Int = invoke` for a pure one,
  or `fun go(step) = invoke(step)` to stay generic.

Groups belong to their [modules](#what-a-module-exposes). With
`module Clock exposing (Time(..))` above the declaration of `Time`, another
file can write:

```
import Clock as C

fun live() : () uses C.Time -> Int = C.now
```

The `C.Time` here is the same group another file calls `Clock.Time` after
`import Clock`. A `Time` declared by another module is a different group,
even if its only operation is also `fun now() : Int`.

`midnite run` prints `[<function>]` for the `main` above. A
[handler](#handlers) says how to answer a call. Only when it runs a
[command-line program](#command-line-programs) does `midnite run` itself
supply any answers.

### Bounds on effect variables

**`where e fits (Time)` says that everything `e` needs must fit what the
parentheses allow.** Here `step` can need a clock and nothing else:

```
fun twice(step : () uses e -> Int) uses e : Int where e fits (Time) =
  step() + step()
```

`twice(now)` needs `Time`, but `twice(fn () -> 1)` is pure. Writing
`uses Time` in place of both `uses e` would ask for a clock at both calls.
And `twice` cannot call `now` on its own: its promise must hold even when
`e` is empty.

What goes in the parentheses can include another variable. Here a
[handler](#handlers) answers `now()` during the call of `step`. `split`
returns both the result of `step()` and `step` itself:

```
fun split(step) =
  handle Pair(step(), step) with
  | now() -> 0
  end
```

`midnite check` infers:

```
fun split(step : () uses e -> a) uses rest : Pair<a, () uses e -> a>
  where e fits (Time, rest)
```

Whatever `Time` does not cover has to fit `rest`. So `split(now)` is pure,
but calling the function it returns needs a clock. If `step` needs both
`Time` and `Dice`, `split` needs `Dice` now and its answer needs both.

One callback can also have to fit what another function accepts:

```
type Adapter<a> = Adapter(wrap : (a) -> a)

fun preview(adapter : Adapter<() uses allowed -> a>, job : () uses needs -> a)
  uses needs : Pair<a, () uses allowed -> a>
  where needs fits (allowed) =
  Pair(job(), adapter.wrap(job))
```

With an `Adapter<() uses Time -> Int>`, a pure job makes `preview` pure.
The wrapped job can still need `Time`. A job that needs `Dice` does not fit
that adapter.

- **A bound introduces no names.** The variable before `fits` comes from a
  `uses` in this signature. A local `fun` cannot restrict a variable of the
  function around it, but it can use one in the parentheses.
- **The allowance lists groups and at most one effect variable.** Groups
  follow the same [import rules](#imports) as in `uses`. `e fits ()` allows
  nothing. `e fits (Time, rest)` does not forbid `Time` in `rest`.
- **All the bounds have to hold.** Separate them by commas, as in
  `where e fits (Time, Log), e fits (Time, rest)`. An allowance cannot
  list a name twice, and the same bound cannot be stated twice.
- **The definition must work for every choice that fits.** Each use of the
  function needs only the smallest choice that works there. Both `check`
  and `docs` give the bounds, whether written or inferred. Most functions
  that take a callback, including those of the standard library, need only
  `uses`.

## Handlers

A `handle` answers operations while one expression is being worked out.
Without [state](#handler-state) it gives the value of that expression.
A reusable handler is an ordinary function:

```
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

`midnite check` gives:

```
fun fixed(instant : Int, job : () uses Time, e -> a) uses e : a
fun shifted(offset : Int, job : () uses Time, e -> a) uses Time, e : a
main : Int
```

`midnite run` prints `42`. Here is why:

- **The nearest handler of a group answers.** In `main`, the call of
  `now` in `job()` reaches `shifted`. Its branch calls `now` again. This
  call reaches `fixed`: **the answers run outside the whole answering
  handler**, with the handlers that surrounded it. This is how to pass a
  call on. Even a different group answered by the same handler, or by one
  inside it, is not in place for the answer.
- **Answer every operation of each selected group exactly once.** Name
  at least one operation. Each name is the one the `effect` declares,
  with the [usual rules for imports](#imports), not another name holding
  the operation as a value. A group can be unused. Groups with no branch
  pass through. There is no catch-all.
- **Bind the arguments in declaration order.** For an operation declared
  `fun after?(instant : Int, ~limit : Int) : Bool`, write a branch such as
  `| after?(n, bound) -> n > bound`. Each parameter is a new name in that
  branch alone or `_`. No patterns, annotations or `~` here. A call still
  takes the `~`, even in `| after?(n, bound) -> after?(n, ~limit = bound)`.
- **The caller gets the result type of its operation.** It need not have
  the type of the handled expression or of the other answers. A branch
  supplies one answer and the caller continues with it.
- **Only the calls made while working out the expression are handled.**
  The requirements of that expression, less the selected groups, and the
  requirements of every answer are what the `handle` needs. So
  `fixed(40, now)` and `fixed(40, fn () -> 1)` are pure. `shifted(2, now)`
  still needs `Time`, as does `shifted(2, fn () -> 1)`: even an answer that
  is never used counts.

A function can outlive a handler. It keeps the **values** in scope when
it was made and uses the **handlers** in place when it is called:

```
fun watch() =
  let original = now() in
  fn () -> now() /= original
```

`fixed(7, watch)` handles the first `now()` only. The returned function
has type `() uses Time -> Bool`. Likewise, `handle now with | now() -> 7 end`
returns `now` itself, not a function that always gives `7`. To keep an
interpretation, put the `handle` inside the returned function instead.
See [bounds on effect variables](#bounds-on-effect-variables) for a
callback used both now and later.

### Handler state

To let each call see what the previous one did, give the handler one
initial value after `with`:

```
effect Counter =
  fun take() : Int
end

fun counting(start, job) =
  handle job() with n = start
  | take() -> Pair(n, n + 1)
  end

main = counting(7, fn () -> [take(), take(), take()])
```

`midnite run` prints `Pair([7, 8, 9], 10)`. `midnite check` gives:

```
fun counting(start : Int, job : () uses Counter, e -> a) uses e : Pair<a, Int>
```

- **The initializer runs once, before the target, in the enclosing
  handlers.** `with n = take()` would take from an outer counter, not
  the one being started. Even `counting(7, fn () -> True)` has a state:
  it gives `Pair(True, 7)`.
- **The name stands for the current state in the answers only.** It is
  a new lowercase name, not `_` or a pattern. All the groups of this
  handler share that state. Another handler has its own, even if it
  answers the same operations.
- **The branch gives [a pair](#pair), `Pair(answer, next_state)`.** The
  first part has the result type of the operation. The second becomes
  the state for the next call. The whole pair is worked out before the
  state changes. The caller gets only `answer` and goes on as usual.
- **The `handle` gives `Pair(result, final_state)`.** `result` is what
  the target gives. Neither `Err` nor `None` undoes a change, even when
  a [fallible binding](#fallible-bindings) skips the rest of a `let`.
- **The initial state and all subsequent states have one type.** As in
  a [fold](#list-and-string), that type can hold a function. It must
  allow what any of the functions stored there can need. Storing one
  does not call it.

The state name is a value, not a reference. An `fn` made in an answer
can keep `n` just as it can keep an argument. It always sees the `n` of
**that call**, not the final state. The same holds for a function passed
on in the state. Any operations it calls still use the handlers in place
when it is called.

For a larger example, the [indexer](../test/cli.t/index/Indexer.nite)
reads and writes files. Its [handlers](../test/cli.t/index/Memory.nite)
store the files in a list, replace a single read with a draft, count
attempted writes or deny them. Its
[in-memory tests](../test/cli.t/index/Example.nite) need no file permissions.

## Structured concurrency

A job is a function. **Calling a function waits for its answer.** While
one job is waiting, for instance for a file, another can run. It takes
an explicit call to start jobs together. With `import File` and
`import Task`, compare:

```
fun in_order() = Pair(File.read("a"), File.read("b"))

fun together() =
  Task.both(fn () -> File.read("a"), fn () -> File.read("b"))
```

`in_order` needs `File.Read`. It finishes the first read before starting
the second. `together` needs `File.Read, Task.Concurrent`. Either read
can finish first. Both functions give the answer for `"a"` on the left.
An `Err` is an answer too. Neither call needs a different kind of function
or gives a different kind of pair. There is no promise of running on two
processors.

### Starting and joining jobs

- **Each call owns the work it starts.** When it returns, every child,
  including the children of that child, has stopped. There is no way
  to start a job and leave it running. Making an `fn` starts nothing.
  In `Task.both(make_job(), other)` the caller evaluates `make_job()`
  before starting either job, by the usual [evaluation order](#evaluation-order).
- [`Task.both(left, right)`](library/Task.md) calls both jobs and returns
  `Pair(left_answer, right_answer)`. Passing the same function twice asks
  for two calls, not one shared answer.
- **`Task.map(list, f, ~limit)` keeps the answers in list order.** It
  starts calls in that order, up to `limit` at once. As one finishes,
  another can start. A limit of one or less takes one at a time. An empty
  list starts none. The limit counts calls of `f`, including cleanup, not
  the jobs that `f` in turn starts. `List.map` is still sequential.
- **`Task.race(left, right)` gives the first answer**, even `None` or
  `Err(problem)`. It cancels the other job and waits for it to stop.
  A job can lose before it starts. Do not depend on which job wins a tie
  at the host. A [runtime failure](#failures-at-run-time) is not an
  answer: it asks the other jobs to stop and ends the program after
  cleanup, even if the failure itself happened during cleanup.
- **`Task.Concurrent` is a requirement, not a permission.** `midnite run`
  supplies it to a command. Only [a simulation](#simulated-time) can
  supply it in a pure computation. Even a race between two pure functions
  needs it. The jobs' own requirements count too, by the ordinary rules
  for [callbacks](#invocation-requirements).

The [indexer](../test/cli.t/index/Indexer.nite) reads up to four sources
at once. A later file can be read even if an earlier one is malformed.
`collect` looks at the answers in order, so the first error is always the
first by file name. No write is started until the whole page is ready.

```
sorted
|> Task.map(row, ~limit = 4)
|> collect(~taken = [])
```

### Handlers in jobs

Each job starts with the handlers in place **at the call that starts it**.
An answer runs with the [answering handler's parent](#handlers), still
in the job that asked. Forwarding changes neither cancellation nor the
host's permissions. A returned function uses its later caller's handlers,
not the handlers of the job that returned it.

Answers can overlap unless the handler has [state](#handler-state).
There is **one turn at a time for the whole stateful handler**, across all
its groups, in order of arrival. An answer sees the state at the start
of its turn. It keeps the turn even while it waits. Its completed pair
changes the state once, including when the answer is an `Err`. An
interrupted answer that has not given a pair makes no change. It does not
undo effects it has already passed on. The final state is taken after all
the target's jobs have stopped.

This can make a slow operation hold up unrelated ones. A stateful handler
that forwards every file read will do the reads one at a time. To give
two jobs independent states put a handler inside each job.

### Waiting and cancellation

`Task.sleep(milliseconds)` needs only `Task.Wait`. It waits without
holding up other jobs. Zero or less asks for no delay. `Task.Wait` is an
ordinary group: a handler can answer `Task.sleep` or forward it.

```
import Console
import Task

fun ask() = Task.timeout(Console.read_line, ~milliseconds = 1500)
```

`ask()` needs `Console.Read, Task.Concurrent, Task.Wait`. Its answer is
`Option<Result<String, Console.Error>>`: `None` if the wait finished first,
`Some(Ok(line))` for a line, `Some(Err(problem))` for an input error.
`Task.timeout` races the caller's `Task.sleep` against the job. With zero
or fewer milliseconds it gives `None` without starting the job.

- **Cancellation is cooperative.** It stops new calls in a traversal,
  reaches all children and takes effect when a job gives up its turn.
  It is not a `Result` or an `Option` that the cancelled job can inspect.
  An outer cancellation stops an inner timeout too; the inner call does
  not give `None` and continue. In a long computation, `Task.yield()`
  gives other jobs a turn and lets cancellation take effect.
- **A timeout is not a bound on when a call returns.** A computation that
  never gives up its turn can hold up the alarm. An operation already
  started may have to finish. Cancelling a write does not undo it.
- **Once `Task.ensure(job, cleanup)` starts `job()`, it calls `cleanup()`
  exactly once**, on an answer, cancellation or a runtime failure. Cleanup
  must give `Unit`. Nested cleanups run from the inside out. Cancellation
  waits for cleanup rather than interrupting it. Cleanup can itself wait
  or set a timeout. Keep it short: it too can prevent the call from returning.
  Nothing guarantees cleanup after forced termination or exhaustion of
  the runtime's resources.

### Simulated time

`Task.simulate(job)` runs a job with a fresh deterministic scheduler and
clock. It is pure. The job may need `Task.Concurrent` and `Task.Wait` but
nothing else. Put any other handlers **inside** the simulation, as in the
[indexer tests](../test/cli.t/index/Example.nite). Returning a function
does not remove requirements from a later call of it.

```
import Task

fun slow() = let Unit = Task.sleep(1000) in 42

main = Task.simulate(fn () -> Task.timeout(slow, ~milliseconds = 5))
```

This gives `None` without waiting five real milliseconds. Ready jobs take
turns in queue order, starting on the left. A yield goes to the back,
as does a sleep of zero or less, without advancing time. Only when no
job is ready does time advance to the next timer. Timers due
together wake in registration order. `Task.timeout` starts its wait first,
so in this example a sleep of exactly five would also time out. A job
that yields forever keeps simulated time from advancing.

## Command-line programs

A `main` that is a program describes what to do. Computing it does not
call the action:

```
import Cli
import Console

fun start() =
  match Console.write_line("Hello, Midnite!") with
  | Ok(Unit) -> Cli.Success
  | Err(_) -> Cli.Failure("Could not write the greeting.")
  end

main = Cli.program(start)
```

`midnite run` writes `Hello, Midnite!` and a newline. `midnite check` gives:

```
fun start() uses Console.Write : Cli.Exit
main : Cli.Program<() uses Console.Write -> Cli.Exit>
```

- **Only a `main` of the standard [`Cli.Program`](library/Cli.md) type
  in the entry file asks `midnite run` to call an action.** A module
  [lists `main` in its header](#main-in-a-module) to run it. Importing
  the module computes its `main` but never runs the action. Neither does
  `midnite test`. Both the construction of `main` and all other top-level
  initializations must be pure.
- **The action takes no arguments and returns a `Cli.Exit`.** After
  initialization, `midnite run` calls it once. `Cli.Success` gives status 0
  and prints nothing. `Cli.Failure(message)` writes the text and a newline
  to standard error and gives status 1. The application decides which exit
  to give. `main = Cli.Failure("stale")` is not a program: it prints
  `Cli.Failure("stale")` on standard output and succeeds. A `Program` of
  your own and a list of programs are data too.
- **The argument of `Cli.Program` is the type of the action, including
  what it needs.** A `Cli.Program<() uses Time -> Cli.Exit>` still needs a
  clock when run, even if made under a clock handler. `midnite run` rejects
  any group it cannot supply before starting the program. `midnite check`
  and `midnite build` do not require a particular host.
- **`Cli.run(app)` is an ordinary call.** It needs the handlers of the
  action and returns the exit as data. A test can run the same program
  under different handlers. See [the check](../test/cli.t/command/Check.nite)
  and [its caller](../test/cli.t/command/Verify.nite).
- **Interrupting a running command** with `Ctrl-C` asks the host to
  cancel its jobs and wait for cleanup. An interrupted command exits with
  status 130. A second interrupt can force it to stop without cleanup.

### The console

`midnite run` supplies an outermost handler for the standard
[`Console.Read` and `Console.Write`](library/Console.md) groups, just the
ones the action needs. A group of the same name in another module is not
that group. A handler in the program can take the place of the host, or
call the operation in its answer to pass it on.

`Console.write_line(text)` writes the text as UTF-8 followed by `\n` to
standard output. It returns `Ok(Unit)` or `Err(problem)` with a
`Console.Error`, for instance `Console.OutputClosed` when the other end
of a pipe has closed. A failed write can have written part of the line.
A program can handle that failure like any other `Result`. That is quite
different from a group the host cannot answer: in that case no action runs.

To test the greeting without writing anything, add a [test](#named-tests)
after `main`:

```
test "the command writes one greeting" =
  handle Cli.run(main) with lines = []
  | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
  end == Pair(Cli.Success, ["Hello, Midnite!"])
```

The handler makes the call pure. The test checks both the exit and the
lines written, here collected in reverse order. See also
[a handler that forwards](../test/cli.t/command/forward.nite).

`Console.read_line()` reads one line from standard input. It returns
`Ok(text)` without the final `\n` or `\r\n`. A `\r` on its own is data. So
is a byte order mark. A blank line gives `Ok("")`. The last line can end
without a newline. When nothing is left, the answer is
`Err(Console.EndOfInput)`. A line that is not UTF-8 gives
`Err(Console.InvalidUtf8)` and the next read starts on the next line.
Other failures to read give `Err(Console.ReadFailed)`.

Concurrent readers get lines in order of request. Cancelling a waiting
reader leaves its input, including a partial line, for the next reader.
Writes take turns independently of reads: two calls do not interleave the
bytes of their lines.

Both operations use the same error type, so the steps of this
[fallible block](#fallible-bindings) agree:

```
fun greet() =
  let
    Ok(Unit) <- Console.write_line("What is your name?")
    Ok(line) <- Console.read_line()
  in
  Console.write_line("Hello, " <> line <> "!")
```

The type is `fun greet() uses Console.Read, Console.Write : Result<Unit,
Console.Error>`. If the prompt fails there is no read. If the read fails
there is no greeting. Compare [a command](../test/cli.t/command/Ask.nite)
with [a transcript](../test/cli.t/command/transcript.nite) of the same calls.

### Files and permissions

**A command-line program has no file access by default.** A `uses File.Read`
in a signature says the call needs a handler for that group. It gives no
permission to read a particular file. The same goes for `File.Write`.

```
import Cli
import File

fun copy(source, ~target) =
  let Ok(contents) <- File.read(source) in
  File.write(target, ~contents)

fun start() =
  match copy("original", ~target = "copy.txt") with
  | Ok(Unit) -> Cli.Success
  | Err(File.Denied(path)) -> Cli.Failure("Denied: " <> path)
  | Err(_) -> Cli.Failure("Copy failed.")
  end

main = Cli.program(start)
```

`copy` needs `File.Read, File.Write` and returns a `Result<Unit, File.Error>`.
With `original` a readable text file, try these commands:

| Command | Result |
|---|---|
| `midnite run copy.nite` | `Denied: original` |
| `midnite run copy.nite --allow-write=copy.txt` | `Denied: original`; the failed read skips the write |
| `midnite run copy.nite --allow-read=original` | `Denied: copy.txt` |
| `midnite run copy.nite --allow-read=original --allow-write=copy.txt` | Copies the file if the operating system allows it |

- **`--allow-read=PATH` and `--allow-write=PATH` are independent.** Repeat
  either option for more paths. An existing directory grants its whole tree.
  A file name grants just that name in its directory, even if the file is
  yet to be created. It does not grant a listing of the directory. `.`
  grants the working directory and everything below it.
- **Paths are relative to the working directory of the command,** not the
  source file or the compiled program. An absolute path starts at `/`.
  The host reduces `.` and `..` before looking anything up, and compares
  whole names: `src` does not include `src-old` or `src/../other`.
  Empty paths and paths containing NUL are denied.
- **A grant holds a directory open,** the parent in the case of a file.
  The host follows no symbolic links, even in a grant. Use the physical
  path. It only reads and writes regular files with a single hard link.
  A grant the host cannot open gives no access.
- **A refusal gives `Err(File.Denied(path))`,** with the path as the caller
  wrote it. It does not say whether an ungranted file exists. A permitted
  lookup of a missing file gives `Err(File.Missing(path))`. The program
  chooses how to report either, if at all. This is different from a group
  the host cannot answer, which prevents the action from starting.

[`File.list(directory)`](library/File.md) and `File.read(path)` belong to
`File.Read`. A listing gives the immediate names, not paths, in no particular
order. A read gives the whole text as UTF-8, including a byte order mark and
line endings if present. Invalid text or a name that is not UTF-8 gives
`Err(File.InvalidUtf8(path))`. `File.write(path, ~contents)` belongs to
`File.Write`. It creates or overwrites a file without adding a newline or
creating any directories. A failed write can have changed the file.

The [index checker](../test/cli.t/index/Check.nite) needs to read the
sources and the old index. The [updater](../test/cli.t/index/Update.nite)
needs the same reads and may write the index. If it is already current,
the updater succeeds with just the two read grants. See
[how to run both](effects.md#file-permissions).

These grants govern the standard `File` operations of `midnite run`. They
are **not a sandbox for untrusted code**. They do not restrict the compiler's
own file access, Node.js or the standard streams. A [handler](#handlers)
can answer a call without going to the host. If it forwards the call, the
same permission check applies. Starting a child gives it no additional
access. A handler that answers a write with `Denied` is useful in a test,
but is not a security boundary: answers of enclosing handlers can still
use the grants of the command.

## Type declarations

A `type` declaration names a type and lists its constructors, which are the
only ways to make a value of it. A constructor carries data or carries none.

```
type Shape =
  | Circle(Float)
  | Rectangle(Float, Float)

type Tree<a> =
  | Leaf
  | Node(Tree<a>, a, Tree<a>)

fun area(shape) =
  match shape with
  | Circle(radius) -> 3.0 *. radius *. radius
  | Rectangle(width, height) -> width *. height
  end

fun insert(tree, value : Int) =
  match tree with
  | Leaf -> Node(Leaf, value, Leaf)
  | Node(left, here, right) ->
      if value < here then Node(insert(left, value), here, right)
      else if value > here then Node(left, here, insert(right, value))
      else tree
  end

fun smallest(tree) =
  match tree with
  | Leaf -> None
  | Node(Leaf, here, _) -> Some(here)
  | Node(left, _, _) -> smallest(left)
  end

fun with_default(option, fallback) =
  match option with
  | Some(value) -> value
  | None -> fallback
  end

main =
  with_default(smallest(insert(insert(insert(Leaf, 5), 3), 8)), 0)
  + Float.round(area(Rectangle(2.0, 3.5)))
  + (if Some(Circle(1.0)) == Some(Circle(1.0)) then 1 else 0)
```

`Some` and `None` are the constructors of `Option`, a type that the
[standard library](#option-and-result) declares the same way, as
`type Option<a> = Some(a) | None`. `with_default` is written out to show a
`match`; the library has it as `Option.with_default`. `midnite run` prints
`11`, and
`midnite check` lists the types of the file among its other declarations,
each laid out the way a file lays it out:

```
type Shape =
  | Circle(Float)
  | Rectangle(Float, Float)
type Tree<a> =
  | Leaf
  | Node(Tree<a>, a, Tree<a>)
fun area(shape : Shape) : Float
fun insert(tree : Tree<Int>, value : Int) : Tree<Int>
fun smallest(tree : Tree<a>) : Option<a>
fun with_default(option : Option<a>, fallback : a) : a
main : Int
```

The one annotation, on `value`, makes this a tree of `Int`s. Without it
`insert` works for anything that has an order, and `midnite check` prints
`fun insert(tree : Tree<a>, value : a) : Tree<a> where a : Comparable`, with
the [constraint](#constraints) that its `<` and `>` put on `a`.

- **Where.** A type is declared at the top level of a file, not in a `let`
  block. Like other declarations, types can be used above the line that
  declares them, and they can refer to each other and to themselves.
- **Constructors are separated by `|`, and a type with more than one can
  have a `|` in front of the first one as well.** With it, each constructor
  has a line of its own below the `=`, where the constructors line up like
  the branches of the [`match`](#pattern-matching) that takes them apart,
  and one can be added, taken away or moved without touching another line:

  ```
  type Shape =
    | Circle(Float)
    | Rectangle(Float, Float)
  ```

  That is how a type [is laid out](#how-code-is-laid-out).
  `type Shape = Circle(Float) | Rectangle(Float, Float)` is the same
  declaration, and so is any other way to break its lines: the `|` in front
  of the first constructor changes nothing, and
  [whitespace is not significant](#source-text).
- **The constructor of a type with one has no `|`.** It follows the `=`, as
  in `type Meters = Meters(Float)`, and a `|` in front of it is an error. A
  `|` says that there is a choice, and such a type has none: it is a
  [record](#named-data) or a wrapper around another type.
- **Data.** What a constructor carries is a list of types in parentheses,
  told apart by position, or a list of types that each have a
  [name](#named-data). A constructor that carries nothing has no parentheses:
  `Leaf`, not `Leaf()`.
- **Parameters.** A type can take parameters, which are
  [type variables](#type-variables) in angle brackets after its name:
  `type Option<a> = …`. Every type
  variable in the data of a constructor has to be a parameter, and every
  parameter has to appear in the data of some constructor. A parameter cannot
  spell a type in lowercase, such as `int`.
- **Using a type.** A type with parameters is applied to types between angle
  brackets: `Option<Int>`, `Tree<a>`, `Option<Option<Float>>`. It takes all of
  its arguments every time, so `Option` on its own is not a type.
- **Angle brackets are for types, and parentheses for values.** What a type
  is applied to stands between `<` and `>`, where it is declared and where it
  is used. Parentheses hold what a function or a constructor is given: the
  values in a call, and their types in a declaration and in a
  [function type](#function-types). So `Tree<a>` is a type and `Node(…)`
  builds a value, wherever the two stand. Nothing that follows a type is a
  `<`, so one after the name of a type is never a comparison, and
  [whitespace is not significant](#source-text) here either: in
  `numbers : List<Int>= []` the `>` closes the list, although `>=` is one
  operator anywhere else.
- **Names.** A file declares a type once, and `Int`, `Float`, `Bool`,
  `String`, `Char` and `List` are taken. So are `Option`, `Result`, `Pair`
  and `Unit` with their constructors, which
  [every file has](#names-in-scope-without-an-import). A
  constructor belongs to one type: two types in a file cannot both have a
  `Leaf`. A constructor can have the name of its own type, as in
  `type Meters = Meters(Float)`.
- **There are no type aliases.** `type Meters = Float` reads like one and is an
  error: a constructor without data cannot have the name of another type.
  `type Names = List<String>` reads like one too, and is an error because
  angle brackets apply a type and what follows the `=` is a constructor,
  whose data goes in parentheses.
  `type Names = List(String)` declares a constructor called `List`, and is an
  error as well: it is too easily taken for the type, so a constructor cannot
  have the name of another type and as many pieces of data as that type takes
  arguments. `type Meters = Meters(Float)` and
  `type Names = Names(List<String>)` give a `Float` and a list a type of
  their own. A constructor that cannot be read as the type keeps the name:
  `type Thing = Shape(Shape)`, where `Shape` takes no arguments.

What a value carries is reached with a [match](#pattern-matching), or with a
dot where its type is a [record](#fields).

### Constructors

- **A constructor that carries data is a function.** `Circle` is a
  `(Float) -> Shape` and `Rectangle` a `(Float, Float) -> Shape`. Calling it
  builds the value, `Circle(1.0)`, and it can be passed like any other
  function, as in `apply(Some, 1)`.
- **A constructor that carries nothing is a value:** `None`, `Leaf`, `True`.
- **Constructors are generic,** the way a `fun` is. `Some` is an
  `(a) -> Option<a>`, and each use picks its own type: `Some(1)` and
  `Some(1.5)` sit side by side. Each `None` that is written is an `Option<a>`
  for an `a` of its own, which the code around it settles.
- **A value still has one type.** At the top level, `empty = None` is an
  error, because nothing says what `empty` is an `Option` of. Annotate it, as
  in `empty : Option<Int> = None`, or write `None` where it is needed.

### Named data

The data of a constructor can have names. A type with one such constructor is
what other languages call a record.

```
type Point = Point(x : Float, y : Float)

type Shape =
  | Circle(radius : Float)
  | Rectangle(width : Float, height : Float)

origin = Point(x = 0.0, y = 0.0)

fun at(x, y) = Point(x, y)

fun area(shape) =
  match shape with
  | Circle(radius) -> 3.0 *. radius *. radius
  | Rectangle(width = w, height = h) -> w *. h
  end

main = area(Rectangle(width = 2.0, height = 3.5))
```

`midnite check` prints

```
type Point = Point(x : Float, y : Float)
type Shape =
  | Circle(radius : Float)
  | Rectangle(width : Float, height : Float)
origin : Point
fun at(x : Float, y : Float) : Point
fun area(shape : Shape) : Float
main : Float
```

and `midnite run` prints a value with its names: `Point(x = 0.0, y = 0.0)`
for `origin`.

- **The data of a constructor has names or it has none.**
  `Circle(radius : Float)` names it and `Circle(Float)` does not, and a
  constructor cannot name some of its data and leave the rest. A name is
  lowercase, cannot end in `?` and cannot be `_`, and a constructor uses each
  name once. Two constructors can use the same name, in one type or in two.
- **There is no other way to declare a record:** no braces, and no keyword of
  its own. `Point` is a type like `Shape`. It is printed as `Point`, compared
  with `==`, and exposed with its constructor or without.
- **A field is not a value.** Its name stands in front of a `=` between the
  parentheses of its constructor, on its own there, or
  [after a dot](#fields), and nowhere else. So a field `x` takes no name from
  the file: a parameter or a value can be called `x` as well.
- **A value is built by name:** `Point(x = 0.0, y = 0.0)`, with every field,
  in the order the type declares them. `x = 0.0` gives a value where
  `x : Float` gives a type. `Point(0.0, 0.0)` is an error that says to write
  the names, and so is a name that is out of order.
- **A variable with the name of a field needs no `=`.** `Point(x, y)` means
  `Point(x = x, y = y)`. Only a name on its own is read that way, so
  `Point(y, x)` is an error, not two fields that changed places.
- **A pattern is written the same way:** every field, in order, each as
  `name = pattern`, as the name alone, or as `_`. With `width = w` the part
  is called `w`, and with `width` alone it is called `width`, as `radius` is
  in `Circle(radius)` above. A field that the branch does not use still has
  its `_`: `Rectangle(width, _)`.
- **A name alone follows the [no-shadowing rule](#expressions):** where a
  `width` is already in scope, `Rectangle(width, _)` is an error, and the
  part gets another name with `width = other`.
- **Passed as a value, the constructor takes its data by position,** like any
  function: `Point` is a `(Float, Float) -> Point`, and `apply(Point, …)`
  calls it without names. A name belongs to the constructor and not to its
  type.
- **A constructor without names is what it always was:** built and matched by
  position. A name there is an error, and so is one in the call of a
  function.
- **The fields are exposed with the constructor.** `exposing (Point(..))`
  gives another module the constructor and its fields, and `exposing (Point)`
  gives it neither: the type is then [opaque](#what-a-module-exposes).

### Fields

A type with one constructor that names its data is a record. A dot reads one
of its fields, and `..` builds a value from another one with some of its
fields changed.

```
type Point = Point(x : Float, y : Float)

type User = User(name : String, active : Bool, visits : Int)

type Company = Company(name : String, owner : User)

fun moved(point, dx) = Point(..point, x = point.x +. dx)

fun label(user) = if user.active then user.name else "(gone)"

fun owner_of(company) = company.owner.name

fun visited(user) = User(..user, active = True, visits = user.visits + 1)

main = label(visited(User(name = "Ada", active = False, visits = 2)))
```

`midnite check` prints

```
type Point = Point(x : Float, y : Float)
type User = User(name : String, active : Bool, visits : Int)
type Company = Company(name : String, owner : User)
fun moved(point : Point, dx : Float) : Point
fun label(user : User) : String
fun owner_of(company : Company) : String
fun visited(user : User) : User
main : String
```

and `midnite run` prints `Ada`.

- **`value.field` reads a field** of a type that has one constructor, whose
  data has names. A type with several constructors is taken apart with
  `match`, and so is data without names.
- **There is no whitespace around the dot.** A capitalised name before a dot
  is still a [module](#qualified-names): `Shape.origin.x` is the `x` of the
  `origin` of `Shape`.
- **A read binds as tightly as a call.** `-point.x`, `not user.active` and
  `line.start.x` read first, and a field that holds a function is called
  like one: `button.on_click(1)`.
- **The type of `value` says which field is meant,** so two types can both
  have a `name`. Where the type is known at the dot, the field is looked up
  there, and a field that the type does not have is an error that lists the
  ones it has.
- **Where the type is not known yet, the read waits for the end of the
  declaration it is in,** as a [comparison](#comparing) does. Everything the
  declaration says about `value` counts, before the dot or after it: an
  annotation, a function it is passed to, a pattern it is matched with, an
  update that copies it.
- **If the declaration says nothing, the name of the field decides,** when
  exactly one record type in scope has a field of that name. `Company` has a
  `name` too, and `label` is fine: `active` says that `user` is a `User`, and
  `user.name` is read after that. A type is in scope when the file declares
  it or an import lists it with `(..)`. Each field decides alone: the
  compiler does not look for the one type that has every field that is read.
- **Otherwise the read is an error, and an annotation is required.** This is
  the one place where it is: on a value whose fields are read, when nothing
  else in its declaration says what it is and the name of the field is
  shared, or belongs to no type in scope. The hint names the types and gives
  the annotation, as in `it : User`.
- **A type never comes from a use,** here as everywhere. How a function is
  called does not decide what its parameter is, and no function is generic
  in "any type with a `name`".
- **A local `fun` settles the reads on its own parameters** when its
  definition ends. A read on a parameter of the function around it waits for
  that function, and so does a read on the parameter of an `fn`.
- **The result of a function is read by its type,** whatever its module: a
  file needs no import to read a field of a value that it holds.
- **A new record type can make an old function an error:** a second type with
  a field called `active` leaves `label` without an answer until `user` is
  annotated. It never changes what a function means.
- **Only a module that has the constructor can read a field.** A type that is
  exposed without its constructor is [opaque](#what-a-module-exposes), and
  nothing outside its module reads a field of one or updates one.

```
fun describe(company : Company) = "the company "

fun title(company) = describe(company) <> company.name    # (Company) -> String
fun names(users : List<User>) = List.map(users, fn (user) -> user.name)
fun name_of(it) = it.name                                 # error: a User or a Company?
fun name_of(it : User) = it.name                          # (User) -> String
```

An update builds a new value from an old one:

- **`Point(..point, x = 3.0)` is a `Point` with the fields of `point`, except
  the ones that are listed.** The `..` and the old value come first, then one
  field or more, written as they are when a value is built: by name, in
  order, and a variable with the name of a field on its own. `..` reads as it
  does in `Shape(..)`: all of them.
- **The constructor says what `point` is,** so an update never waits for a
  type, and it says what a read of `point` beside it means. Nothing happens
  to the old value.
- **The new value has the type of the old one.** With
  `type Box<a> = Box(value : a, label : String)`, `Box(..box, value = 1)`
  copies a `Box<Int>`. Turning a `Box<String>` into a `Box<Int>` takes every
  field: `Box(value = 1, label = box.label)`.
- **An update that lists every field is an error,** since it copies nothing:
  the value is built without the `..`.
- **It is for a type with one constructor,** like the dot.

Spellings from other languages are errors that say what to write:
`{ point | x = 3.0 }`, `{ point with x = 3.0 }` and `{ ...point, x: 3.0 }`
for an update, three dots in `Point(...point, x = 3.0)`, `pair.0` for a part
without a name, and `list.length` for `List.length(list)` or
`list |> List.length()`.

## Strings

A `String` is text: a sequence of Unicode characters, of any length. How a
backend stores it cannot be observed.

```
fun greeting(name) =
  match name with
  | "" -> "hello, stranger"
  | _ -> "hello, " <> name
  end

main = greeting("Ada") <> "; " <> greeting("")    # hello, Ada; hello, stranger
```

- **A literal** is written between double quotes and ends on the line it
  starts on. Any character can stand in it as it is, except a `"`, a `\`, a
  line break and the other control characters, which are written as escapes:

  | Escape | Character |
  |---|---|
  | `\n` | Line break |
  | `\t` | Tab |
  | `\r` | Carriage return |
  | `\"` | Double quote |
  | `\\` | Backslash |
  | `\u{…}` | The character with that number, in one to six hexadecimal digits: `\u{e9}` is `é` and `\u{1F600}` is `😀` |

  Any other escape is an error, and so is a number that is no character: one
  above `10FFFF`, one from `D800` to `DFFF`, or one with more than six digits.
- **`<>` joins two `String`s.** Nothing else does: `+` is for `Int`s and `++`
  for lists.
- **Nothing becomes a `String` by itself.** `"n = " <> 1` is an error;
  [`Int.to_string` and `Float.to_string`](#int-and-float) convert a number.
- **`==` and `/=` compare two `String`s** character by character. Nothing is
  normalised, so an `é` written as one character is not equal to an `e`
  followed by a combining accent, `"e\u{301}"`.
- **`<` and the three beside it order two `String`s** by the numbers of their
  characters, so a `String` meets [`Comparable`](#constraints): see
  [the order of a `String`](#the-order-of-a-string).
- **A `String` pattern** matches that text and nothing else, and
  `"http:" <> rest` matches a `String` that starts with those characters:
  see [a pattern for the start of a `String`](#a-pattern-for-the-start-of-a-string).
  No pattern matches any other part of one.
- **The functions over a `String`** are in the module
  [`String`](#list-and-string): `String.contains?("midnite", ~part = "nit")` is `True`. `List.join` makes one `String` out of a list of them.
- **A `String` is taken apart by functions that count characters,** which
  are [`Char`s](#characters): [`String.length`](#the-characters-of-a-string),
  `String.at`, `String.take`, `String.drop`, and `String.to_list` for the
  list of them. A `String` is not itself a list of characters, and
  `text.length` and `text[0]` are errors that name the function.
- **`String.split` cuts a `String` at a separator,** `String.replace` puts
  one `String` in the place of another, and `String.trim` takes the white
  space off its ends: see
  [splitting, replacing and trimming](#splitting-replacing-and-trimming).
- **`String.to_int` and `String.to_float` read a number from a `String`,**
  and each is `None` for a text that does not write one: see
  [reading a number](#reading-a-number).
- **A value is not written into a `String`.** `${` and `#{` are errors inside
  a literal, so that either can come to mean that later without changing a
  program. The two characters themselves are written `\u{24}{` and
  `\u{23}{`. Until then, join the parts with `<>`.
- **`"""` is an error.** It is kept for a
  [string that spans lines](#strings-that-span-lines).

## Characters

A `Char` is one character: a Unicode scalar value, which is what `\u{…}`
writes. It is written between single quotes:

```
comma = ','
quote = '\''
smile = '\u{1F600}'

main = [Char.to_int(comma), Char.to_int(quote), Char.to_int(smile)]
```

`midnite run` prints `[44, 39, 128512]`, and `midnite check`

```
comma : Char
quote : Char
smile : Char
main : List<Int>
```

- **A literal holds exactly one character.** Any character can stand between
  the quotes as it is, except a `'`, a `\`, a line break and the other
  control characters, which are written as escapes: `'é'`, `'😀'`, `' '`,
  `'\n'`, `'\''`, `'\\'`, `'\u{e9}'`.
- **The escapes are those of a [string](#strings), but for the quotes.** A
  `Char` has `\'` and no `\"`, and a `String` has `\"` and no `\'`. Each
  escapes the quote that would end it and writes the other as it is: `'"'`
  and `"it's"`. So `'\"'` is an error, as `"\'"` is.
- **None and several are errors.** `''` says that a `Char` is exactly one
  character and that the empty `String` is `""`, and `'''` says to write
  `'\''`. `'ab'` is how another language writes a string, and the error says
  to write `"ab"`. A quote with no other on its line means nothing.
- **Two characters can look like one.** An `é` typed as an `e` and a
  combining accent is `e` and `\u{301}`, and a flag is two characters as
  well. Such a literal is an error that names the characters between the
  quotes and says that together they are a `String`.
- **`Char` is a built-in type and a module of the library,** as `Int`,
  `Float` and `String` are, and every file has it
  [without an import](#names-in-scope-without-an-import). A program cannot
  declare a type or a module of that name.
- **A `Char` is not a `String` of one character, and not an `Int`.** Nothing
  turns one into the other by itself: `'a' <> "b"` and `'a' + 1` are errors,
  and `Char.to_string` and `Char.to_int` convert. Where a literal of the
  wrong kind stands, the error says how the other is written: `"a"` for a
  `String` and `'a'` for a `Char`.
- **`==` and `/=` compare two `Char`s** by their numbers, so nothing is
  normalised.
- **`<`, `<=`, `>` and `>=` compare two `Char`s by their numbers too:**
  `'0' < '9'`, `'A' < 'Z'`, `'Z' < 'a'` and `'z' < 'é'`. A `Char` meets
  [`Comparable`](#constraints), so a function that is generic in what it
  compares takes one. It is the order of Unicode's numbers and not the one
  of a dictionary: every capital comes before every small letter.
- **A `Char` literal is a [pattern](#patterns)** that matches that `Char`,
  as an `Int` literal matches that `Int`. It is written as it is in an
  expression, escapes included. No list of them
  [covers every `Char`](#every-case-is-covered), so a `match` on one ends
  with a name or with `_`.
- **A range is not a pattern.** `'a'..'z'` is an error that says to match a
  name and compare it in the branch: `'a' <= c and c <= 'z'`.
- **A `Char` compared with a `String` is an error that says how the other is
  written,** as for any literal of the wrong kind: `char == "a"` is told
  `'a'`.
- **`midnite run` prints a `Char` the way it is written,** with its quotes
  and its escapes: `'a'`, `'\n'`, `'\''`, and `['h', 'i']` for a list of
  them. That goes for a `main` that is a `Char` too: only a `String` is
  printed as its text.
- **A quote in front of a type variable is still its own error,** which
  says that a type variable is a plain lowercase name. `'a -> 'b` never has
  exactly one character between two quotes, so it is never read as a `Char`.
- **`?a` is not a `Char`.** That is how Elixir and Ruby write one, and it is
  an error that says to write `'a'`.

The functions over a `Char` are in [the reference of `Char`](library/Char.md):
`Char.to_int`, `Char.to_string`, `Char.digit?` and `Char.whitespace?`. The
one that makes a `Char` of an `Int`, `Int.to_char`, is in
[the reference of `Int`](library/Int.md).

```
# How many `(` are still open at the end, or None where a `)` closes nothing.
fun depth(chars, opened) =
  match chars with
  | [] -> Some(opened)
  | '(' :: rest -> depth(rest, opened + 1)
  | ')' :: rest -> if opened == 0 then None else depth(rest, opened - 1)
  | _ :: rest -> depth(rest, opened)
  end

fun kind(char) =
  if Char.digit?(char) then
    "a digit"
  else if 'a' <= char and char <= 'z' then
    "a small letter"
  else if Char.whitespace?(char) then
    "white space"
  else
    "something else"

main =
  Pair(
    [depth(String.to_list("f(a, (b))"), 0), depth([')', '('], 0)],
    List.map(['7', 'q', 'Q', '\t'], kind)
  )
```

`midnite run` prints
`Pair([Some(0), None], ["a digit", "a small letter", "something else", "white space"])`,
and `midnite check`

```
fun depth(chars : List<Char>, opened : Int) : Option<Int>
fun kind(char : Char) : String
main : Pair<List<Option<Int>>, List<String>>
```

- **The number of a character is the one that Unicode gives it,** which
  `\u{…}` writes in hexadecimal: `Char.to_int('\u{e9}')` is `233`. An
  [`Int` in hexadecimal](#types-and-literals) writes it with the same
  digits: `0xe9` is `233`, and `Int.to_char(0x1F600)` is `Some('😀')`.
- **Every `Int` from 0 through 1114111 is the number of a character, except
  55296 through 57343.** Those are `D800` to `DFFF`, which UTF-16 sets
  aside. `Int.to_char` is `None` for them, for a negative number and for a
  larger one, and whether Unicode has given a number a meaning yet is not
  asked. `Int.to_char(Char.to_int(char))` is `Some(char)` for every `Char`.
- **Each is in the module of its first argument,** by the
  [rule of the library](#the-standard-library): making a `Char` of an `Int`
  is `Int.to_char`, and not `Char.from_int`.
- **What another language calls one of them is an error that names it:**
  `Char.code` and `Char.toCode` say `Char.to_int`, `Char.chr` and
  `Char.fromCode` say `Int.to_char`, and `String.fromChar` says
  `Char.to_string`. `Char.isDigit` and `Char.is_digit` say `Char.digit?`,
  and `Char.isSpace` and `Char.is_whitespace` say `Char.whitespace?`. A
  function given the wrong one of the three that convert says which to
  call: `Int.to_string('a')` names `Char.to_string`.
- **A digit is one of ten.** `Char.digit?` is `True` for `'0'` to `'9'`,
  which are the digits that [a number is read from](#reading-a-number),
  and for no digit of another script.
- **White space is one of 25 characters:** `\u{9}` to `\u{D}`, which are the
  tab, the line feed, the vertical tab, the form feed and the carriage
  return; the space, `\u{20}`; `\u{85}`; the no-break space, `\u{A0}`;
  `\u{1680}`; `\u{2000}` to `\u{200A}`; `\u{2028}`; `\u{2029}`; `\u{202F}`;
  `\u{205F}`; and `\u{3000}`. It is the list that Unicode calls White_Space,
  written out here so that it is the language's own and does not change with
  a version of Unicode. `\u{FEFF}` and `\u{200B}`, which have no width, are
  not on it.
- **Nothing says whether a `Char` is a letter or a capital, and nothing
  changes its case.** Both take Unicode's tables and are
  [not designed](#not-designed-yet). A program that means the letters `a` to
  `z` compares: `'a' <= char and char <= 'z'`. `Char.is_upper`,
  `Char.toUpper` and the like are errors that say so.
- **A `Char` comes out of a `String`** with
  [`String.at` and `String.to_list`](#the-characters-of-a-string), and
  `List.to_string` makes a `String` of a list of them.

## Lists

A `List<a>` holds any number of values of one type, in order.

```
fun length(list) =
  match list with
  | [] -> 0
  | _ :: rest -> 1 + length(rest)
  end

fun map(list, f) =
  match list with
  | [] -> []
  | first :: rest -> f(first) :: map(rest, f)
  end

fun contains?(list, wanted) =
  match list with
  | [] -> False
  | first :: rest -> first == wanted or contains?(rest, wanted)
  end

fun join(words, separator) =
  match words with
  | [] -> ""
  | [only] -> only
  | first :: rest -> first <> separator <> join(rest, separator)
  end

fun greeting(name) =
  match name with
  | "" -> "hello, stranger"
  | _ -> "hello, " <> name
  end

main =
  join(map(["Ada", "", "Grace"], greeting), "; ")
    <> (if contains?([1, 2, 3], length(["a", "b"])) then "!" else "?")
```

These four are written out to show how a list is taken apart. A program
does not need to: they are `List.length`, `List.map`, `List.contains?` and
`List.join` in the [standard library](#list-and-string).

`midnite run` prints `hello, Ada; hello, stranger; hello, Grace!`, and
`midnite check` prints

```
fun length(list : List<a>) : Int
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
fun contains?(list : List<a>, wanted : a) : Bool where a : Eq
fun join(words : List<String>, separator : String) : String
fun greeting(name : String) : String
main : String
```

- **A literal** lists its elements in brackets, separated by commas, with no
  comma after the last: `[1, 2, 3]`, `[[1], []]`, `[]`. Every element has the
  type of the first.
- **`first :: rest` puts an element in front of a list.** It does not copy
  the list, so it takes the same time whatever the length. `::` groups from
  the right: `1 :: 2 :: []` is `[1, 2]`.
- **`left ++ right` appends two lists** of one type. It copies `left`, so it
  takes time in proportion to the length of `left`. To add one element at the
  end, append a list of one: `list ++ [element]`.
- **A list is built like a value of a declared type** with two constructors
  that have their own syntax and no names: `[]`, the empty list, and `::`, an
  element in front of a list. `[1, 2]` is another way to write
  `1 :: 2 :: []`. Everything a declared type has follows from that: a list is
  taken apart with [`match`](#patterns), a `match` on one has to
  [cover both](#every-case-is-covered), and each `[]` that is written is a
  `List<a>` for an `a` of its own, which the code around it settles.
- **A value still has one type.** At the top level, `empty = []` is an error,
  because nothing says what `empty` is a list of. Annotate it, as in
  `empty : List<Int> = []`, or write `[]` where it is needed.
- **`==` and `/=` compare two lists** of one type: they are equal when they
  have the same length and equal elements in the same order. A list of
  functions cannot be compared, and a list has no order.
- **There is no syntax for an element at a position,** for a range such as
  `1..5`, or for a list comprehension. Each is a function of the
  [library](#list-and-string): `List.at(list, ~index = 0)`,
  `List.range(1, ~through = 5)`, and `List.map` with `List.filter`.
  `list[0]` and `1..5` are errors that say so.

## Pattern matching

A `match` takes a value apart. It tries its branches from the top, and its
value is the body of the first branch whose pattern matches:

```
match shape with
| Circle(radius) -> 3.0 *. radius *. radius
| Rectangle(width, height) -> width *. height
end
```

- Every branch starts with `|`, the first one too, and `end` closes the
  `match`.
- The body of a branch extends as far to the right as it can, which is to the
  next `|` or to `end`.
- A `match` is closed, so it needs no parentheses wherever it sits: in a
  branch of another `match`, as an argument, or as an operand, as in
  `1 + match … end + 2`.
- Every branch must have the same type, which is the type of the `match`. A
  branch that differs from the first one is reported.
- What is matched can be any expression. It is computed once.
- A branch has one pattern and no condition of its own. To test further, use
  an `if` inside the branch.

### Patterns

| Pattern | Matches |
|---|---|
| `Circle(radius)`, `Leaf`, `True` | A value built by that constructor, if each pattern in the parentheses matches the part in its place |
| `Rectangle(width = w, height)`, `Rectangle(width, _)` | The same for a constructor that [names its data](#named-data): each part by the name of its field, in order |
| `0`, `42`, `-1` | That `Int` |
| `"hello"`, `""` | That `String` |
| `"http:" <> rest`, `"#" <> _` | A `String` that [starts with those characters](#a-pattern-for-the-start-of-a-string). The name is the rest of it, which may be `""` |
| `'a'`, `'\n'` | That [`Char`](#characters) |
| `[]` | The empty list |
| `[first, second]`, `[only]` | A list of exactly as many elements as there are patterns, if each pattern matches the element in its place |
| `first :: rest` | A list that has a first element, if `first` matches it and `rest` matches the list of the others |
| `name` | Anything, which has that name in the branch |
| `_` | Anything, without naming it |
| `(pattern)` | What the pattern inside matches |

- Patterns nest to any depth: `Node(Leaf, here, _)`, `Some(Some(0))`,
  `Some(first :: _)`, `[[only]]`.
- **`::` groups from the right,** as it does in an expression:
  `first :: second :: rest` matches a list of two or more, and `<>` binds
  more tightly than it does. Parentheses group
  the other way, as in `(first :: _) :: others` for a list whose first element
  is itself a list that is not empty. They only group: there are no tuples,
  and `(a, b)` is an error that says to write `Pair(a, b)`, the pattern of a
  [pair](#pair).
- **Brackets hold a fixed number of elements.** The pattern for a first
  element and whatever follows it is `first :: rest`, not `[first, ...rest]`
  or `[first | rest]`.
- A constructor in a pattern takes as many patterns as it carries data, and
  none if it carries nothing.
- **A pattern says what it matches,** so it settles types the way any other
  use does: after `match shape with | Circle(radius) -> …`, `shape` is a
  `Shape` and `radius` a `Float`.
- **A name in a pattern always introduces a new value.** It never compares
  with a value of that name, and under the
  [no-shadowing rule](#expressions) a name that is already in scope is an
  error in a pattern. So is a name that appears twice in one pattern. To test
  whether a part is equal to something, match it with a new name and compare
  in the branch.
- Each branch has its own names. Two branches can both bind `value`, and
  neither name exists after the `match`.
- **A `Float` is not a pattern.** Two `Float`s that ought to be equal often
  are not quite. Match a name and compare it in the branch.
- **A range is not a pattern.** `1..5` and `'a'..'z'` are errors that say to
  match a name and compare it in the branch, as in
  `| n -> if 1 <= n and n <= 5 then … else …`.
- Patterns appear in the branches of a `match` and on the left of a
  [binding in a `let`](#patterns-in-a-let), and not in place of a parameter.

### Every case is covered

The branches of a `match` have to cover every value of the type, and a
`match` that leaves one out is a compile error that shows such a value:

```
fun area(shape : Shape) : Float =
  match shape with
  | Circle(radius) -> 3.0 *. radius *. radius
  end
# error: this `match` does not cover every case: nothing matches `Rectangle(_, _)`
```

- The check looks inside nested patterns: with the branches `Some(Circle(_))`
  and `None`, nothing matches `Some(Rectangle(_, _))`.
- No list of numbers covers every `Int`, so a `match` on an `Int` ends with a
  name or with `_`. The same goes for a `String` and for a `Char`, and for
  the [starts of a `String`](#a-pattern-for-the-start-of-a-string).
- A list is covered by `[]` and `_ :: _` between them. Patterns in brackets
  each match one length, so they never cover a list on their own: with the
  branches `[]` and `[only]`, nothing matches `_ :: _ :: _`.
- **A branch that can never be chosen is an error too:** one that comes after
  a `_`, or after branches that between them match everything it does.

A `match` therefore never fails while the program runs.

### A pattern for the start of a `String`

A `match` takes a `String` apart by how it starts, as it takes a list apart
by its first element:

```
fun amount(text) =
  text |> String.trim() |> String.to_int() |> Option.with_default(~fallback = 0)

fun step(total, command) =
  match command with
  | "add " <> text -> total + amount(text)
  | "sub " <> text -> total - amount(text)
  | "reset" -> 0
  | _ -> total
  end

main =
  ["add 50", "sub 9", "reset", "add  40", "add two", "add 2"]
  |> List.fold(step, ~initial = 0)
```

`midnite run` prints `42`.

- **`"http:" <> rest` matches a `String` that starts with `http:`,** and
  `rest` is what follows, which is `""` when nothing does. The pattern looks
  like the expression that builds such a `String`, as `first :: rest` does
  for a list.
- **A literal stands on the left, and a name or `_` on the right.** That is
  the whole pattern, and each of these is an error that says what to write:

  | Written | What the error says |
  |---|---|
  | `scheme <> rest` | That only a `String` literal can stand on the left: a name there has nowhere to stop |
  | `name <> ".nite"` | The same, and that `String.ends_with?` asks about the end of a `String` |
  | `"a" <> "b" <> rest`, `"a" <> "b"` | To write the one literal: `"ab" <> rest`, `"ab"` |
  | `"" <> rest` | That it matches every `String`: write `rest` |
  | `'a' <> rest` | That a `Char` is not a `String`: write `"a" <> rest` |
  | `"http:" ++ rest`, `"http:" + rest` | That two `String`s are joined with `<>` |
  | `"a" <> rest <> "b"` | That the name is the whole rest of the `String`, so the pattern ends there |

- **The characters are compared as `==` compares them.** Nothing is
  normalised, and the pattern never cuts a character in two.
- **`<>` binds more tightly than `::` in a pattern,** as in an expression:
  `"--" <> flag :: rest` is a list whose first element starts with `--`.
  The pattern nests inside others like any pattern: `Some("id:" <> id)`,
  `["set", "x=" <> value]`.
- **It says what it matches:** the value is a `String`, and so is the name.
- **A branch that a start above it already takes is an error,** as any
  branch that [can never be chosen](#every-case-is-covered) is:
  `"https:" <> rest` under `"http" <> rest`, or `"http://x"` under it. The
  longer of two starts comes first.
- **No list of starts covers every `String`,** so the `match` still ends
  with a name or with `_`.
- **Only in a `match`.** On the left of a
  [binding in a `let`](#patterns-in-a-let) it is an error that points to
  `match`, since a `String` may start with something else.
- **Only the start.** Nothing matches the end of a `String` or a part in
  its middle: `String.ends_with?` and `String.contains?` ask, and
  `String.split` cuts.

### Patterns in a `let`

A pattern before `=` in a [`let` block](#expressions) takes the value on its
right apart and gives the parts their names, which the bindings below it and
the body of the block can use:

```
type Point = Point(x : Float, y : Float)

# The least and the greatest of a number and a list of more.
fun bounds(first, rest) =
  List.fold(
    rest,
    fn (so_far, n) ->
      let Pair(low, high) = so_far in
      Pair(if n < low then n else low, if n > high then n else high),
    ~initial = Pair(first, first)
  )

fun spread(first, rest) =
  let
    Pair(low, high) = bounds(first, rest)
  in
  high - low

fun norm(point) = let Point(x, y) = point in x *. x +. y *. y

main = Pair(spread(3, [8, 1, 5]), norm(Point(x = 3.0, y = 4.0)))
```

`midnite run` prints `Pair(7, 25.0)`.

- **The pattern starts with a constructor,** as in `Pair(low, high)`,
  `Point(x, y)` or `Shape.Point(x, y)`, and is written the way it is in a
  branch of a `match`: a [field](#named-data) goes by its name, and `_`
  stands for a part that is not used.
- **The pattern has to match every value.** That makes it a constructor of a
  type that has no other, with parts that cannot fail either: names, `_`, and
  patterns of the same kind. `Some(n) = List.first(list)` is an error that
  shows what the pattern leaves out, `None`. Use a `match` to handle both
  cases, or [`<-`](#fallible-bindings) to pass on `None`. A number, a
  `String`, a `Char` or a list inside the pattern can also leave a value out
  and is an error.
- **The pattern names at least one part, unless it is [`Unit`](#unit).**
  `Unit = step(n)` checks that the whole answer is `Unit`. It names nothing,
  so it can be repeated. Each right side is worked out once, in order.
  `Pair(_, _) = pair`, `Pair(Unit, _) = pair` and `_ = pair` are errors.
  So is any other capitalised name alone, as in `Total = 1`: the name of a
  value starts with a lowercase letter.
- **There is no annotation on such a binding.** The names get their types
  from the value, and `Pair(low, high) : Pair<Int, Int> = …` is an error.
- **The names follow the [no-shadowing rule](#expressions)** like every
  other, and the value on the right cannot use them.
- **Only in a `let` block.** At the top level of a file a definition gives
  one name, and `Pair(low, high) = bounds(3, [8, 1, 5])` there is an error
  that says to name the value and take it apart where the parts are used.
- **Parentheses and brackets do not start a binding.** `(low, high) = …` and
  `[first, second] = …` are errors: a pair is taken apart with
  `Pair(low, high) = …`, and no list pattern matches every list.

### Fallible bindings

**`=` binds a value. `<-` binds a success. If there isn't a success, that
`let` already has its answer.**

```
fun dimensions(width, height) =
  let
    Some(w) <- String.to_int(width)
    Some(h) <- String.to_int(height)
  in
  Some(Pair(w, h))

main = [dimensions("3", "4"), dimensions("?", "4"), dimensions("3", "?")]
```

`midnite run` prints `[Some(Pair(3, 4)), None, None]`. If the width is not
a number, the block gives `None` without reading the height. If both are
numbers, the expression after `in` gives the answer. Its type is
`Option<Pair<Int, Int>>`, though each step gives an `Option<Int>`.

| Binding | What it asks of the right side | On failure |
|---|---|---|
| `answer = read()` | Nothing. `answer` is the whole value, even an `Err` | Go on |
| `Unit = step()` | The whole value is [`Unit`](#unit) | No failure to pass on |
| `Some(x) <- parse()` | An `Option`. Bind what `Some` holds to `x` | Give this `let` `None` |
| `Ok(x) <- read()` | A `Result`. Bind what `Ok` holds to `x` | Give this `let` `Err(error)` |
| `Ok(Unit) <- write()` | A `Result` whose success holds `Unit` | Give this `let` `Err(error)` |
| `Ok(_) <- write()` | A `Result`. Ignore what `Ok` holds, whatever its type | Give this `let` `Err(error)` |

- **Work out each right side once, in order.** The first failure skips the
  rest of the bindings and the expression after `in`. It answers just this
  block, not the whole function. A call such as
  [`pair_results(f(), g())`](effects.md#fallible-bindings) works out both
  arguments before the call. To skip `g()` when `f()` fails, put the calls
  on the right of two successive `<-` bindings.
- **Give the answer explicitly.** Nothing adds a `Some` or an `Ok`:
  `let Some(n) <- String.to_int(text) in n` is an error. Each step and the
  expression after `in` must allow the same failure: all `Option`s, or all
  `Result`s with the same error type. Use [`Result.map_error`](library/Result.md)
  to change an error, or a `match` to say what a failure means.
- **The pattern must match every success.** It starts with the `Some` or
  `Ok` of the [standard library](#option-and-result), which can also be
  written `Option.Some` or `Result.Ok`. `Ok(Pair(x, Unit))` can match every
  success. `Ok(Some(x))` leaves out `Ok(None)` and is an error. A success
  need not give a name to anything; the names it does give follow the
  [ordinary rules](#patterns-in-a-let).
- **Only in a `let`, and only in place of `=`.** Write `<-` without a space
  between the two characters. It is not an operator: `n<-1` in an expression
  still means `n < -1`.

Here `divide_or_zero("?", 0)` gives `0`. The inner block gives `None`
without dividing by zero, and the outer one goes on to apply the default:

```
fun divide_or_zero(text, divisor) =
  let
    answer =
      let
        Some(n) <- String.to_int(text)
      in
      Some(n div divisor)
  in
  Option.with_default(answer, ~fallback = 0)
```

A fallible binding is short for a [`match`](effects.md#fallible-bindings),
not an effect. Where each step needs only the last answer, a pipeline with
[`and_then`](#chaining-an-option-or-a-result) does the same job.

## Operators

Arithmetic follows one rule: a plain operator takes `Int`s and gives an `Int`,
and the same operator with a dot takes `Float`s and gives a `Float`. Text and
lists have operators of their own: `<>` joins two [`String`s](#strings), `::`
puts an element in front of a [list](#lists) and `++` appends two lists.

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
| `==` `/=` | two values of one type that holds no function | `Bool` | Cannot be chained |
| `<` `<=` `>` `>=` | two `Int`s, two `Float`s, two `Char`s or two `String`s | `Bool` | Cannot be chained |
| `\|>` | a value and a call that takes it first | what the call returns | [What is on its right is a call](#the-pipe-operator) |
| `::` | an element and a list of its type | that list type | Groups from the right: `1 :: 2 :: []` |
| `++` | two lists of one type | that list type | Groups from the right, and with `::`: `a :: b ++ c` is `a :: (b ++ c)` |
| `<>` | `String` | `String` | Groups from the right |
| `+` `-` | `Int` | `Int` | |
| `+.` `-.` | `Float` | `Float` | |
| `*` `div` `mod` | `Int` | `Int` | |
| `*.` `/.` | `Float` | `Float` | |
| `-` (prefix) | `Int` | `Int` | Negates a `Float` when a `Float` literal follows it |
| `-.` (prefix) | `Float` | `Float` | |
| `^` | `Int` | `Int` | Groups from the right: `2 ^ 3 ^ 2` is `2 ^ 9` |
| `^.` | `Float` | `Float` | Groups from the right |
| call `f(…)`, field `value.field` | | | Bind tightest |

`if`, `let` and `fn` extend as far to the right as they can, so
`if c then 1 else 2 + 3` adds inside the `else` branch. A `match` or a
`handle` ends at its `end`, so `match … end + 3` adds to the whole `match`.

`<>` binds tighter than `::` and `++`, and all three sit between arithmetic and
the comparisons: `first <> separator :: rest` puts a joined `String` in front
of a list, `n + 1 :: rest` puts a sum in front of one, and
`a ++ b == c` compares the appended list. A [`|>`](#the-pipe-operator) sits
below those three and above the comparisons, so it passes on a whole sum or a
whole list, and what its call returns is compared.

Spellings from other languages are reported with the Midnite one: `/`, `//`,
`%`, `**`, `!=`, `&&`, `||`, `=>`, a `\` in front of a function's parameters
and a function type without parentheses, such as `Int -> Int`, are errors that
say what to write instead. So are `case … of` and `switch` for a `match`,
`data`, `enum` and `type alias` for a `type`, a guard on a branch, and
arguments written side by side, as in `Circle 1.0` or `Option a`. So are
`|`, `<|`, `$`, `>>` and `<<`, which are
[what other languages write for a pipe](#the-pipe-operator) or beside one.

The same goes for text and lists:

- single quotes and backticks around a string, `"""`, an escape that is not
  one, such as `\x41`, and a value put into a string with `${…}`, `#{…}` or
  `\(…)`;
- `?a` for the `Char` `'a'`, `''` or `'''` for a `Char`, and a range such as
  `'a'..'z'` for a pattern;
- `+`, `+.`, `^` or `++` between two `String`s, `<>` or `+` between two lists,
  and `<>` between two values that are not `String`s, where `/=` was meant;
- `[1; 2]`, a comma after the last element, `[first | rest]`, a list
  comprehension, `x : xs`, `[first, ...rest]`, `a @ b` and `1..5`;
- `list[0]`, and a list beside a function or a constructor, as in
  `sum [1, 2]`;
- `[Int]` and `List(Int)` for the type `List<Int>`, `type Option(a)` for
  `type Option<a>`, a type variable with a
  quote, `'a`, the types `Character`, `Rune`, `Str`, `Text`, `Array` and `Vec`,
  and the
  constructors `Nil` and `Cons`.

### Comparing

`==` and `/=` compare two values of one type:

- Two values of a declared type are equal when the same constructor built
  them from equal parts. That goes for `Bool` and for types inside types, so
  `Some(Circle(1.0)) == Some(Circle(1.0))` is `True`.
- Two `String`s are equal when they hold the same characters in the same
  order, and two lists when they have the same length and equal elements in
  the same order.
- A `NaN` is not equal to itself, on its own or inside another value.
- **A function cannot be compared, and neither can a value of a type that
  holds one:** a type with a constructor that carries a function, directly or
  through another type, and a type applied to one, such as
  `Option<(Int) -> Int>` or a list of functions. The error names the
  constructor. Everything else works on such a type, `match` included.

`<` `<=` `>` `>=` compare two `Int`s, two `Float`s, two `Char`s or two
`String`s and nothing else. Two [`Char`s](#characters) are ordered by their
numbers, and two `String`s by
[the first characters in which they differ](#the-order-of-a-string). A
declared type has no order, and neither have `Bool` and a list. To order two
values of a declared type or two lists, take them apart with `match` and
compare what is inside.

What is compared is either known by the end of the declaration the comparison
is written in, or it is a type that the `fun` around the comparison is
generic in, and the comparison then gives that function a
[constraint](#constraints):

```
fun zero?(n) = n == 0                            # (Int) -> Bool: `0` is an Int
fun max(a : Int, b) = if a > b then a else b     # (Int, Int) -> Int
fun max(a, b) = if a > b then a else b           # (a, a) -> a where a : Comparable
fun empty?(tree) = tree == Leaf                  # (Tree<a>) -> Bool where a : Eq
fun same?(x : a, y : a) = x == y                 # error: the signature has to say `where a : Eq`
main = None == None                              # error: nothing says what `a` is in `Option<a>`
```

A `match` needs to know none of this:
`match tree with | Leaf -> True | _ -> False end` works for every tree and
asks nothing of what the tree holds.

### The order of a `String`

`<` and the three beside it compare two `String`s, as they compare two
[`Char`s](#characters):

```
fun first_of(a, b) = if a < b then a else b

fun small?(c) = 'a' <= c and c <= 'z'

fun snake_case?(name) =
  match String.to_list(name) with
  | [] -> False
  | first :: rest ->
      (small?(first) or first == '_')
        and List.all?(rest, fn (c) -> small?(c) or Char.digit?(c) or c == '_')
  end

main =
  Pair(
    [
      first_of("pear", "peach"),
      first_of("Zebra", "apple"),
      first_of("a", "ab")
    ],
    [snake_case?("total_2"), snake_case?("2nd"), snake_case?("Total")]
  )
```

`midnite run` prints
`Pair(["peach", "Zebra", "a"], [True, False, False])`, and `midnite check`

```
fun first_of(a : a, b : a) : a where a : Comparable
fun small?(c : Char) : Bool
fun snake_case?(name : String) : Bool
main : Pair<List<String>, List<Bool>>
```

- **`String` meets [`Comparable`](#constraints),** beside `Int`, `Float`
  and `Char`. `<`, `<=`, `>` and `>=` work on two of them, and a function
  that is generic in what it compares takes them.
- **Two `String`s are ordered by their first difference.** Their characters
  are compared in turn, as two `Char`s are, by their numbers, and the first
  two that differ decide. A `String` that is the start of another comes
  before it:
  `"" < "a"` and `"a" < "ab"`.
- **It is not the order of a dictionary.** Every capital comes before every
  small letter, so `"Zebra" < "apple"`, and an accented letter comes after
  `z`. The order that the readers of one language expect takes Unicode's
  tables and the name of that language, and will be a function in a
  library.
- **It agrees with `==`.** Two `String`s are equal exactly when neither
  comes before the other, and nothing is normalised for either.
- **It is the same order on every backend.** It goes by the numbers of the
  characters and never by the units that a `String` is stored in.
- **Nothing else gets an order.** A `Bool`, a list and a declared type have
  none, and that goes for a `List<Char>` and a `List<String>`.

### The pipe operator

`|>` passes the value on its left to the call on its right, as the first
argument of that call:

```
fun even?(n) = n mod 2 == 0

main =
  List.range(1, ~through = 10)
  |> List.filter(even?)
  |> List.take(~count = 3)
  |> List.map(Int.to_string)
  |> List.join(~separator = ", ")
```

`midnite run` prints `2, 4, 6`. Without the pipe the same calls nest, and
read from the inside out:

```
main =
  List.join(
    List.map(
      List.take(List.filter(List.range(1, ~through = 10), even?), ~count = 3),
      Int.to_string
    ),
    ~separator = ", "
  )
```

- **`value |> f(a, b)` means `f(value, a, b)`.** The value goes in front of
  the arguments that are written. A pipe is another way to write a call and
  nothing more: the types, the names of the arguments and what the program
  does are those of the call.
- **The function is worked out before the piped value.** By the usual
  [evaluation order](#evaluation-order), `read() |> choose()(extra())` is
  `choose()(read(), extra())`: first `choose` runs, then `read`, then
  `extra`, then the function that `choose` returned. To read first, write
  `let input = read() in input |> choose()(extra())`.
- **What stands on the right is a call, with its parentheses:**
  `numbers |> List.length()`. A function is called with parentheses here as
  everywhere, and a name without them is the function as a value, so
  `numbers |> List.length` is an error that says to write `List.length()`.
  So is an `fn` on the right, and anything else that is not a call.
- **Anything that can be called can be piped into,** by the one rule: a
  `fun` of the file or of another module, a parameter or a value that holds
  a function, and a [constructor](#constructors) that carries data without
  names, so that `n |> Some()` is `Some(n)`.
- **The value is always the first argument.** `10 |> adder(3)` is
  `adder(10, 3)`, an error where `adder` takes one argument, and never
  `adder(3)(10)`: the function that `adder(3)` returns is called with its own
  parentheses, `10 |> adder(3)()`. Nothing marks another place for the value
  to go to, and a `_` among the arguments is an error that says so. A value
  that is not the first argument of the next call gets a name in a `let`, or
  the call is written out.
- **An argument with a name is given by name, as in any call.**
  `numbers |> List.take(~count = 3)` is the call
  `List.take(numbers, ~count = 3)`, and `numbers |> List.take(3)` is the
  error that `List.take(numbers, 3)` is. A piped call names its function, so
  [the names](#named-arguments) are checked wherever they are in a call that
  is written out.
- **The value takes the place of a parameter without a `~`.** So nothing is
  piped into a function whose first parameter has a `~`, into a function
  without parameters, or into a constructor that
  [names its data](#named-data), which is given by name.
- **`|>` binds more loosely than the operators that make a value and more
  tightly than the ones that ask about one.** It has a row of its own in the
  [table](#operators), between the comparisons and `::` and `++`:

  ```
  a + b |> Int.to_string()            # pipes the sum
  first :: rest |> List.reverse()     # reverses the whole list
  numbers |> List.length() == 3       # compares what the call returns
  not numbers |> List.empty?()        # not (numbers |> List.empty?())
  x == y |> f()                       # x == (y |> f())
  ```

- **It groups from the left:** `a |> f() |> g()` is `g(f(a))`.
- **An operator that binds more tightly takes the call with it.**
  `numbers |> List.length() + 1` pipes into `List.length() + 1`, which is
  not a call, so it is an error that says to put the pipeline in
  parentheses: `(numbers |> List.length()) + 1`.
- **A pipeline is written over as many lines as it needs.** Whitespace is
  not significant, and no expression starts with `|>`, so a line that begins
  with one goes on with the expression above it. That is the habit, and not
  a rule: `|>` at the end of a line means the same.
- **`if`, `let` and `fn` extend as far to the right as they can,** past a
  `|>` as past any other operator. A pipe that follows one belongs to its
  last part:

  ```
  if ready then numbers else []
  |> List.map(double)                 # else ([] |> List.map(double))
  ```

  To pipe the whole `if`, put it in parentheses. A `match` or a `handle`
  ends at its `end`, so `match … end |> f()` pipes the `match`.
- **`|>` is one token.** In a branch of a `match` or `handle`, a line that
  starts with `|>` goes on with the body of the branch, and one that starts
  with `|` is the next branch.
- **Types are settled in reading order,** as everywhere: the value first,
  then the arguments. The parameter of an `fn` in a later step has its type
  from the value that reaches it, as in
  `users |> List.map(fn (user) -> user.name)`.
- **An error speaks of what is written.** A value that does not fit the
  first parameter is reported at the value: "the value before a `|>` is the
  first argument of `List.take`, which must be a List<a>, but this is an
  Int". A call with too many arguments or too few says how many the function
  takes and where the ones it got are: "`List.length` takes 1 argument, but
  this call passes 2: the value before the `|>` and 1 between the
  parentheses". Where a message counts, as in "argument 2 of `pad`", it
  counts the way the function declares its parameters, and the value before
  the `|>` is argument 1.
- **The JavaScript is that of the call:** `f(value, a, b)`. A function that
  calls itself through a pipe as the last thing it does is
  [a loop](#javascript-output), like one that calls itself directly.

What other languages write for a pipe, or for the operators that go with
one, is an error that says what to write here:

| Written | What the error says |
|---|---|
| `numbers \| List.map(f)` | `\|` is not an operator: write `\|>` to pass a value to a function, or `or` between two `Bool`s |
| `x \| > f()` | To write `\|>`, without a space |
| `f <\| x`, `f $ x` | To write the call with its parentheses, as in `f(x)` |
| `f >> g`, `f << g` | That it is not an operator, and that no operator makes one function of two: write `fn (x) -> g(f(x))`, or pipe a value through both, `x \|> f() \|> g()` |
| `numbers.map(f)` | To write `List.map(numbers, …)`, or to pipe the value into the call, `numbers \|> List.map(…)` |
| `x \|> f(a, _)` | That `_` does not mark where the value goes: it is always the first argument |

- **A `|` that follows a value is this error wherever nothing reads it.** In
  a `match` it starts the next branch, whatever was meant by it, unless
  parentheses or the arguments of a call are open around it, and in a list
  it is [what a list says](#operators) about `[first | rest]`.
- **A method gets the call it stands for,** with the arguments that the
  function takes: `numbers.take(2)` is told to write
  `List.take(numbers, ~count = …)` or `numbers |> List.take(~count = …)`.
  A chain of methods is told about its first.
- **`>>` and `<<` between numbers,** where other languages shift the bits of
  one, are not operators either, and that error has nothing to suggest.
- **A `$` is read this way where a space or the end of the line follows
  it.**
- **A `_` is this error where it is a whole argument of the call on the
  right of a `|>`,** with or without a name: `x |> f(a, _)`,
  `x |> f(~count = _)`. Anywhere else a `_` used as a value is the error it
  always was.

## Modules

A program can span files. Each file is a module: it says what it exposes, and
other files import it by name.

```
# Shape.nite
module Shape exposing (Shape(..), area)

type Shape =
  | Circle(Float)
  | Rectangle(Float, Float)

fun area(shape) =
  match shape with
  | Circle(radius) -> 3.0 *. radius *. radius
  | Rectangle(width, height) -> width *. height
  end
```

```
# report.nite
import Shape exposing (Shape(..))

main = Float.round(Shape.area(Circle(2.0)))
```

`midnite run report.nite` prints `12`. `Float` is a module of the
[standard library](#the-standard-library) that every file has without an
import.

A module can be in a directory, which puts a dot in its name, and an import
can give a module another name. With `Shape.nite` moved to `Geometry/Shape.nite`,
where its header says `module Geometry.Shape exposing (Shape(..), area)`,
the report reads:

```
# report.nite
import Geometry.Shape as Shape exposing (Shape(..))

main = Float.round(Shape.area(Circle(2.0)))
```

### Files and modules

- **A file is a module.** One that can be imported starts with a header,
  `module Name exposing (…)`, and its declarations run to the end of the
  file. Nothing closes a module: there is no `end`. A file holds one module,
  and modules do not nest.
- **A module has the name of its file.** `Shape` lives in `Shape.nite`, and the
  compiler checks that the header and the file agree. The case of the letters
  counts on every system: `shape.nite` is not the module `Shape`, also where
  the file system would open it under that name.
- **A dot in the name of a module is a directory.** `Geometry.Shape` lives in
  `Geometry/Shape.nite`, its header says `module Geometry.Shape exposing (…)`,
  and the case of each directory counts as the file's does. The name is a
  path and nothing more: the module is not inside a module called
  `Geometry`, and the two see no more of each other than any two modules do.
  A file `Geometry.nite` can be there beside the directory.
- **A file with no header is a script.** It can import modules, nothing can
  import it, and it has to define `main`. Every program written before
  modules is a script.
- **The entry is the file the command names,** as in
  `midnite run report.nite`. No file name is special, `Main.nite` included.
- **An imported module is looked for from the directory of the entry file,**
  unless it has the name of a standard module. There is no project file and
  no search path. The name is the whole path from there, whichever file
  writes the import: `Geometry/Shape.nite` imports the file beside it as
  `Geometry.Point`, and `Point` would be `Point.nite` beside the entry.
- **An entry with dots in its name is that many directories down.**
  `midnite run Geometry/Demo.nite`, on a file that says `module Geometry.Demo`,
  looks for the other modules from the directory that holds `Geometry`. The
  path that the command is given ends the way the name says, so
  `src/Geometry/Demo.nite` is fine, and `Demo.nite` from inside `Geometry` is an
  error that says how to name the file.
- **Only the files that the entry reaches are read.** A broken file that
  nothing imports does not stop a build.
- **The names of the standard modules are reserved:** `Int`, `Float`,
  `String`, `Bool`, `List`, `Char`, `Option`, `Result`, `Pair`, `Unit`, `Cli`,
  `Console`, `File` and `Task`. A program cannot have a module with one of these
  names, or with a name that starts with one of them and a dot, such as
  `List.Extra`.
  Only `Bool` has no [module](#the-standard-library) yet.

### Imports

```
import Shape
import Palette exposing (Colour(..), Swatch, mix)
import Geometry.Angle
import Geometry.Point as Point exposing (Point)
```

- **`import Shape`** makes what `Shape` exposes available under the module's
  name, as in `Shape.area`. It puts no other name in scope.
- **A module with dots in its name goes by the whole name:**
  `Geometry.Angle.degrees`. The last part is not a name for it, and
  `Angle.degrees` is an error that says what to write.
- **`as`** gives the module another name in this file, and that is then its
  only name here: after `import Geometry.Point as Point` the file writes
  `Point.origin`, and `Geometry.Point.origin` is an error. Any module of a
  program can be given one, with dots in its name or without, and a module
  [that every file has](#names-in-scope-without-an-import) cannot. Another
  file is free to call
  the same module something else.
- **The other name is one that means nothing else.** It cannot be the name
  the module has already, the name that another import of the file gives,
  the name of a standard module, or the name of a module of the program,
  whether the file imports that module or not.
- **`as` and `exposing` can stand on one import,** in that order.
- **`exposing`** lists the names to use without the module's name in front.
  The others stay available with it, and so do the listed ones. In the list a
  lowercase name is a value, function or operation. A capitalised name is
  a type or an [effect group](#invocation-requirements). A type followed by
  `(..)` comes with all of its constructors. A constructor cannot be listed
  on its own.
- **An import can list a group, its operations, or both.** `File` exposes
  `Read(..)` with the operations `read` and `list`. These imports give the
  following names, **in addition** to `File.Read`, `File.read` and `File.list`:

  | Import | Names available without `File.` |
  |---|---|
  | `import File` | none |
  | `import File exposing (Read)` | `Read` |
  | `import File exposing (read)` | `read` |
  | `import File exposing (Read, read)` | `Read`, `read` |
  | `import File exposing (Read(..))` | `Read`, `read`, `list` |

- **Imports come first:** after the header and before the first declaration,
  with one `import` for each module. A [test import](#test-imports) goes
  here too, and brings a module into scope only in the tests of this file.
- **A module is imported before its name is used.** `Shape.area` is an error
  in a file that does not import `Shape`, also when a module that the file
  does import imports `Shape` itself. The imports of a file list everything
  it depends on, except the modules that
  [every file has](#names-in-scope-without-an-import).
- **An import that is not used is not an error.**
- **Left out:** an import of everything a module exposes, `hiding`, a new
  name for one of the names an import lists, and a module that exposes what
  another one declares. The reasons are in [decisions.md](decisions.md).

### Qualified names

| Where | Example |
|---|---|
| A value or a function | `Shape.area(shape)`, `Shape.unit` |
| A constructor in an expression | `Shape.Circle(1.0)` |
| A constructor in a pattern | `\| Shape.Circle(radius) -> …` |
| A type | `fun describe(shape : Shape.Shape) : String` |
| An effect group and an operation | `fun stamp() uses Clock.Time : Int = Clock.now()` |
| A name of a module in a directory | `Geometry.Shape.area(shape)`, `Geometry.Shape.Circle(1.0)` |

- **There are no spaces around the dot.** `Shape.area` is one name, the way
  `1.5` is one number, and `Shape . area` is an error.
- **A capitalised name directly before a dot is always a module,** or part
  of the name of one, and never a type, constructor or effect group. The
  module is everything before the last dot: `Geometry.Shape.Circle` is the
  `Circle` of `Geometry.Shape`.
- **The module is written the way the file knows it:** under the name its
  import gives it with `as`, and otherwise under its whole name.
- **Module names are a namespace of their own.** One appears only before a
  dot and after `module` and `import`. So after
  `import Shape exposing (Shape)` the type is `Shape` and the function is
  `Shape.area`.
- **A module does not qualify its own names.** Inside `Shape.nite` the function
  is `area`, and `Shape.area` is an error. So is `Geometry.Shape.area` inside
  `Geometry/Shape.nite`.

### Clashes

The [no-shadowing rule](#expressions) reads across modules like this:

- **A qualified name never clashes.** `import Shape` puts no `area` in scope,
  so the file can still declare an `area` of its own, or name a parameter
  `area`.
- **A name imported unqualified counts as a top-level name of the file.**
  Nothing in the file can define it again: not a declaration, a parameter, a
  local value or a name in a pattern. The same goes for a type or group that
  an import lists, and for the constructors or operations that come with
  `(..)`. A type and a group cannot have the same name.
- **A clash is an error where the second name enters scope:** at the second
  of two imports that list it, or at the declaration that repeats an imported
  name. It does not wait for the name to be used.
- **A constructor belongs to one type within a module.** Two modules can each
  have a `Leaf`. In one file an unqualified `Leaf` means one of them, and the
  other is written with its module.

### What a module exposes

```
# UserId.nite
module UserId exposing (UserId, from_int, to_int)

type UserId = UserId(Int)

fun from_int(n) = UserId(n)

fun to_int(id) =
  match id with
  | UserId(n) -> n
  end
```

- **Everything is private unless the header lists it.** A name that is not
  listed cannot be imported, and cannot be reached with the module's name.
- **Every exposed name is listed.** There is no `exposing (..)` for a whole
  module.
- **A module exposes what it declares.** A name that it imports cannot be in
  its header.
- **A type is exposed with all of its constructors or with none.**
  `exposing (Shape(..))` exposes the type and every constructor.
  `exposing (UserId)` exposes the name alone, which makes the type opaque:
  another module can write it in an annotation and pass its values along, and
  can neither build one nor take one apart, nor read or update a
  [field](#fields) of one.
- **An effect group is exposed with all of its operations or kept private.**
  Write `module Clock exposing (Time(..))`. Unlike an [import](#imports),
  a header cannot list `Time` alone or list an operation separately.
- **Outside its module, a `match` on an opaque type** can use only a name or
  `_`.
- **An opaque type keeps `==` outside its module.** Whether a type will be
  able to give that up is an [open question](decisions.md).
- **Exposed functions need no annotations.** Imports cannot form a cycle, so
  every type of a module is known before anything that imports it is checked.
- **An exposed signature mentions only exposed types and groups.** This
  applies to values, functions, operations and the data of exposed
  constructors. It includes requirements on callbacks and returned functions
  and groups in a `fits` bound, even when inferred. A group used only inside
  the definition can stay private. For example, passing a callback that has
  to be pure to [`ignore`](#bounds-on-effect-variables) does not put `Time`
  in the signature.

### `main` in a module

- **Any module can define a `main`,** and it is never a function.
- **A module with a header lists `main` to be run.** `midnite run App.nite`
  needs `main` in the exposing list of `App`.
- **No module can use another module's `main`:** neither `App.main` nor
  `import App exposing (main)`.
- **`midnite check` and `midnite build` need no `main`** in a file that has a
  header. A script needs one for every command.
- **`main` follows the rule for exposed types.** If it is a `Report`, the
  header lists `Report` as well.
- **Importing a module that has a `main` computes it,** like any other value
  of that module. It never launches a [command-line program](#command-line-programs).

### The program as a whole

- **Imports cannot form a cycle.** A cycle is a compile error at the import
  that closes it, and the message gives the whole path: `App` imports
  `Shape`, `Shape` imports `Style`, `Style` imports `App`. Two types in
  different modules therefore cannot mention each other, and two functions
  cannot call each other across modules. They share a module, or what they
  share moves to a third.
- **A top-level value is computed once, before anything that needs it,** and
  the values of a module before those of a module that imports it. Every
  value of every module the program reaches is computed, used or not. The
  order among modules that do not depend on each other is not promised. The
  standard library has no value that could stop a program, so whether one of
  its modules is loaded [is the backend's business](#javascript-output).
- **Each phase covers the whole program before the next starts, and the
  first error ends the run.** Files are read and parsed as the imports are
  followed, in the order they are written and depth first. A module that is
  not found, a name that differs from its file, a cycle and a syntax error
  therefore all come before any type error.
- **There are no warnings.** What the compiler reports is an error, and what
  is not one is not reported: an [import](#imports) that is not used, or a
  [predicate](#predicates) whose name has no `?`.
- **An error names its own file** and shows the line from that file. A type
  error is always about one file: no type is inferred across modules, so
  another module contributes a finished signature and nothing else.

### How types are printed

A type, constructor or effect group is printed the way the file being
reported on would write it:

- bare, if the file declares it, if an import lists it, if it is built in or
  if every file has it: `Shape`, `List<Int>`, `Option<Float>`;
- with its module in front otherwise, under the name the file calls the
  module: `Shape.Shape` after `import Geometry.Shape as Shape`, and
  `Geometry.Shape.Shape` after `import Geometry.Shape`;
- with the whole name of its module in front, in a file that does not import
  the module and has a value of the type from a function of another one.

This holds for `midnite check`, for every type in an error, for the
constructors in a [coverage](#every-case-is-covered) message, as in "nothing
matches `Shape.Rectangle(_, _)`", and for what `midnite run` prints, which
goes by the entry. Two different types never print alike, which is why the
name that `as` gives cannot be the name of another module of the program.

- `midnite check Shape.nite` prints the declarations of that file and of no
  other, the private ones included.
- `midnite run` prints a value of an opaque type as it was built,
  constructors and all, as in `UserId.UserId(7)`. That is the tool's view; no
  program can observe it.

### Not part of modules

Packages and a project file; several modules in one file, and modules inside
modules; signatures and functors as in OCaml; compiling a module separately
or keeping what was compiled, so the whole program is compiled on each run;
one output file for a whole program, and one shared module for the `$`
helpers; and foreign functions that a program declares.

## Doc comments

A comment that starts with `##` is a doc comment. It says what a module or
a declaration is for, to someone who uses it, and the compiler keeps it
with what it documents. A `#` comment is for someone who reads the code,
and is dropped.

````
## Shapes in the plane, and how large they are.
module Shape exposing (Shape(..), area)

## A shape: a `Circle` with its radius, or a `Rectangle` with its width and
## its height.
type Shape =
  | Circle(Float)
  | Rectangle(Float, Float)

## The area of a shape.
##
## The area of a circle is worked out with 3.14159 for pi.
##
## ```
## Shape.area(Shape.Rectangle(2.0, 3.0)) == 6.0
## ```
fun area(shape) =
  match shape with
  | Circle(radius) -> 3.14159 *. radius *. radius
  | Rectangle(width, height) -> width *. height
  end
````

`midnite docs` writes [the reference of a module](#generated-documentation)
from the doc comments in its source. An editor that shows the doc of a name
is not built, and will be given the same text.

- **Each line of a doc comment starts with `##`,** after any indentation,
  and then comes a space or the end of the line. The text of the line is
  what follows that space, without the blanks at its end.
- **Exactly two.** Three `#` or more start a plain comment, so a row of them
  is still a comment, and so is a doc comment with a `#` put in front of
  each of its lines.
- **A doc comment is the lines that follow one another,** each on a line of
  its own.
- **It stands directly above what it documents:** the declaration starts on
  the line after its last line. No empty line and no `#` comment comes
  between the two, and so two doc comments never stand above one
  declaration. A `#` comment can stand above a doc comment.
- **The doc of a module stands directly above its header,** the `module`
  line, and has no marker of its own. It is the first thing in its file but
  for `#` comments.
- **A `type`, an `effect`, an operation, a `fun`, a
  [`foreign fun`](#foreign-functions) and a top-level value each carry one,**
  `main` included, whether the header exposes the declaration or not.
  The doc of what a module keeps to itself is there for whoever works on
  the file.
- **A file without a header has no doc of its own.** A doc comment at the
  top of a script documents its first declaration, if it stands directly
  above it. What a script is for is said in a `#` comment.
- **Nothing else carries one:** not an `import`, not a declaration of a
  `let` block, and nothing inside an expression. A
  [constructor and a name of its data](#a-doc-comment-on-a-constructor) will,
  and do not yet.
- **The text is Markdown,** as CommonMark defines it.
- **The first paragraph is the summary:** the lines up to the first empty
  one. The first line of a doc comment has text, and so has the last.
- **A code block stands between two lines of three backticks,** or of more,
  or of as many `~`, and what follows the first of them on its line says
  what the block holds. One that is still open where the doc comment ends
  is an error. A block that says nothing about what it holds is a list of
  [examples](#examples-in-a-doc-comment).
- **There are no tags.** Outside a code block, a line that starts with `@`
  and a lowercase letter, such as `@since 0.1.0`, is an error. It is kept
  free for them.
- **A type with its arguments stands between backticks.** Markdown takes the
  `<a>` of a `List<a>` for HTML, which
  [a page of the reference leaves out](#generated-documentation). So
  outside a code block and outside backticks, a capitalised name with a `<`
  and the start of a type directly after it is an error.
- **Nothing else in the text is checked.** A name between backticks is code
  like any other, and a name there that nothing declares is not an error.
  Only an example is read as Midnite.
- **A doc comment is no part of what a program means.** It changes no type
  and nothing in the output of a build.
- **This is the one place where an empty line counts.** A comment has always
  ended where its line does, and a doc comment is lines in the same way.
  Layout still never chooses between two meanings: with the empty line the
  file is an error, and without it the doc belongs to the declaration below.

A doc comment that documents nothing is an error, and so is one whose text
is not what the rules above say:

| Written | What the error says |
|---|---|
| `##text` | That a space follows the `##` of a doc comment: write `## …`, or `#` alone for a comment that is not one |
| `one = 1 ## one` | That a doc comment stands on lines of its own: move it to the line above the declaration, or write one `#` for a comment after code |
| An empty line or a `#` comment below it | That it is not directly above a declaration: remove the line after it, or start its lines with one `#` |
| One at the end of a file | That it documents nothing, since the file ends after it |
| One above an `import` | That an `import` has no doc comment, and that the one of a module stands directly above its header |
| One above a declaration of a `let` block | That a doc comment is for what a file declares at its top level |
| One above a constructor, or above a name or a type of its data | That it has no doc comment of its own yet: say it in the doc comment of the type |
| One anywhere else, as inside an expression | That it is not above a declaration, and what a doc comment documents |
| `##` and nothing more | That it has no text: the first line is a sentence that sums up what it documents |
| An empty `##` as its first line or its last | That a doc comment starts with text, or ends with it: remove the empty line |
| `## @since 0.1.0` | That a doc comment has no tags yet: say it in a sentence, or put another word first |
| `## Gives a List<a>.` | That the type is not between backticks, where Markdown takes a `<` and what follows it for HTML: put backticks around the type |
| A code block that is not closed | That a code block in a doc comment ends with a line of three backticks, at the line it starts on |

Where a doc comment stands is checked before its text, and a file stops at
its first error, as everywhere.

### Examples in a doc comment

An example is a line of Midnite in a doc comment that says something true
about what the comment documents:

````
## The first `count` elements, or the whole list when it has no more.
##
## ```
## List.take([1, 2, 3], ~count = 2) == [1, 2]
## List.take([1, 2, 3], ~count = 5) == [1, 2, 3]
## List.take([1, 2, 3], ~count = 0) == []
## ```
fun take(list : List<a>, ~count : Int) : List<a> =
````

- **An example is an expression of type `Bool`, and it is `True`.** Most are
  a call, `==` and what the call gives. One that asks a question needs no
  `==`: `List.empty?([])`.
- **The examples of a doc comment are in a code block with nothing after its
  first three backticks,** one to a line. An empty line means nothing.
- **A line that starts with a blank goes on with the example above it,** so
  a long one takes as many lines as it needs:

  ````
  ## ```
  ## List.map([Ok(1), Err("lost")], fn (it) -> Result.map(it, Int.to_string))
  ##   == [Ok("1"), Err("lost")]
  ## ```
  ````

  An example starts at the start of its line, then, and a line with blanks
  in front and no example above it in its block is an error.
- **A block that is indented is read without that indentation,** as Markdown
  reads it: what counts is where a line starts under the backticks that
  open its block. So a block can stand in a list.
- **A block that says what it holds is shown and not checked:**
  ```` ```midnite ```` for a piece of a program, such as a declaration, and
  ```` ```text ```` or the name of another language for anything else.
- **An example is written the way a file that uses the module writes it.**
  It sees what [every file has](#names-in-scope-without-an-import), and the
  module that it documents as a plain `import` of it gives it, under its
  whole name. So a function has its module in front, `Shape.area`, and so
  has a constructor that no default brings, `Shape.Circle`. It sees no other
  module of the program yet, not even one that its own module imports.
- **[`midnite docs`](#generated-documentation) checks the type of every
  example on the pages that it writes,** and a mistake in one is reported
  like any other, at its place in the doc comment. An example that calls a
  function in a way the function no longer takes does not get into a
  reference.
- **Only what a module exposes has examples.** No file outside the module
  can name what it keeps to itself, so an example in the doc comment of such
  a declaration is an error, and not a line that nothing checks. A piece of
  code there says what it holds, as ```` ```midnite ```` does. A script
  exposes nothing, so an example in a doc comment of one is an error too.
  `midnite docs` does not take a script, and `midnite test` reports it.
- **`midnite check`, `midnite build` and `midnite run` do not read
  examples.** An example can mention a module that its own module does not
  import, and the files that a program is made of do not depend on its
  comments.
- **[`midnite test`](#running-tests) runs the examples of a program**
  alongside its named tests, and says which of them is not `True`.

A mistake in an example is the mistake that the same line would be in a file
that imports the module, and the message is the same, with these
differences:

| Written | What the error says |
|---|---|
| `Shape.area(Shape.unit)`, which is a `Float` | ``an example in a doc comment is `True`, but this is a Float``: write what the expression gives after `==`, or name what the block holds if it is not a list of examples |
| A first line of a block that starts with a blank | `this line goes on with an example, and no example is above it`: an example starts at the start of its line |
| An example above `fun scale`, which `Temperature` does not expose | ``this example is in the doc comment of `scale`, which `Temperature` does not expose``: list it in the header, or name what the block holds |
| An example above `fun twice` in a script | ``this example is in the doc comment of `twice`, and a script exposes nothing``: give the file a header that lists `twice`, or name what the block holds |
| `Shape.area(` | What a file says of an expression that is cut short, with `the end of the example` in place of the end of the file |
| `area(Shape.unit) == 1.0` | That there is no function named `area` in scope, and that `Shape` exposes `area`: write `Shape.area`. Nothing is said of an import, since an example has none to change |
| `Circle.area(Circle.unit) == 1.0` in a doc comment of `Geometry.Circle` | That an example writes the whole name of a module: write `Geometry.Circle.area` |
| `Drawing.width == 2` in a doc comment of `Shape` | That the module `Drawing` is not imported: an example sees only the default imports and the module that it documents, `Shape` |
| `List.first([]) == None` | What a file says of a comparison whose type is not known, with `nothing in this example says` in place of the name of a declaration |

## Generated documentation

`midnite docs` writes the reference of a module from its
[doc comments](#doc-comments) and from what the type checker knows:

```
midnite docs Shape.nite -o reference
midnite docs --library -o reference
```

- **`midnite docs FILE -o DIR` writes a page for the module in `FILE`** and
  one for every module of the program that it reaches through its imports,
  as `midnite build` writes a JavaScript module for each, and an index that
  lists them with their summaries. The modules of the standard library are
  not among them.
- **`midnite docs --library -o DIR` writes the reference of the standard
  library,** which is inside the compiler, so it is the reference of that
  compiler's library.
- **`-o DIR` says where the pages go,** each under the name of its module,
  as in `Geometry.Shape.html`, beside an `index.html`. The command has no
  place of its own to write to, so the option is always there, and a
  directory that is not there is made. A dot in the name of a module is no
  directory here: every page is beside the index.
- **A script has nothing to document:** it exposes nothing, and
  `midnite docs` on one is an error.
- **The program has to compile.** An error in it is reported as
  `midnite check` reports it, and nothing is written.
- **Its [examples](#examples-in-a-doc-comment) have to be right too.** The
  command checks the type of every example on the pages before it writes
  the first of them, and a mistake in one is reported the same way. It runs
  none of them.
- **A page shows what the module exposes and nothing else:** its doc, a list
  of the names with the summary of each, and then each name of its header,
  in the order of the header, as `midnite check` prints its declaration and
  with its doc below. A name with no doc comment is shown with its
  declaration alone.
- **A type that is exposed without its constructors is shown without
  them:** `type UserId`, and nothing after the name.
- **An effect group is followed by its operations** in declaration order,
  each with its own doc comment and its signature as a caller sees it, as
  in `fun now() uses Time : Int`.
- **A [foreign function](#foreign-functions) is shown as a `fun`,** which is
  what it is to whoever calls it: `fun round(x : Float) : Int`.
- **The types on a page are written the way the module's own file writes
  them,** as `midnite check` does for that file.
- **A page is HTML, or Markdown with `--format markdown`,** in files that
  end in `.md`. A doc comment is Markdown already, so the second is the text
  as it was written, under the declarations.
- **In HTML, a name between backticks is a link** when it is exactly the
  name of something that the reference documents: a name with its module in
  front, `List.map`, the whole name of a module, `Geometry.Shape`, or, on
  the page of its own module, `map`. Any other code between backticks is
  shown as code, and so is a name of the standard library in the reference
  of a program, which has no page for it.
- **HTML that is written in a doc comment is left out of an HTML page.** A
  reference can be of code that its reader did not write.
- **No module of a reference is named `Index`,** or anything else that
  differs from `index` only in case: its page would be the index where a
  file system ignores case. That is an error that says to give the module
  another name, and so are two modules whose names differ only in case.

What the command says when it writes nothing:

| Run | What the error says |
|---|---|
| `midnite docs notes.nite -o reference`, on a file without a header | `notes.nite has no header, so it is a script and exposes nothing to document` |
| `midnite docs -o reference` | `name the file of the module to document, or write --library for the standard library` |
| `midnite docs Shape.nite --library -o reference` | `--library writes the reference of the standard library, and takes no file` |
| `midnite docs Index.nite -o reference` | ``Index.html and index.html would be one file where a file system ignores case, and the second is the list of the modules; give the module `Index` another name`` |

## Tests and examples

An [example in a doc comment](#examples-in-a-doc-comment) shows what a
caller can write. A named test checks what the author of the file wants
to hold, including what no other file can see. Both are expressions that
must give `True`.

### Named tests

```
module Counter exposing (Count, zero, value)

type Count = Count(value : Int)
zero = Count(value = 0)

fun value(count) = count.value
fun advance(count) = Count(value = value(count) + 1)

test "advance adds one" = advance(zero) == Count(value = 1)
```

- **`test "name" = expression` goes at the top level of a module or
  script.** Put the tests at the end by convention. Their position changes
  nothing: each sees all the declarations of its file, even later ones.
  `test` is still an ordinary name in `fun test(n) = …` and `test = 1`.
- **The name is a string literal**, not blank, with no control character
  or line break. No two tests in a file have the same name after escapes
  are read. A test cannot be called, imported, exposed or given a doc
  comment. Write a comment about it with `#`.
- **A test sees the private names of its file**, here `advance` and the
  constructor `Count`. It can use its own `main`, never another module's.
  A script still needs a `main`. Use a `let` for setup: its names belong
  to that test alone.
- **A test must be pure and give a `Bool`.** Compare a result or match on
  it: `Err` can be the right answer. A test does not decide a declaration's
  type in the program, and all the usual rules for [inference](#type-inference)
  apply.
  For instance, `List.first([]) == None` leaves the element type unknown
  for `==`. Write `let xs : List<Int> = [] in List.first(xs) == None`.
- **No host answers operations in a test.** To test a command, call
  `Cli.run(main)` with [handlers](#handlers) for what the action needs,
  as in [the greeting](#the-console). For [concurrent jobs](#structured-concurrency),
  use `Task.simulate(fn () -> …)` with any other handlers **inside** the
  simulated job. Compare the returned data, including any state or trace.
  The [lifetime tests](../test/cli.t/tasks/lifetime.nite) check the order
  of cleanup without waiting for a real clock.

### Test imports

A test has the imports of its file. To bring a module into scope **only
in the tests of this file**, put a `test import` with the imports:

```
import Cli
import Indexer as Index
test import Task
test import Memory as M
```

- Use the module's name or the name `as` gives it, as in `M.with_sources`.
  A test import cannot list names with `exposing`. The usual rules for
  paths, aliases and one import per module apply.
- The [update command](../test/cli.t/index/Update.nite) uses the
  [in-memory file handlers](../test/cli.t/index/Memory.nite) this way.
  Such a helper is an ordinary module. It can even import the module
  under test: only the tests depend on the helper, not the module itself.
  Ordinary imports still cannot form a cycle.
- **Only `midnite test` follows test imports and checks named tests.**
  `check`, `build`, `run` and `docs` parse their syntax but do not resolve
  their names or check their types. No test, or module reached only through
  a test import, appears in the signatures, documentation or build.
  An ordinary `import` is still a dependency even if only tests use it.

### Running tests

```sh
midnite test test/cli.t/index/Update.nite
midnite test test/cli.t/index/Update.nite --list
midnite test test/cli.t/index/Update.nite --filter 'denied write'
midnite test test/cli.t/index/Example.nite --kind example
midnite test --library --check
```

- **`midnite test FILE`** takes a module or a script and follows ordinary
  imports. It runs each file's cases once. A script can have tests but no
  doc examples. Modules reached only by test imports contribute neither
  tests nor examples, and their own test imports are not followed. Name a
  helper as the entry to test it. **`midnite test --library`** tests the
  embedded standard library instead. A program's suite does not include
  the library's cases.
- **Every case has to pass the type checker before any is run**, even with
  a filter. `--check` stops there. `--list` shows names and locations
  instead of running the cases. Neither needs Node.js.
- **`--filter TEXT`** selects a case when its listed name contains `TEXT`,
  case sensitively. Names look like `test Counter: advance adds one` or
  `example Counter #1`. A script goes by its file name. `--kind test` or
  `--kind example` restricts the selection further. A selection that
  matches nothing is an error. With no selection, a program without tests
  or examples is reported as such and succeeds.
- Examples run first, by module name and in page order. Named tests follow,
  by module name and in source order, with a script last. The runner works
  through them one at a time. A case that gives `False` or
  [stops the program](#failures-at-run-time) fails the command but does not
  stop the next case. A failure initializing a loaded module or the script
  stops the whole run, before any case. The runner never launches `main`.

### When a case fails

A failure points at the expression that decided the result, through `let`,
the chosen branch of `if` or `match`, and the side of `and` or `or` that
settled the answer. A comparison shows its two sides:

```
Sums.nite:18:4: error: this example is `False`

 18 | ## Sums.total([]) == Sums.Sum(total = 0, count = 1)
    |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

left:  Sums.Sum(total = 0, count = 0)
right: Sums.Sum(total = 0, count = 1)
first difference: field count: 0 versus 1
```

The runner uses the values already computed, in the usual
[evaluation order](#evaluation-order). It never runs either side again
or evaluates a skipped expression. A call that gives `False` points to the
call, not a guess at what went wrong inside it. A runtime error says why
the case stopped, for instance `division by zero`. A failed named test
also shows a command to run it again with `--filter`.

As with `midnite run`, the tool can show constructors even of opaque types.
Large values are abbreviated. For a failed `==` the runner looks for the
first difference, counting elements, lines and characters from one. This
search is bounded and explains the result; it never decides it.

## The standard library

The standard library is written in Midnite and ships inside the compiler, so
there is nothing to install and its version is the compiler's.
[Its reference](library/index.md) has a page for each module. Every file has
[`Int`](library/Int.md), [`Float`](library/Float.md),
[`String`](library/String.md), [`Char`](library/Char.md),
[`List`](library/List.md), [`Option`](library/Option.md),
[`Result`](library/Result.md), [`Pair`](library/Pair.md) and
[`Unit`](library/Unit.md). The other modules, [`Cli`](library/Cli.md),
[`Console`](library/Console.md), [`File`](library/File.md) and
[`Task`](library/Task.md), need an
[import](#imports). A page has every type, group, operation and function
that its module exposes: how it is declared, what it gives, and examples
of it.

```
fun half(n) =
  if n mod 2 == 0 then Ok(n div 2) else Err(Int.to_string(n) <> " is odd")

main = List.range(7, ~through = 8) |> List.map(half)
```

`midnite run` prints `[Err("7 is odd"), Ok(4)]`, and nothing in the file
imports anything.

- **A module with a standard name is looked for in the standard library,**
  and nowhere else. The [names are reserved](#files-and-modules), `Bool`
  included: `Bool.negate(True)` is an error that says the module does not
  exist yet. `Int`, `Float`, `String`, `Char` and `List` are each a type and
  a module.
- **A function over a value lives in the module of its type.** Turning an
  `Int` into a `Float` is `Int.to_float`, not `Float.from_int`, and joining
  a list of `String`s is `List.join`. `List.range` and `Cli.program` are
  named for what they build instead. An operation belongs with its group:
  `Console.write_line`, not `String.write_line`. The functions that run
  jobs together are in `Task`, including `Task.map` over a list.
- **Every value after the first has a [name](#named-arguments).** What a
  function works on comes first, by position, and so does a function that
  it applies: `List.map(list, f)`. Every other value is given by name, so
  that a call says what each of them is: `List.take(list, ~count = 3)`,
  `List.join(words, ~separator = ", ")`,
  `String.starts_with?(url, ~prefix = "http")`,
  `List.range(1, ~through = 5)`. A call without the name is an error that
  says which name to write. `List.zip(names, ages)` works on two lists
  alike, and takes both by position.
- **A function that applies another passes on what it needs.** The same
  `List.map` takes `Int.to_string` and an operation. Its
  [`uses e`](#invocation-requirements) is empty for the first and the
  operation's group for the second.
- **The code of the library is written the way its calls are.** A function
  that a module keeps to itself names every value after the first as well:
  `partition_onto(tail, f, ~kept, ~others = head :: others)`. And a value
  that goes through two calls or more is a
  [pipeline](#the-pipe-operator), in the order that the calls happen:
  `text |> trim_start() |> trim_end()`, not `trim_end(trim_start(text))`.
  One call is written as a call. A constructor is no step of a pipeline:
  `Some(as_int(text))` holds what the call gives. A test holds the library
  to both, and neither is a rule for a program.
- **What a module of the library does not expose is not there.**
  `List.map_onto` is an error that says `List` has no such value, although
  `List.nite` declares one for its own use.
- **Each module has a [doc comment](#doc-comments), and so has everything
  that it exposes,** each of those with an
  [example](#examples-in-a-doc-comment). The tests of the compiler check
  the examples as `midnite docs` does, and then run them: each one is
  `True`.
- **[The reference of the library](library/index.md) is what
  [`midnite docs --library --format markdown`](#generated-documentation)
  writes from those doc comments,** and it is in `docs/library` as the
  command wrote it. Nobody edits a page there: a test fails when one is not
  what the doc comments say, and `dune promote` takes the page that they
  give. This section says what holds for the library as a whole, and why.

### Names in scope without an import

- **The built-in types stay built in:** `Int`, `Float`, `String`, `Char`,
  `Bool` with `True` and `False`, and `List`.
- **Every file behaves as if it began with a fixed list of imports:**

  ```
  import Int
  import Float
  import String
  import Char
  import List
  import Option exposing (Option(..))
  import Result exposing (Result(..))
  import Pair exposing (Pair(..))
  import Unit exposing (Unit(..))
  ```
- **The defaults bring capitalised names only:** modules, and types with
  their constructors. No function is in scope without its module's name, so
  rounding is `Float.round`, and `round` is free to be a name in a program,
  as `length`, `map` and `first` are. A call of `round` in a file that
  declares none is an error that names `Float.round`.
- **The default imports are the one exception** to importing a module before
  its name is used.
- **`Option`, `Result`, `Pair`, `Unit`, `Some`, `None`, `Ok` and `Err` are
  taken in every file,** as `Bool`, `True` and `False` are, because they are
  default imports. `type Validation = Ok | Invalid(String)` is an error, and
  so is `type Pair = Pair(Int, Int)`.
- **An import of one of these modules adds to what every file has.** After
  `import Float exposing (round)` the file can write `round(x)`, and
  `Float.round` and `Float.floor` are still there. Nothing takes a default
  away: a file cannot give up `Some`, or `Float`.
- **An import that adds nothing is an error:** `import Float` on its own, and
  `import Option exposing (Option(..))`, which lists what the file has
  already. The message says to leave it out.
- **A module that every file has keeps its name.** `import Float as F` is an
  error: an import of such a module only adds to what the file has, and
  `Float` would still be there beside `F`.
- **The files of the standard library get no default imports.** They write
  their own.

### `Int` and `Float`

The functions that make a value of another type of a number are in the
reference of [`Int`](library/Int.md) and of [`Float`](library/Float.md):
`Int.to_float`, `Int.to_string` and `Int.to_char`, and `Float.round`,
`Float.floor`, `Float.ceiling`, `Float.truncate` and `Float.to_string`.

```
fun average(a : Int, b : Int) : Float =
  Int.to_float(a + b) /. 2.0

fun report(a : Int, b : Int) : String =
  "the average of " <> Int.to_string(a) <> " and " <> Int.to_string(b)
    <> " is " <> Float.to_string(average(a, b))
```

They are functions like any other, so `Float.round` can be passed where a
`(Float) -> Int` is expected. There are three `to_string`s, with the one of
[`Char`](#characters), and no one function for all of them, which would be
[overloading](decisions.md).

`Float.to_string` writes a `Float` the way `midnite run` prints one. A `Float`
that is not a number is `"NaN"`, and the infinite ones are `"Infinity"` and
`"-Infinity"`. A very large or very small one is written with an exponent,
[as the backend writes it](#javascript-output).

### `Option` and `Result`

```
type Option<a> =
  | Some(a)
  | None

type Result<value, error> =
  | Ok(value)
  | Err(error)
```

- **They are ordinary declarations,** in the library's `Option.nite` and
  `Result.nite`, and everything that holds for a
  [declared type](#type-declarations) holds for them: a `match` takes one
  apart and has to cover both constructors, `==` compares two, and `Some` is
  an `(a) -> Option<a>` that can be passed along.
- **`Result` takes the type of the value first and the type of the error
  second:** `Result<Int, String>`. An `Ok(1)` on its own does not say what
  the error would be, so it needs a place that does, such as an annotation or
  the other branch of an `if`.
- **Each can be written with its module,** as in `Option.Some(1)` and
  `Result.Result<Int, String>`, and never needs to be. A message prints
  `Option<Int>`.
- **`List.first`, `List.last`, `List.at` and `List.find` return an
  `Option`.** The operations of [the console](#the-console) and of
  [`File`](#files-and-permissions) return a `Result`.
  An arithmetic operation with no answer still
  [stops the program](#failures-at-run-time).
  [Which of the two a function returns](#failures-and-effects) is settled.

The functions over them are in the reference of
[`Option`](library/Option.md) and of [`Result`](library/Result.md): each has
`with_default`, `map` and `and_then`, and `Result` has `map_error` too.

```
fun half(n) =
  if n mod 2 == 0 then Ok(n div 2) else Err(Int.to_string(n) <> " is odd")

fun first_doubled(numbers) =
  numbers
  |> List.first()
  |> Option.map(fn (n) -> n * 2)
  |> Option.with_default(~fallback = 0)

main =
  [
    first_doubled([7, 8]),
    first_doubled([]),
    Result.with_default(half(7), ~fallback = -1)
  ]
```

`midnite run` prints `[14, 0, -1]`.

- **The `Option` or the `Result` comes first,** and a function that works on
  it after it, as in [`List`](#list-and-string).
- **`fallback` is computed whether it is needed or not,** like any other
  argument. Where it is costly, a `match` computes it only in its branch.
- **`with_default`, `map` and `and_then` are each in both modules, and `map`
  is in `List` too,** so the module in front says which one is meant, and an
  import can list each name from one module.
- **A second step that may fail in its turn has `and_then`,** which is
  [described below](#chaining-an-option-or-a-result). To keep the successes
  of several steps, use [fallible bindings](#fallible-bindings).
- **A `match` is still what does everything else,** such as two different
  answers for `Some` and `None`, or an `Option` made into a `Result`.
- **What another language calls one of them is an error that names it:**
  `Option.withDefault`, `Option.value` and `Option.unwrap_or` say
  `Option.with_default`, and `Result.mapError` and `Result.map_err` say
  `Result.map_error`.
- **The fallback is given by name,** like
  [every value after the first](#the-standard-library) in the library.

### Chaining an `Option` or a `Result`

`and_then` is for a next step that may fail in its turn, which Elm calls
`andThen`. [`Option` and `Result`](#option-and-result) each have one:

```
fun half(n) =
  if n mod 2 == 0 then Ok(n div 2) else Err(Int.to_string(n) <> " is odd")

fun eighth(n) = half(n) |> Result.and_then(half) |> Result.and_then(half)

# The name at the place that the first of `places` gives.
fun chosen(places, names) =
  places
  |> List.first()
  |> Option.and_then(fn (index) -> List.at(names, ~index))
  |> Option.with_default(~fallback = "nobody")

main = [eighth(40), eighth(12)]
```

`midnite run` prints `[Ok(5), Err("3 is odd")]`.

- **`and_then` is `map` for a function that can fail itself.** `Option.map`
  with such a function gives an `Option<Option<a>>`, and `Option.and_then`
  gives an `Option<a>`: `None` if either step had no answer.
- **The chain stops at the first step that fails.** The steps after it are
  not called, and what comes out is that step's `None` or `Err`.
- **Every step of a `Result` chain has one type of error.**
  [`Result.map_error`](#option-and-result) makes the error of a step into
  the one that the others have.
- **A step that cannot fail is for `map`.** Given to `and_then` it is an
  error: "argument 2 of `Option.and_then` must be a function of type
  `(Int) -> Option<a>`, but this is a function of type `(Int) -> Int`".
- **The name is the same in both modules,** as `map` and `with_default` are,
  and the module in front says which one is meant.
- **The function comes after what it works on, and has no name,** by the
  [rule of the library](#the-standard-library).
- **What another language calls one of them is an error that names it:**
  `andThen`, `flat_map`, `flatMap`, `bind`, `try` and `chain`, in either
  module, say `and_then`.
- **Nothing turns an `Option` into a `Result` or back.** A `match` does, and
  a function for it is an [open question](decisions.md).

### `Unit`

```
type Unit = Unit
```

[`Unit`](library/Unit.md) is an ordinary declaration in the library. It has
one value, also called `Unit`. Where a function can fail but has no data to
give back on success, its answer can be a `Result<Unit, Problem>`: either
`Ok(Unit)` or `Err(problem)`.

```
fun count_down(n, step) =
  if n <= 0 then
    Unit
  else
    let
      Unit = step(n)
    in
    count_down(n - 1, step)

main = count_down(100_000, fn (_) -> Unit)
```

`midnite run` prints `Unit`. The [binding](#patterns-in-a-let) is what says
that `step` must give back `Unit`. `midnite check` prints:

```
fun count_down(n : Int, step : (Int) uses e -> Unit) uses e : Unit
main : Unit
```

- **`Unit` is not a wildcard.** `Unit = Ok(Unit)` is an error: the whole
  answer is a `Result`. A `Unit` inside a pattern checks just its part,
  as in `Pair(n, Unit) = pair`. [`Ok(Unit) <- step(n)`](#fallible-bindings)
  checks just the success and passes on any error.
- **Every file has the type and the constructor.** `Unit.Unit` is the same
  constructor. A program that declared `type Unit = Unit` itself must leave
  that declaration out.

### `Pair`

```
type Pair<a, b> = Pair(a, b)
```

A pair is two values that need no names, for a function that has two things
to return and for a `match` on two values at once:

```
fun merge(left, right) =
  match Pair(left, right) with
  | Pair([], _) -> right
  | Pair(_, []) -> left
  | Pair(l :: ls, r :: rs) ->
      if l <= r then l :: merge(ls, right) else r :: merge(left, rs)
  end

main = merge([1, 4, 9], [2, 3, 10])
```

`midnite run` prints `[1, 2, 3, 4, 9, 10]`.

- **It is an ordinary declaration,** in the library's `Pair.nite`, like
  [`Option`](#option-and-result). `Pair(1, "one")` is a `Pair<Int, String>`,
  and it is built, matched, compared and printed like any value of a
  declared type.
- **A `match` on a pair covers every case of the two together.** Leave out
  the last branch of `merge` and the error shows `Pair(_ :: _, _ :: _)`.
- **There is nothing larger, and no syntax of its own.** `(1, "one")` is an
  error that says to write `Pair(1, "one")`, and so are `(Int, String)` as a
  type and `(a, b)` as a pattern. Three values or more belong in a type that
  [names each one](#named-data): `Pair(1, 2, 3)` is an error that says so.
- **The two parts have no names, so no dot reads them.** `pair.first` is an
  error that says to write `Pair.first(pair)`.

The functions over it are `Pair.first` and `Pair.second`, in
[the reference of `Pair`](library/Pair.md).

- **A `match` or a [binding in a `let`](#patterns-in-a-let) reads both at
  once,** and is what a program mostly writes. The two functions are for passing along, as in
  `List.map(pairs, Pair.first)`.
- **What another language calls one of them is an error that names it:**
  `fst` and `Pair.fst` say `Pair.first`, `snd` and `Pair.snd` say
  `Pair.second`, and `Tuple` as a type, a constructor or a module says
  `Pair`.
- **`List.partition`, `List.zip` and `List.unzip`** are the functions of the
  library that [return pairs](#list-and-string).

### `List` and `String`

The functions over [lists](#lists) and [strings](#strings) are in the
reference of [`List`](library/List.md) and of [`String`](library/String.md),
each with its type and with examples.

```
fun even?(n) = n mod 2 == 0

fun total(numbers) = List.fold(numbers, fn (sum, n) -> sum + n, ~initial = 0)

fun describe(numbers) =
  match List.first(numbers) with
  | None -> "nothing"
  | Some(n) ->
      Int.to_string(List.length(numbers)) <> " from " <> Int.to_string(n)
        <> ", " <> Int.to_string(total(numbers)) <> " in all"
  end

main = List.range(1, ~through = 10) |> List.filter(even?) |> describe()
```

`midnite run` prints `5 from 2, 30 in all`.

- **The data comes first,** and a function that works on it after it:
  `List.map(list, f)`. The function that `List.fold` takes follows the same
  rule, with the value so far in front of the element.
- **`List` calls the function once per element, from first to last.**
  `List.find` and `List.any?` stop at the first `True`, and `List.all?` at
  the first `False`. `List.map` goes on after an `Err` or a `None`: it is
  one of the answers in the list.
- **A function that may have no answer returns an `Option`:** `List.first`,
  `List.last`, `List.at` and `List.find`, and `String.at`, `String.to_int`
  and `String.to_float`. No function here stops a program, short of a
  [limit of the backend](#javascript-output).
- **A function that returns a `Bool` ends in `?`,** every one of them: it is
  a [predicate](#predicates).
- **A position counts from 0.**
- **Membership is `List.contains?(list, ~element = x)`,** not an operator,
  and a run of numbers is `List.range(1, ~through = 5)`. `..` means nothing
  outside an [exposing list](#imports) and is kept free.
- **`String.contains?` and the two beside it compare characters the way `==`
  does.** Nothing is normalised.
- **Every value after the list or the `String` is given by name,** as the
  `~` in each declaration of the reference says, which is the
  [rule of the library](#the-standard-library). `List.range(1, 5)` and
  `List.take(list, 3)` are errors that say which name to write.
- **What `List.fold` starts with comes after its function,** because an
  argument with a name [comes last](#named-arguments):
  `List.fold(numbers, add, ~initial = 0)`.
- **A name is no part of the type of a function,** so one of these that is
  passed along is called by position, in the order of its parameters:
  `List.fold` is a `(List<a>, (b, a) uses e -> b, b) uses e -> b`.
- **A function with two things to return gives a [pair](#pair):**
  `List.partition` and `List.unzip` a pair of lists, which a
  [binding in a `let`](#patterns-in-a-let) takes apart, as in
  `let Pair(evens, odds) = List.partition(numbers, even?) in …`.
- **`List.zip` stops at the end of the shorter list** and leaves the rest of
  the longer one out, so that `List.zip(names, List.range(1, ~through = 100))`
  numbers the names, however many there are.
- **A list of any length.** Each function is written so that the backend
  [makes a loop of it](#javascript-output), and takes no more of the stack
  for a long list than for a short one.
- **They are written in Midnite,** in `List.nite` and `String.nite`, apart
  from the ones that look into a `String`, which are
  [foreign functions](#foreign-functions): the three that search it,
  `String.length`, `String.take`, `String.drop` and `String.to_list`, and
  `String.split`, `String.trim_start` and `String.trim_end`.
  `String.to_int` and `String.to_float` are each written around two foreign
  functions that `String` keeps to itself: one says whether the text writes
  a number, and the other reads it.
- **What another language calls one of them is an error that names it:**
  `List.head` says `List.first`, `List.foldl` says `List.fold`,
  `List.combine` says `List.zip`, and `String.join` says `List.join`. That goes for a predicate written without
  its `?` too: `List.is_empty` says `List.empty?`, and `String.contains` says
  `String.contains?`.
- **Not there yet:** sorting a list is [not designed](#not-designed-yet).

### The characters of a `String`

The functions of `String` that count its characters, reach one, take a part
of it and bring it to a width, and the two that turn it into a list of its
characters and back, are in [the reference of `String`](library/String.md):

```
fun stars(password) = String.repeat("*", ~times = String.length(password))

fun backwards(text) =
  text |> String.to_list() |> List.reverse() |> List.to_string()

main =
  [
    stars("sésame"),
    backwards("stressed"),
    String.take("midnite", ~count = 3) <> String.drop("midnite", ~count = 5),
    String.pad_start("7", ~width = 3, ~fill = '0')
  ]
```

`midnite run` prints `["******", "desserts", "midte", "007"]`.

- **They count characters,** not what a reader sees and not what a backend
  stores: `String.length("😀")` is `1`, and `String.length("e\u{301}")` is
  `2`, though it shows as one `é`. A character is a Unicode scalar value,
  which is what a [`Char`](#characters) holds.
- **`length`, `at`, `take` and `drop` are the four that `List` has,** under
  the same names, with the same names for their arguments and the same
  answers at the edges. A position counts from 0, `String.at` is `None`
  where there is no such position, and a `count` of 0 or less takes nothing
  and drops nothing.
- **A part from the middle is a `drop` and then a `take`:**
  `text |> String.drop(~count = 2) |> String.take(~count = 3)` is the three
  characters from position 2 on. There is no `slice`, and `String.slice`,
  `String.sub` and `String.substring` are errors that say this.
- **A pad never cuts.** A `String` that has `width` characters or more comes
  back as it is.
- **The fill is a `Char`,** so nothing has to say what a fill of no
  characters does, or one of several. A `String` there is an error that
  says how a `Char` is written.
- **`start` and `end` are those of `String.starts_with?` and
  `String.ends_with?`:** where the text begins and where it stops. That is
  the left and the right only in a script that is written from the left.
- **A width is a number of characters,** not of columns on a screen, where
  some characters take two columns and a combining accent none.
- **`String.to_list` and `List.to_string` undo each other:**
  `List.to_string(String.to_list(text)) == text`.
- **Everything else over the characters of a `String` is a function of
  `List`,** on the list that `String.to_list` gives: `List.map`,
  `List.filter`, `List.any?`, `List.reverse`. A `match` on that list reads a
  `String` one character at a time. A `String` is not that list: given to a
  function of `List`, it is an error that names `String.to_list`, or the
  function of `String` with the same name, as for `List.length(text)`.
- **Each of them may walk the `String`.** No backend is asked to count
  characters, or to reach one, in less time than a walk along the `String`
  takes. So `String.at` in a loop over the positions can be as slow as
  `List.at` is there, and `String.to_list` walks once.
- **`List.to_string` is in `List`,** the module of its first argument, as
  `List.join` is.
- **There is no `String.empty?`:** `text == ""` says it, and so does the
  error for `String.empty?` and `String.is_empty`.
- **A `String` has no methods and no brackets.** `text.length` is an error
  that says to write `String.length(text)`, and `text[0]` one that names
  `String.at`.
- **What another language calls one of them is an error that names it:**

  | Written | The function |
  |---|---|
  | `String.len`, `String.size` | `String.length` |
  | `String.get`, `String.nth`, `String.char_at`, `String.charAt` | `String.at` |
  | `String.left` | `String.take` |
  | `String.drop_left`, `String.dropLeft` | `String.drop` |
  | `String.pad_left`, `String.padLeft`, `String.pad_leading`, `String.padStart` | `String.pad_start` |
  | `String.pad_right`, `String.padRight`, `String.pad_trailing`, `String.padEnd` | `String.pad_end` |
  | `String.toList`, `String.chars`, `String.to_chars`, `String.codepoints`, `String.to_charlist` | `String.to_list` |
  | `String.fromList`, `String.from_list`, `String.of_list`, `String.from_chars` | `List.to_string` |
  | `String.reverse` | `String.to_list`, `List.reverse` and `List.to_string` |

### Splitting, replacing and trimming

`String.split`, `String.replace` and the three that trim are in
[the reference of `String`](library/String.md) too:

```
fun fields(line) =
  String.split(line, ~separator = ",") |> List.map(String.trim)

main =
  Pair(
    fields(" Ada , 12 ,, x "),
    String.replace("2026-12-13", ~each = "-", ~by = "/")
  )
```

`midnite run` prints `Pair(["Ada", "12", "", "x"], "2026/12/13")`.

Splitting:

- **There is one part more than the times the separator is found,** so the
  list is never empty. A `text` without the separator is the one part:
  `String.split("abc", ~separator = ",")` is `["abc"]`, and
  `String.split("", ~separator = ",")` is `[""]`.
- **A separator at the start, at the end or next to another leaves an empty
  part there:** `String.split(",a,", ~separator = ",")` is `["", "a", ""]`.
  Nothing is left out, and `List.filter` drops the parts that a program does
  not want.
- **The separator is found from the left, and never in characters that an
  earlier find has taken:** `String.split("aaa", ~separator = "aa")` is
  `["", "a"]`.
- **It can be of any length,** as in `", "` and `"\r\n"`. It is compared by
  characters, as `==` does, and nothing is normalised. It is a `String`: a
  `Char` there is an error that says how a `String` is written.
- **The empty `String` is found before every character and at the end,**
  which is where `String.contains?` and the two beside it say that it is. So
  `String.split("abc", ~separator = "")` is `["", "a", "b", "c", ""]`, and
  `String.split("", ~separator = "")` is `["", ""]`. The characters of a
  `String` are `String.to_list(text)`.
- **`List.join` undoes a split:**
  `String.split(text, ~separator) |> List.join(~separator)` is `text`,
  whatever the two are.
- **The type is `List<String>`, and it stays that.** That the list is never
  empty is said here and not by the type: there is no type for a list that
  cannot be empty. A `match` that wants the first part writes a branch for
  `[]` all the same. Where the number of parts matters, a pattern in
  brackets reads it: `| [name, points] -> …`.
- **The lines of a text are a split at `"\n"`.** `String.lines` is an error
  that says so.

Replacing:

- **`String.replace` is a split and a join:**
  `String.replace(text, ~each, ~by)` is
  `String.split(text, ~separator = each) |> List.join(~separator = by)`.
  That says the rest. Every `each` is replaced, from the left, and none is
  found inside what an earlier one took. What is put in is not searched
  again: `String.replace("aaa", ~each = "a", ~by = "aa")` is `"aaaaaa"`.
- **An empty `each` puts `by` before every character and at the end:**
  `String.replace("abc", ~each = "", ~by = "-")` is `"-a-b-c-"`.
- **Nothing replaces the first one only.**
- **What is put in is `~by`.** `with` is a reserved word, and `~with` is an
  error that names `~by`.

Trimming:

- **White space is what [`Char.whitespace?`](#characters) says it is,** the
  same 25 characters on every backend.
- **Only the ends are trimmed.** `String.trim(" a  b ")` is `"a  b"`, and a
  `String` of nothing but white space becomes `""`.
- **`start` and `end` are those of the pads.**
- **Nothing changes the case of a `String`.** That takes Unicode's tables
  and is [not designed](#not-designed-yet), and `String.to_upper`,
  `String.toLower` and the like are errors that say so.

What another language calls one of them is an error that names it:

| Written | The function |
|---|---|
| `String.split_on_char`, `String.split_on` | `String.split` |
| `String.replace_all`, `String.replaceAll` | `String.replace` |
| `String.strip` | `String.trim` |
| `String.trim_left`, `String.trimLeft`, `String.trim_leading`, `String.trimStart`, `String.lstrip` | `String.trim_start` |
| `String.trim_right`, `String.trimRight`, `String.trim_trailing`, `String.trimEnd`, `String.rstrip` | `String.trim_end` |

### Reading a number

A `String` that writes a number is read with `String.to_int` or
`String.to_float`, which are in
[the reference of `String`](library/String.md) as well, and each answers
with an `Option`:

```
fun third_number(line) =
  line
  |> String.split(~separator = ",")
  |> List.at(~index = 2)
  |> Option.and_then(fn (field) -> field |> String.trim() |> String.to_int())

main = [third_number("a, b, 30"), third_number("a, b, c"), third_number("a, b")]
```

`midnite run` prints `[Some(30), None, None]`.

| Text | `String.to_int` | `String.to_float` |
|---|---|---|
| `"42"` | `Some(42)` | `Some(42.0)` |
| `"-7"` | `Some(-7)` | `Some(-7.0)` |
| `"007"` | `Some(7)` | `Some(7.0)` |
| `"2.5"` | `None` | `Some(2.5)` |
| `"1e3"`, `"1E+3"` | `None` | `Some(1000.0)` |
| `".5"`, `"5."` | `None` | `None` |
| `""`, `"-"`, `"+5"`, `" 42"`, `"42 "` | `None` | `None` |
| `"1_000"`, `"1,000"`, `"0x1F"` | `None` | `None` |
| `"\u{664}\u{662}"`, which is 42 in Arabic digits | `None` | `None` |
| `"NaN"`, `"Infinity"` | `None` | `None` |

- **`String.to_int` reads a `-` or none, then one digit or more from `0` to
  `9`, and nothing else.** No `+`, no space, no `_` between the digits, no
  `0x`, and no digit of another script, though a
  [literal](#types-and-literals) takes a `_` and a `0x`. Zeros in front are
  read, and they never mean another base.
- **`String.to_float` reads the same, then a point with digits after it or
  none, then an exponent or none.** A point has a digit on each side, as in
  a literal. An exponent is an `e` or an `E`, a `+`, a `-` or neither, and
  one digit or more. A text without a point is read too: `"2"` is
  `Some(2.0)`.
- **White space is not skipped.** A text that may have some is trimmed
  first: `text |> String.trim() |> String.to_int()`.
- **A number that is too large is `None`.** For `String.to_int` that is one
  that does not fit an `Int`, and how large an `Int` can be is
  [the backend's](#javascript-output) for now. For `String.to_float` it is
  one beyond the largest `Float`, and one too small to tell from zero reads
  as `0.0`, where a [literal](#types-and-literals) that small is an error.
- **`"NaN"` and `"Infinity"` are `None`,** although `Float.to_string` writes
  them. A text that is read is being checked, and neither is a number that
  whoever wrote the text meant.
- **What the language writes, it reads back.**
  `String.to_int(Int.to_string(n))` is `Some(n)` for every `Int`, and
  `String.to_float(Float.to_string(x))` is `Some(x)` for every `Float` that
  is a number and not infinite. That is why an exponent is read with a `+`
  or without, and with no point before it, though a
  [literal](#types-and-literals) takes no `+` and keeps its point.
- **A `-` in front negates,** so `"-0"` reads as `Some(0)` and as the
  `Float` that `-0.0` is.
- **Each returns an `Option`.** There is one way to have no answer, and the
  caller holds the text. [Failures and effects](#failures-and-effects) says
  which failures are an `Option` and which a `Result`.
- **Each is a function like any other,** so it is handed to
  [`Option.and_then`](#chaining-an-option-or-a-result) as it is:
  `List.first(fields) |> Option.and_then(String.to_int)`.
- **They are in `String`,** the module of their first argument: not
  `Int.parse` and not `Float.from_string`.
- **Nothing reads a `String` as a number by itself.** A `String` where an
  `Int` or a `Float` is needed is an error, and for a literal that writes a
  number the error says to write it without its quotes: `3` for `"3"`.

What another language calls one of them is an error that names it:

| Written | The function |
|---|---|
| `String.toInt`, `String.to_integer`, `Int.parse`, `Int.from_string`, `Int.of_string`, `int_of_string`, `parse_int`, `parseInt` | `String.to_int` |
| `String.toFloat`, `Float.parse`, `Float.from_string`, `Float.of_string`, `float_of_string`, `parse_float`, `parseFloat` | `String.to_float` |

With the functions that split, trim and pad, the two read a text line by
line and write it out again:

```
type Entry = Entry(name : String, score : Int)

fun parse(line) =
  match String.split(line, ~separator = ":") with
  | [name, points] ->
      points
      |> String.trim()
      |> String.to_int()
      |> Option.map(fn (score) -> Entry(name = String.trim(name), score))
  | _ -> None
  end

fun row(entry) =
  String.pad_end(entry.name, ~width = 7, ~fill = '.')
    <> String.pad_start(Int.to_string(entry.score), ~width = 4, ~fill = '.')

fun show(line) =
  parse(line)
  |> Option.map(row)
  |> Option.with_default(~fallback = "not an entry: " <> line)

main =
  " Ada : 12\nGrace:7\nnobody\nLin: x"
  |> String.split(~separator = "\n")
  |> List.map(show)
  |> List.join(~separator = "\n")
```

`midnite run` prints

```
Ada......12
Grace.....7
not an entry: nobody
not an entry: Lin: x
```

### What these ask of a backend

JavaScript is one backend and will not be the only one. Each function over a
`String` or a `Char`, the
[pattern for the start of a `String`](#a-pattern-for-the-start-of-a-string)
and [its order](#the-order-of-a-string) are defined so that a backend that
stores a `String` as UTF-8 and has no Unicode library gives the answers that
JavaScript gives:

- **Every function is said in characters.** None counts, cuts or compares by
  what a `String` is stored in, so UTF-16 and UTF-8 give one answer.
- **A `String` always holds whole characters.** `String.take`,
  `String.drop`, a split, a trim and a pattern for the start of a `String`
  cut between two characters, and `Int.to_char` gives no half of a UTF-16
  pair, so `List.to_string` cannot build one. A backend can rely on its
  `String`s being well formed, and a search by bytes or by units then finds
  exactly what a search by characters would.
- **None of it needs Unicode's data.** White space is 25 characters that are
  [written out](#characters), a digit is one of ten, and `==` and `<` go by
  numbers. A backend carries no table, and no answer changes with a version
  of Unicode or with the engine that a program runs on. Whatever would need
  such data, such as the case of a letter, is not here.
- **No function promises more than a walk.** Reaching a position, or
  counting characters, may take as long as walking the `String` does. A
  backend is free to do better, and no program can rely on that.
- **The order of two `String`s is the order of their bytes in UTF-8,** so a
  native backend compares bytes. It is not the order of UTF-16 units.
- **An `Int` is to be [64 bits](#numbers) on every backend.** Until the
  JavaScript backend holds that, how large one can be is that backend's,
  and `String.to_int` follows it: a number that does not fit is `None`.
- **`String.to_float` gives the nearest `Float`,** which is the answer of
  the reader of numbers that every platform has. It reads an exponent with a
  `+` or without, so that whatever a backend's `Float.to_string` writes is
  read back.

Where JavaScript's own functions are not the answer, the
[JavaScript backend](#javascript-output) has a helper in their place.

### Foreign functions

A function that Midnite cannot define is declared in the standard library
with `foreign fun`, and each backend implements it:

```
# Float.nite
module Float exposing (round, floor, ceiling, truncate, to_string)

foreign fun round(x : Float) : Int
```

- **There is no body and no name of backend code.** The function is known by
  its own name, `Float.round`, and every backend has to supply every one.
- **The signature is complete:** every parameter and the result are
  annotated, `uses` states any requirements and a `where` clause states
  the constraints. As with an
  [operation](#invocation-requirements), there is no definition for the type
  to come from.
- **Only the standard library can declare one.** In a program, `foreign fun`
  is an error, and so is `external`, as other languages spell it.
- **Only the library can declare a `foreign effect`**, as in
  `foreign effect Concurrent` in `Task`. It has no operations for a
  `handle` to answer. Its name works like that of any other group in
  imports, `uses` and `fits`.
- **`foreign` is not a reserved word.** It reads as a keyword only in front
  of `fun` or `effect` at the top level, and is a name anywhere else.

## Grammar

```
file        = [ header ] { import | test-import }
              { type-decl | effect | declaration | foreign | test-decl } ;
header      = "module" module-name "exposing" "(" exposed { "," exposed } ")" ;
import      = "import" module-name [ "as" upper ]
              [ "exposing" "(" exposed { "," exposed } ")" ] ;
test-import = "test" "import" module-name [ "as" upper ] ;
test-decl   = "test" string "=" expr ;
module-name = upper { "." upper } ;
exposed     = lower | upper [ "(" ".." ")" ] ;
type-decl   = "type" upper [ "<" lower { "," lower } ">" ]
              "=" constructor { "|" constructor } ;
constructor = upper [ "(" type { "," type } ")" ]
            | upper "(" field { "," field } ")" ;
field       = lower ":" type ;
declaration = function | value ;
effect      = "effect" upper "=" operation { operation } "end" ;
operation   = "fun" lower "(" [ param { "," param } ] ")" ":" type ;
uses        = "uses" requirement { "," requirement } ;
requirement = [ module-name "." ] upper | lower ;
function    = "fun" lower "(" [ param { "," param } ] ")" [ uses ] [ ":" type ]
              [ "where" constraint { "," constraint } ] "=" expr ;
constraint  = lower ":" upper
            | lower "fits" "(" [ requirement { "," requirement } ] ")" ;
param       = ( [ "~" ] lower | "_" ) [ ":" type ] ;
value       = lower [ ":" type ] "=" expr ;
foreign     = "foreign" "effect" upper
            | "foreign" "fun" lower "(" [ param { "," param } ] ")" [ uses ] ":" type
              [ "where" constraint { "," constraint } ] ;
type        = [ module-name "." ] upper [ "<" type { "," type } ">" ]
            | lower
            | "(" [ type { "," type } ] ")" [ uses ] "->" type ;

expr        = "if" expr "then" expr "else" expr
            | "let" local { local } "in" expr
            | "fn" "(" [ param { "," param } ] ")" "->" expr
            | "match" expr "with" branch { branch } "end"
            | "handle" expr "with" [ lower "=" expr ] answer { answer } "end"
            | prefix-op expr
            | expr binary-op expr
            | expr "|>" expr
            | expr "(" [ argument { "," argument } ] ")"
            | expr "." lower
            | [ module-name "." ] upper "(" ".." expr "," argument
              { "," argument } ")"
            | "(" expr ")"
            | "[" [ expr { "," expr } ] "]"
            | int | float | string | char
            | [ module-name "." ] lower | [ module-name "." ] upper ;
local       = declaration | pattern ( "=" | "<-" ) expr ;
argument    = [ lower "=" ] expr
            | "~" lower [ "=" expr ] ;
branch      = "|" pattern "->" expr ;
answer      = "|" [ module-name "." ] lower "(" [ binder { "," binder } ] ")" "->" expr ;
binder      = lower | "_" ;
pattern     = pattern "::" pattern
            | [ module-name "." ] upper [ "(" part { "," part } ")" ]
            | "[" [ pattern { "," pattern } ] "]"
            | "(" pattern ")"
            | lower
            | "_"
            | [ "-" ] int
            | string [ "<>" ( lower | "_" ) ]
            | char ;
part        = [ lower "=" ] pattern ;

int         = digit { [ "_" ] digit }
            | "0x" hex { [ "_" ] hex } ;
float       = digit { [ "_" ] digit } "." digit { [ "_" ] digit }
              [ "e" [ "-" ] digit { digit } ] ;
string      = '"' { character | escape } '"' ;
char        = "'" ( character | escape ) "'" ;
escape      = "\n" | "\t" | "\r" | '\"' | "\'" | "\\"
            | "\u{" hex { hex } "}" ;
```

Operator precedence is given by the table above rather than by the grammar,
and `::` groups from the right in a `pattern` as it does in an `expr`, where
`<>` binds more tightly than `::`. The `string` in front of a `<>` in a
`pattern` is not empty. The `>` that closes the arguments of a `type` or the
parameters of a `type-decl` can be written right in front of a `=`, with no
space between the two. The
`expr` on the right of a `|>` is a [call](#the-pipe-operator). The
`pattern` of a `local` starts with an `upper`. Before `=` it
[matches every value](#patterns-in-a-let) and is `Unit` or names at least
one part. Before `<-` it is `Some(pattern)` or `Ok(pattern)`, with or without
the module in front, and [matches every success](#fallible-bindings).
A `digit` is one of `0` to `9`, and a `hex` is a `digit` or a
letter from `a` to `f`, in either case. No
letter, digit or `_` follows an `int` or a `float` directly, and a `float`
is a number that a `Float` holds. A
`character` is any character but `\`, a line break and the other control
characters, and but the quote that would end the literal: a `"` in a
`string` and a `'` in a `char`. In a `string`, `$` or `#` cannot be followed
by `{`. The `escape` of a quote is `\"` in a `string` and `\'` in a `char`,
and neither has the other's. The number in a `\u{…}` has six digits at most
and is the number of a Unicode character.
The `expr` of a `value` cannot be an `fn` on its own, with or without
parentheses around it. A `lower` is never `_` on its own, which the grammar
names where it can stand. A `lower` standing for a `type`, before `:` in a
`constraint` or as a parameter of a `type-decl` is a type variable and
cannot start with `_`. A `lower` can end in one `?` where it is the name of a `function`
or of a `foreign` or `operation`, where it names an operation in an `answer`,
where it stands in an `expr`, and where it is an `exposed`, and nowhere
else. An `argument` or a `part` has a name
only where the [constructor names its data](#named-data), and an `argument`
after a `..` is a name with a value or a name on its own. A `param` has a `~` only in a
`function`, `operation` or `foreign`, after every `param` that has none, and an
`argument` has one only in the call of a function, after every `argument`
that has none; no whitespace follows a `~`. There is no whitespace around
the dot that reads a [field](#fields), and its `lower` has no `?`. The
`upper` after `:` in a `constraint` is `Eq` or `Comparable`. A
`module-name` is written with no whitespace around its dots, and neither is
there any around the dot between it and the name that follows. Every `upper`
of such a run but the last belongs to the `module-name`. A `foreign` stands
only in a file of the
[standard library](#foreign-functions), every `param` of one has its type,
and `foreign` is a `lower` everywhere else. Every `param` of an `operation`
has its type too. `effect`, `uses`, `fits` and `test` are names outside
those forms.
A `lower` in a `requirement` or before `fits` is an effect variable and
cannot start with `_`. At most one `requirement` inside the parentheses of
[a bound](#bounds-on-effect-variables) is an effect variable. An
`exposed` that names a group in a `header` must include `(..)`. An `import`
can list the group with or without `(..)`, or list operations by name.
A [doc comment](#doc-comments) is a comment and not in the grammar: it stands
on the lines directly above a `header`, `type-decl`, `effect`, `operation`,
`foreign` or `declaration` of a `file`.

## JavaScript output

Where a call can need [operations](#invocation-requirements), the caller
passes its handlers after the ordinary arguments. For example,
`fun apply(f, x) = f(x)` becomes
`function apply(f, x, $handlers) { return f(x, $handlers); }`. The same
function works with `Int.to_string` and with an operation. A function
does not capture the handlers in place when it was made. A known pure
call needs no extra argument, and a function that does not use one can
ignore it.

| Midnite | JavaScript |
|---|---|
| File | ES module. A file with no header exports every top-level declaration, and a module what its header exposes: its values, its functions, and the constructors and operations of the types and groups listed with `(..)` |
| `import Shape` | `import * as $Shape from "./Shape.mjs";`. The `$` keeps the module apart from a constructor of the same name, since JavaScript has one namespace where Midnite has several |
| `import Geometry.Shape`, with `as` or without | `import * as $Geometry$Shape from "./Geometry/Shape.mjs";`, and from a module that is itself in a directory, `"../Geometry/Shape.mjs"`. The name that `as` gives is not in the output |
| A module of the standard library | `import * as $Option from "./midnite/Option.mjs";`, in each file that builds a value with one of its constructors or uses something else it defines in Midnite, and in no other |
| `Some(1)`, `None`, `Ok(1)`, `Pair(1, "one")`, `Unit` | `$Option.Some(1)`, `$Option.None`, `$Result.Ok(1)`, `$Pair.Pair(1, "one")`, `$Unit.Unit` |
| A name of another module, written with its module or without | `$Shape.area`, `$Geometry$Shape.area` |
| `fun f(a, b) = …` | `function f(a, b) { return …; }` |
| A [named](#named-arguments) parameter and its argument, `~width` and `~width = 3` | The parameter and the argument in their places, `width` and `3`: a name is checked and dropped |
| A [pipe](#the-pipe-operator), `value \|> f(a, b)` | The call, `f(value, a, b)`. A pipeline is its calls, one inside the next |
| A `fun` that calls itself as the last thing it does | `function f(a, b) { while (true) { … } }`: such a call assigns the parameters their next values, `a = …; b = …;`, and goes round with `continue` |
| Type annotations, generic functions, constraints | Nothing: types are checked and dropped, a generic function is one JavaScript function, and nothing is passed for a constraint |
| Top-level value | `const`, emitted after the functions, in the order the values need each other |
| `let` in a function body | `const` declarations, then `return` |
| `let` inside a larger expression | An arrow function that is called on the spot |
| A [pattern](#patterns-in-a-let) on the left of a binding, `Pair(low, high) = pair` | A `const` for each name, `const low = pair.$0;`, with nothing tested. A value that is not a name gets a `const` of its own first |
| `Unit = step(n)` in a `let` | `step(n);` with no test and no name |
| `Ok(x) <- answer` in a `let` | `if (answer.$ !== "Ok") { return answer; }` then `const x = answer.$0;`. Only the outer constructor is tested. A `None` or an `Err` holds nothing of the success type, so the same object can be returned |
| `fn (x) -> …` | `(x) => …`, with a block for a body when the body holds a `let` or a `match` |
| A function used as a value | The JavaScript function itself |
| An operation, the first of `Clock.Time` | `function now($handlers) { return $perform($handlers, "Clock.Time", 0); }`. The helper looks up the group by its own module's name, regardless of any `as` |
| A [handler](#handlers) | An arrow function for the target, called with a new frame. Each group has an array of answers in declaration order. `$perform` calls the answer with the arguments and the parent of that frame |
| [Handler state](#handler-state) | An enclosing arrow takes the initial value and returns `$Pair.Pair($result, $state)`. Each answer takes a `const` copy of `$state` and replaces `$state` with the second part of its pair before returning the first |
| A call that can suspend, with work left for its caller | A generator saves the place in the expression. `$step` continues immediately unless the call has to wait. A tail call can pass the wait straight back |
| A [foreign function](#foreign-functions) | Nothing: a call is compiled where it is written, as the rows for `Int` and `Float` below show |
| A foreign function used as a value | An arrow function around what a call compiles to, such as `(x) => $round(x)` |
| `if` | `? :`, or an `if` statement when a branch holds a `let`, a `match` or a call that goes round the loop |
| `Int`, `Float` | JavaScript number |
| An `Int` in hexadecimal, `0x1F` | The number in decimal, `31` |
| A `Float` with an exponent, `1.5e3`, `1.0e21` | The number as JavaScript takes it, in the fewest digits: `1500.0`, `1e+21` |
| `True`, `False` | `true`, `false` |
| `String` | JavaScript string, with a literal written in double quotes |
| `Char` | JavaScript number, the number of the character: `'a'` is `97`. `midnite run` tells a `Char` from an `Int` by the types of `main`, as it tells an `Int` from a `Float` |
| `a <> b` | `a + b` |
| `[]` | `$empty`, which is `{ $: "[]" }`, built once |
| `first :: rest` | `$cons(first, rest)`, which is `{ $: "::", $0: first, $1: rest }` |
| `[1, 2, 3]` | `$list([1, 2, 3])`: a helper that builds the cells from a JavaScript array |
| `left ++ right` | `$append(left, right)`: a helper that copies the cells of `left` in front of `right` |
| `type` declaration | Nothing but its constructors, which come first in the module and are exported like any other declaration |
| A constructor that carries data, `Circle(Float)` | `function Circle($0) { return { $: "Circle", $0: $0 }; }` |
| A constructor that carries none, `None` | `const None = { $: "None" };` |
| A constructor that names its data, `Point(x : Float, y : Float)` | The same function and the same object as without the names: `Point(x = 1.0, y = 2.0)` is `Point(1.0, 2.0)`, which is `{ $: "Point", $0: 1.0, $1: 2.0 }` |
| A field, `point.y` | `point.$1`: the place of the field in its type |
| An update, `Point(..point, x = 3.0)` | `{ ...point, $0: 3.0 }`: a new object with the keys of the old one, in the same order |
| `match` in a function body | An `if` … `else if` chain that tests `$` and reads `$0`, `$1`, … into `const`s. The last branch is not tested, and neither is the only constructor of a type |
| `match` on something other than a name | The same, after a `const $m1 = …` that computes it once |
| `match` inside a larger expression | An arrow function that is called on the spot |
| An `Int` pattern, `True`, `False` | `n === 0`, `b`, `!b` |
| A `String` pattern | `s === "hello"` |
| A pattern for the start of a `String`, `"http:" <> rest` | `s.startsWith("http:")`, and `const rest = s.slice(5);`: the length of the literal in UTF-16 units, which is known when the program is compiled |
| A `Char` pattern | `c === 97` |
| The patterns `[]`, `first :: rest`, `[only]` | Tests of `$` along the cells, as for the constructors of a declared type: `l.$ === "[]"`, `l.$ === "::"`, `l.$ === "::" && l.$1.$ === "[]"` |
| A parameter written `_` | `_`, then `_$1`, `_$2`, … when there are several |
| `==` `/=` on `Int`, `Float`, `Bool`, `String` and `Char`, and `xor` | `===` `!==` `!==` |
| `==` `/=` on a list, on any other declared type, and on a type that a function leaves open | `$equal(a, b)`, `!$equal(a, b)`: a helper that compares `$` and then every part, and numbers, `Bool`s and `String`s with `===`. It goes along the last part in a loop |
| `<` `<=` `>` `>=` on `Int`, `Float` and `Char` | The same operators: each of the three is a JavaScript number |
| `<` `<=` `>` `>=` on `String`, and on a type that a function leaves open | `$compare(a, b) < 0`, with `<=`, `>` or `>=` in its place: a helper that walks two strings to the first character in which they differ, where JavaScript's own `<` goes by UTF-16 units and puts `"\u{1F600}"` before `"\u{FF5E}"`. For two numbers it says what JavaScript's operators say, a `NaN` included |
| `and` `or` `not` | `&&` `\|\|` `!`. An `and` or an `or` that is the last thing a function does becomes an `if` statement when its right side holds a `let`, a `match` or a call that goes round the loop |
| `+.` `-.` `*.` `/.` `^.` | `+` `-` `*` `/` `**` |
| `a div b`, `a mod b`, `a ^ b` | `$div(a, b)`, `$mod(a, b)`, `$pow(a, b)`: helpers that keep the result a whole number and throw where there is no answer |
| `Int.to_float(n)` | `n + 0` |
| `Float.round(x)` | `$round(x)` |
| `Float.floor(x)`, `Float.ceiling(x)`, `Float.truncate(x)` | `$int(Math.floor(x))`, with `Math.ceil` and `Math.trunc` for the others; `$int` throws when the result is not an `Int` |
| `Int.to_string(n)` | `String(n)` |
| `Char.to_int(char)`, `Char.to_string(char)` | `char`, `String.fromCodePoint(char)` |
| `Int.to_char(n)` | `$Int.to_char(n)`: the check of the number is written in Midnite, and what it makes a `Char` of is `n` itself |
| `Float.to_string(x)` | `$float_to_string(x)`: `String(x)`, with `.0` after a whole number that JavaScript writes without an exponent |
| `String.contains?(text, ~part)`, `String.starts_with?(text, ~prefix)`, `String.ends_with?(text, ~suffix)` | `text.includes(part)`, `text.startsWith(prefix)`, `text.endsWith(suffix)` |
| `String.length(text)`, `String.take(text, ~count)`, `String.drop(text, ~count)` | `$length(text)`, `$take(text, count)`, `$drop(text, count)`: helpers that walk the `String` character by character, where JavaScript's own `length` and `slice` count UTF-16 units |
| `String.to_list(text)` | `$list(Array.from(text, (char) => char.codePointAt(0)))`: `Array.from` goes character by character too |
| `String.split(text, ~separator)` | `$split(text, separator)`: a list of what JavaScript's own `split` gives, which finds a separator where it would be found by characters. The empty separator is the helper's own: JavaScript cuts between UTF-16 units there and leaves out the two ends |
| `String.trim_start(text)`, `String.trim_end(text)` | `$trim_start(text)`, `$trim_end(text)`: helpers with the 25 characters. JavaScript's `trim` takes `\u{FEFF}` and leaves `\u{85}` |
| `String.to_int(text)`, `String.to_float(text)` | `$String.to_int(text)`, `$String.to_float(text)`, which are written in Midnite around `$is_int(text)` and `Number(text) + 0`, and `$is_float(text)` and `Number(text)`. The helpers check the text before `Number` reads it: `Number` reads `""`, `" 12 "`, `"0x10"` and `"Infinity"` as numbers, and rounds an integer that is too large without saying so |
| A function of the library that is written in Midnite, such as `List.map(list, f)` or `String.repeat(text, ~times = 3)` | `$List.map(list, f)`, `$String.repeat(text, 3)`: a member of its module, as for any other module |
| A name JavaScript reserves, such as `class` | `class$`, still exported as `class` |
| A name that ends in `?`, such as `empty?` | `empty$q`, and exported under that name too: no JavaScript name holds a `?`. `List.empty?(list)` is `$List.empty$q(list)` |
| A constructor with the name of a JavaScript global, such as `Error` | `Error$`, still exported as `Error`, so that the module keeps JavaScript's own |

Each ES module carries the `$` helpers it uses, and no others. A `$` cannot
appear in a Midnite name, so they cannot clash with a program's own names.

`midnite build report.nite` writes the JavaScript module of every file beside
the file: `report.mjs`, `Shape.mjs`, `Geometry/Shape.mjs`. With `-o`, the
entry is written to the path given, and every other module from the directory
of that path, under its own name and in a directory for each dot before it.
So the entry cannot be written there under the name of one of those modules
or directories, in whatever capitals. A directory of that path that is not
there is made.

The modules of the standard library go into `midnite`, in the directory that
the other modules are written from, as in `midnite/Option.mjs`. The name is
lowercase, so it can never be the name of a module or of a directory of one,
and the entry cannot be written under it. Only the modules
that some file imports in JavaScript are written: a program of one file
builds to one file as long as it uses nothing that a standard module defines
in Midnite, and `Some(1)` brings `midnite/Option.mjs` with it. A `match` on
an `Option` does not, since it only reads the value. `List.length(list)`
brings `midnite/List.mjs`, and with it `midnite/Option.mjs` and
`midnite/Pair.mjs`, which that module imports.

Limits that come from the JavaScript backend, not from the language:

- An `Int` is exact only up to 2^53 - 1. A larger integer literal is a compile
  error, in decimal or in hexadecimal, where the largest is
  `0x1F_FFFF_FFFF_FFFF`; arithmetic that grows past it silently loses
  precision, which `^` makes easy to reach (`10 ^ 21` prints as `1e+21`).
- An `Int` pattern follows the same limit as an `Int` literal, and so does
  [`String.to_int`](#reading-a-number): a text that writes an integer beyond
  2^53 - 1 reads as `None`.
- **A function that calls itself as the last thing it does is a loop,** and
  takes no stack however often it goes round. The last thing a function does
  is its body, and from there the branches of an `if` or a `match`, what
  follows the `in` of a `let` (even after a
  [fallible binding](#fallible-bindings)), and the right side of an `and`
  or an `or`. A call on the right of a `|>` is a call like any other there.
  The `contains?` in [Lists](#lists) ends that way, and so does any function
  that carries its answer along in a parameter:

  ```
  fun length_from(list, count) =
    match list with
    | [] -> count
    | _ :: rest -> length_from(rest, count + 1)
    end
  ```

  A function that an `fn` or a local `fun` makes in one turn of the loop
  keeps the parameters as they were in that turn. This is what the backend
  does with such a call, not something the language promises yet; a function
  that calls itself this way for ever runs for ever. Two functions that call
  each other are not loops. A loop called under a `handle` keeps the same
  handlers from one turn to the next. A recursive call that installs a new
  `handle` around itself is not such a loop: the handler stays in place
  until the call returns.
- **Other recursion between waits is as deep as the JavaScript stack
  allows.** The `length` and `map` in [Lists](#lists) call themselves once
  for each element and have work left to do afterwards. With an immediate
  callback the stack bounds the list they can walk. `midnite run` runs the
  program on a thread with 256 MB of stack. A module from `midnite build`
  runs on the stack of whatever imports it. When that stack fills up,
  `midnite run` reports `runtime error: the recursion went too deep for the
  JavaScript stack`. Resuming a chain of suspended calls, on the other hand,
  is a loop. Each saved caller costs memory but no stack while waiting.
- **The functions of [`List`](#list-and-string) are loops,** each of them,
  and so is `String.repeat`: they walk a list of any length on any stack.
  The ones that build a list in the order of another, such as `List.map`,
  build it from the back and then reverse it, so they walk the list twice.
- An expression nested more than about 1,700 levels deep, such as a `::`
  chain of 2,000 elements written out one by one, is more than Node.js reads
  on its default stack: the module from `midnite build` does not load there.
  `midnite run` reads the program on the larger stack. A list literal is not
  nested, however many elements it has.
- What the helpers do is not bounded that way. A list literal, `++`, `==` and
  printing go along a list in a loop, however long it is. `==` loops along
  the last part of any value and calls itself for the other parts, and
  printing calls itself for everything but a list, so a value that is nested
  very deeply in another way can still overflow the stack.
- A file system that ignores case takes the directory of a module
  `Midnite.Option` for the `midnite` of the standard library. A program that
  would write both `Midnite/Option.mjs` and `midnite/Option.mjs` is not
  built or run, on any system, and the message says which module to rename.
- A `String` is held as UTF-16, and nothing in the language can observe
  that. JavaScript counts and cuts a `String` by UTF-16 units, where
  `"😀".length` is `2`, so what counts characters is a helper that walks
  them, and so is what cuts between two. JavaScript looks for one `String`
  in another by UTF-16 units as well, and `String.contains?` and the two
  beside it still answer for characters: a `String` of Midnite never holds
  half of a character that takes two units. JavaScript orders two strings by
  UTF-16 units too, so `<` on two `String`s is a helper, and a function that
  is generic in what it orders calls that helper for numbers as well.
- A `String` cannot be longer than JavaScript allows, about 536 million
  UTF-16 units on Node.js 24. A `<>`, a `List.join` or a `String.repeat` that
  would make a longer one stops the program with
  `runtime error: Invalid string length`.
- `Float.to_string` and `midnite run` write a `Float` at or beyond `1e21`, and
  a very small one, the way JavaScript does: `1e+21`, `1e-7`. Neither is a
  [literal](#types-and-literals), which writes them `1.0e21` and `1.0e-7`.

`midnite test` writes a temporary build with a function for each selected
[test or example](#tests-and-examples). A test goes in its own file's ES
module, even for a script. An example goes in a separate module, as in
`Geometry.Shape.examples.mjs`, that imports the documented module as any
client would. The runner imports the test helpers and passes them as
arguments to the test functions, so a helper that imports the module under
test creates no cycle. The launcher of `midnite run` starts the runner
with Node.js on the thread with the larger stack, without host handlers.
`midnite build` emits none of this.

`midnite run` writes the modules of the program into a temporary directory of
its own, beside a small module that imports the entry, and removes the
directory afterwards. For a [command-line program](#command-line-programs)
that module calls `Cli.run` with a frame for just the groups the action
needs, and reports a `Cli.Failure` to the launcher. Only that module
contains the host answers. File operations go over a private connection to
`midnite run`, which holds the grants. Without grants there is no connection
and the host answers `Denied` directly. The runner drives suspended calls
with Node's event loop. One thread runs the Midnite jobs, while a bounded
number of file reads can run in parallel in the command. A write waits
for earlier reads and runs alone. This does not prevent other programs
from reading or changing the file.

For an ordinary `main` the module prints its value. For a list or a
value of a declared type that small module holds a `$show` helper and a
description of the types that `main` is made of, because JavaScript cannot
tell an `Int` from a `Float`. A second script starts it on the thread with
the larger stack and reports a failure in one line. `midnite build` emits
none of this.

## Failures at run time

A failure such as a closed output is a [value](#failures-and-effects).
These arithmetic operations with no answer stop the program with a
one-line error:

- `div` or `mod` by zero;
- `^` with a negative exponent;
- `Float.round`, `Float.floor`, `Float.ceiling` or `Float.truncate` of a
  `Float` that is not a number, is infinite, or is too large for an `Int`.

So do a recursion that is too deep for the backend and a `String` that is
too long for it, which are [limits of the backend](#javascript-output) and
not of the language, and so does running out of memory:
`runtime error: the program ran out of memory`.

Arithmetic on `Int`s whose answer does not fit an `Int` is
[meant to stop the program](#numbers) as well, and does not yet.

`Float` arithmetic never stops the program: `1.0 /. 0.0` is `Infinity` and
`0.0 /. 0.0` is `NaN`. Neither does a `match`, whose branches
[cover every case](#every-case-is-covered).

### Failures and effects

Failure and the need for a handler are separate. `Console.write_line`
needs `Console.Write` and can fail. A handler can answer it without any
output, and the caller still has a `Result` to deal with.

- **An `Option` is for one way to have no answer, which the call itself
  tells:** the list is empty, the position is not there, the text is
  [not a number](#reading-a-number). The caller holds everything there is to
  say about it.
- **A `Result` is for a failure that the caller cannot tell from the call.**
  Its error in the library is a declared type that a `match` takes apart,
  never a `String` that holds a message.
- **Whether today's [run-time failures](#failures-at-run-time) become
  values is not decided.** See [the effects design](effects.md) for
  examples, inference and the questions still open.

## Designed, not implemented yet

The compiler rejects everything in this section today. The design is settled
enough to write down, so that new work heads the same way. The points still
open are in [decisions.md](decisions.md).

### Numbers

- **An `Int` is a 64-bit signed integer** on every backend: from -2^63 to
  2^63 - 1.
- **Arithmetic whose answer does not fit stops the program,** as `div` by
  zero does today. The answer does not wrap round to the other end, and an
  `Int` does not grow to hold it.
- **The JavaScript backend does not do this yet.** Its `Int` is exact up to
  2^53 - 1, and arithmetic beyond that
  [loses precision without saying so](#javascript-output). How that backend
  is to hold the rule is [not decided](decisions.md).

### How code is laid out

`midnite fmt` does nothing yet. These rules of the layout that it will give
a program are known. The standard library is written by them, and a test
holds it to them:

- **A pipeline has its value on one line and each `|>` on a line of its own
  below it,** however short it is:

  ```
  fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b> =
    list
    |> map_onto(f, ~mapped = [])
    |> reverse()
  ```

- **An `if` ends its line with `then`, and `else` has a line to itself.**
  What each of them gives is on the lines below, further in:

  ```
  fun at(list : List<a>, ~index : Int) : Option<a> =
    if index < 0 then
      None
    else
      list
      |> drop(~count = index)
      |> first()
  ```

  An `else if` stays together, and ends its line with its own `then`.
- **A header lists one name to a line, with the comma in front,** as Elm
  does:

  ```
  module Pair exposing
    ( Pair(..)
    , first
    , second
    )
  ```

- **A type with more than one constructor ends its line with `=` and has
  each constructor on a line of its own below it,** behind a `|`, however
  short they are:

  ```
  type Option<a> =
    | Some(a)
    | None
  ```

  The first constructor has a `|` like the others. The compiler does not
  ask for that one, and `midnite fmt` will write it where it is left out. A
  type with one constructor has it behind the `=`, on the same line.

[Whitespace is not significant](#source-text), so the compiler reads any
other layout the same way, and most of the code in this reference is older
than these rules. An example in a doc comment is a line, and stays one.

### Strings that span lines

A string that spans lines will be written between `"""`, as in Elixir. Today
a string ends on the line it starts on, and `"""` is an error that says so.
What happens to the indentation of the lines is not decided.

### Native code

**Native code is the real target,** generated by hand rather than through
LLVM. JavaScript is the stepping stone, and its limits are not the
language's.

### A doc comment on a constructor

A [doc comment](#doc-comments) documents a module, a type, an effect group,
an operation, a function or a top-level value today. A constructor and a
name of its data will each carry one as well:

```
type Shape =
  ## A circle around a point.
  | Circle(
      ## Where its middle is.
      centre : Point,
      radius : Float)
  ## A rectangle between two corners.
  | Box(from : Point, to : Point)
```

- **The doc of a constructor stands directly above the line that the
  constructor starts on,** which is the line of its `|` for every
  constructor that has one.
- **The doc of a name of its data stands directly above the name.**
- **Until this is built, a doc comment in either place is an error** that
  says to put the text into the doc comment of the type, so that none is
  written there and lost.

### Property testing and fuzzing

Both are planned as first-party parts of `midnite test`, maintained with
the compiler and standard library. Neither is built yet. A property will
have a stable name like a [named test](#named-tests) and run on generated
inputs. Selecting fewer cases must not change its inputs. A failure should
show the input, how to replay it and a smaller counterexample when the
runner can find one within its budget. The syntax and generator API are
not settled. See [the design constraints](decisions.md#why-tests-are-this-way).

### Not designed yet

Type aliases, patterns in place of a parameter, conditions and alternatives
on a branch of a `match`, an operator that makes one function of two, putting
a value into a string literal, packages, foreign functions that a program
declares, how the JavaScript backend holds an `Int` of
[64 bits](#numbers), and operations on the bits of an
`Int`, with the literals in binary and in octal that belong with them. In
the library: sorting a list, turning an `Option` into a `Result` or back,
and what takes Unicode's
tables, which is changing the case of a `String`, saying whether a `Char` is
a letter, and finding what a reader sees as one character. There are no
tuples: a [pair](#pair) holds two values, and more belong
in a type that [names each one](#named-data). `midnite lint` does nothing
yet: its first rule would ask for the `?` at the end of a
[function that returns a `Bool`](#predicates). In a
[doc comment](#doc-comments): tags such as `@since`, a link to a name that
the compiler checks, an example that sees more than its own module, an
example of what a module keeps to itself, and a piece of a program that is
checked as the examples are. The open questions for some of these are in
[decisions.md](decisions.md).
