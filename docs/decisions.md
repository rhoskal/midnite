# Midnite design notes

Two things live here: the reasoning behind choices that someone will be
tempted to revisit, and the questions that are still open. It is not a
history. What the language is, built or planned, is in
[language.md](language.md); the principles to work by are in
[AGENTS.md](../AGENTS.md).

When a question is settled, the outcome goes into language.md and the
question leaves this file. Keep the reasoning only if it is not obvious.

## Why it is this way

- **No currying.** It adds complexity for most engineers without a matching
  benefit. Everything about calls follows from that: parentheses, data-first
  APIs, and function types written `(Int, Int) -> Int`.
- **`fun` and `fn`, not `let`, for functions.** The parser does not need a
  keyword in front of a declaration; this is for the reader. Standard ML uses
  the same pair, and it leaves `let` to mean local values only, with no
  `let` versus `let rec` and no two idioms for defining a function.
- **A value is never just an `fn`.** `double = fn (x : Int) -> x * 2` is an
  error that points to `fun`. Allowing it would bring back two idioms for
  defining a function, and they would differ in power: a value cannot refer to
  itself, so only the `fun` form could recurse or be generic. That is `let`
  versus `let rec` again. Allowing it later breaks no program.
- **Top-level values have no keyword,** as in Elm. A file and a `let` block
  then hold exactly the same declarations.
- **A value cannot use itself, even inside an `fn`.** The order of top-level
  values comes from what each definition mentions, not from what it calls: a
  function that is passed along can be called anywhere, so mentioning one
  counts as running it, and the body of an `fn` counts as part of the
  definition it is written in. That rejects programs that would run, where a
  function is built but not called until later. Allowing self-reference only
  when the definition is literally an `fn`, as OCaml's `let rec` does, would
  be sound, but it would be `fun` under a second spelling.
- **Functions cannot be compared.** No answer to `adder(3) == adder(3)` holds
  on every backend: JavaScript would compare identities and say `False`. Elm
  has the same problem and stops the program at run time; every type is known
  here, so it is a compile error. It also keeps how a function is represented
  unobservable, which is what lets a built-in function passed as a value be a
  fresh wrapper each time. A type that holds a function has no `==` for the
  same reason, and keeps everything else.
- **Every other type has `==` without asking for it.** The stricter rule is
  that a type states it can be compared, and it would put that marker on
  nearly every declaration. The reason to withhold equality from a type is to
  hide how it is built, which only modules can do. A way to opt out can come
  with them and breaks no program.
- **A declared type has no `<`.** An order that came by itself would be the
  order the constructors are written in, so sorting them alphabetically would
  change what a program does. `Comparable` is `Int` and `Float`.
- **A `String` has `==` and, for now, no `<`.** The order it should get is
  by the numbers of its characters, which is also the order of the bytes of
  UTF-8 and so costs a native backend nothing. JavaScript's own `<` is not
  that order. It compares UTF-16 units, so it puts `"\u{1F600}"` before
  `"\u{FF5E}"`, and using it would let the backend's storage show. Getting it
  right takes a helper and a `Comparable` that is no longer "a JavaScript
  number", and nothing can sort or look up by key yet. Adding the order later
  breaks no program.
- **`==` on `String`s does not normalise.** An `é` written as one character
  and an `e` with a combining accent look the same and are not equal. Making
  them equal would put a Unicode table, and its version, into `==`. A function
  can normalise for the programs that need it.
- **A `String` is characters, and nothing can observe how it is stored.**
  JavaScript holds UTF-16 and a native backend will hold UTF-8. A length or a
  position counted in either unit would tie the language to that backend, and
  "the number of characters" has three defensible answers (see the open
  questions). So there is no length, no position and no `Char` until that is
  decided, which is the strict choice: each can be added without breaking a
  program, and none could be changed afterwards.
- **`$equal` has no shortcut for one and the same object.** `a === b ||` at
  its top would be faster, and it would make `Circle(nan) == Circle(nan)`
  depend on whether the two sides were built once or twice. Sharing has to
  stay as unobservable as it is for functions.
- **Argument names will not be part of a function's type.** When named
  arguments arrive, a name belongs to the `fun` that declares it: it can be
  used where that function is called by name, and a function passed as a value
  takes its arguments by position, as in Gleam and Swift. OCaml puts labels in
  the type, which complicates both its inference and passing functions around.
  This way `(Int, Int) -> Int` stays the only shape a function type has, and
  inference never sees a name.
- **A declaration's type comes from its own definition, never from its
  uses.** Inference could let the first call of `max` decide whether it
  compares `Int`s or `Float`s, or the first use of `keep = identity` decide
  what `keep` works on, as OCaml's weak type variables do. A type would then
  depend on code far from the definition, and on the order that code is
  checked in. So what a definition leaves open is either generic, for a `fun`,
  or an error.
- **Only a `fun` is generic; a value has one type.** Making values generic
  would be sound, since the language is pure, and Elm does it. It would also
  be a second way to define a generic function, `id2 = compose(id, id)`, and
  on a native backend a generic value has to be either boxed or computed again
  for each type it is used at. Loosening this later breaks no program.
  Constructors are the one exception, because a type with a parameter could
  not be built otherwise: `None` is generic where it is written, as a literal
  would be, and `empty = None` is still an error. `[]` is the same exception
  and `empty = []` the same error. These two are where the rule costs
  something.
- **A constructor belongs to one type.** Two types that shared a `None` would
  need the expected type to choose between them, and a type would then come
  from a use. Modules are the way to have two.
- **A constructor cannot be written the way another type is, and can
  otherwise have its name.** `type Names = List(String)` is an error because
  it reads as an alias and is not one: it declares a constructor `List`, and
  `Names` and `List(String)` stay different types. `type Thing = Shape(Shape)`
  cannot be read that way, since `Shape` takes no arguments, and naming a
  constructor after the type it wraps is common enough to keep. Forbidding
  every constructor that has the name of another type would be the simpler
  rule and the stricter one.
- **A parameter that no constructor uses is an error,** and so is a
  constructor without data that has the name of another type. Both are the
  stricter rule. The first leaves phantom types for later. The second is
  there because `type Meters = Float` would otherwise compile, declare a
  constructor called `Float`, and surprise its author much later.
- **A type variable in a signature is a promise, not a wish.**
  `fun f(x : a) : a = x + 1` is an error. OCaml accepts the same thing and
  quietly makes it `int -> int`, so an annotation there cannot be trusted to
  say that a function is generic. A type variable stays in scope through the
  body for the same reason that names are not shadowed: one name means one
  thing while it is in scope. And `x : int` is an error rather than a variable
  called `int`, which would make a function generic by a slip of the shift
  key.
- **Every inferred type can be written as an annotation.** `midnite check`
  prints nothing that the parser would not take back. It is why `max` could
  not be generic before there was a `where` clause to write its constraint
  in, and the rule to hold the next feature of the type checker to.
- **`List(a)`, not `List a` or `'a`.** Type application looks like a call, to
  match the rest of the language. OCaml needs the apostrophe only because its
  type names are lowercase too; here a capital letter already tells a type
  from a type variable.
- **Separate operators for `Int` and `Float`.** The operator alone tells the
  types, and the type checker needs no overloading. Inference depends on it:
  `fun double(x) = x * 2` needs no annotation because `*` can only mean
  `Int`s. A `/` from two `Int`s to a `Float` would break that rule, so there
  is no plain `/` at all.
- **Prefix `-` negates an `Int` and nothing else;** a `Float` that is not a
  literal takes `-.`. Letting `-` negate either was an open question while
  every function was annotated, because allowing it later broke no program.
  That is no longer true: `fun f(x, y) = -x < -y` compiles because `-` says
  `Int`, and would stop compiling the day `-` could mean both.
- **`div` and `mod` round down** rather than towards zero. The sign of `mod`
  then follows the right operand, so `n mod 2 == 1` finds odd numbers and
  `i mod length` stays in range when `n` or `i` is negative.
- **`-1.5` is a parsing rule, not a kind of literal.** A prefix `-` whose next
  token is a `Float` literal means `-.`, so that nobody has to write `-.1.5`.
  Precedence is untouched: `-2.0 ^. 2.0` is `-4.0`, the same shape as `-2 ^ 2`.
  OCaml makes the sign part of the literal and gets `4.` there.
- **Membership is a function, not an `in` operator.** `in` already ends a
  `let` block, so `let found = x in xs` would be ambiguous, and one operator
  over every collection would be overloading.
- **`<>` appends strings and `++` appends lists,** the pair Elixir uses. One
  operator for both would be overloading.
- **`<>` binds tighter than `::` and `++`, which share a row.** A `String` can
  be an element of a list and a list cannot be part of a `String`, so
  `first <> separator :: rest` has one reading that type checks, and that is
  the one it gets. `::` and `++` both build a list from the right and mix
  freely: `a :: b ++ c`. All three sit below arithmetic, so `n + 1 :: rest`
  needs no parentheses, and above the comparisons, so `a ++ b == c` needs
  none either.
- **A list has no named constructors.** `[]` and `::` are constructors in
  every way but their spelling. Calling them `Nil` and `Cons` as well would be
  two ways to write one thing, and since a constructor belongs to one type it
  would take both names from every program. With `[]` a pattern looks like
  the value it matches.
- **Brackets in a pattern hold a fixed number of elements,** and `::` is the
  only way to say "and the rest". `[first, ...rest]` and `[first | rest]`
  would be a second spelling of `first :: rest`.
- **No comma after the last element of a list,** in a literal or in a
  pattern. It is the stricter rule, and it matches calls and constructors,
  which take none either. Allowing it later breaks no program.
- **There is no `..` and no `list[i]`.** A run of numbers is a function, by
  the rule that prefers a function to a new operator, and `1..5` and
  `[1..5]` cannot both be added to the grammar (see the grammar constraints).
  A position in a list has no answer when the list is too short, and failures
  are values: that is a function that returns an `Option`, not an operator.
  It would also be slow in a way that `list[i]` does not look.
- **A list is a chain of cells in JavaScript, not an array.** The language
  builds a list with `::` and takes it apart with `first :: rest`. On an array
  each of those copies the rest, and on cells neither does: building a list
  of 100,000 elements one at a time took under a millisecond with cells and
  20 seconds with arrays, and walking it 1 millisecond against 4 seconds.
  What an array is good at, reaching a position, is not in the language. The
  cell is the object a declared constructor would make, so `match`, `==` and
  printing needed nothing new. A native backend is free to choose again.
- **A string ends on the line it starts on.** A missing quote is then
  reported on its own line, where it is, and not at the end of the file or at
  the next quote. Text that spans lines gets a delimiter of its own, `"""`.
- **`${` and `#{` are errors inside a string.** Either may come to mean "put a
  value here" (see the open questions). If they were plain text today, that
  day would change what existing programs print.
- **`int_to_string` and `float_to_string`, not one `to_string`.** One function
  for both would be overloading. A `to_string` that takes anything needs
  either a constraint that says a type can be written out, or a backend that
  can look at a value and tell what it is, which JavaScript nearly can and
  native code cannot.
- **`midnite run` prints a `main` that is a `String` as its text, and any
  other value the way it is written.** Until there are effects, `main` is all
  a program can say, and a program that builds a report wants the report, not
  a literal with `\n` in it. Inside another value the quotes stay, so that
  `["a, b"]` cannot be read as two elements.
- **`midnite run` runs the program on a second thread, from a script of its
  own.** A thread is the only stack whose size Node.js lets a program choose.
  Its `--stack-size` flag moves the mark that V8 stops at and not the stack
  under it, so a value past the real stack crashes the process without a
  message. The script that starts the thread is a separate file because the
  main thread would otherwise have to read the whole program on its own small
  stack first, and it is where a failure is reported because some failures
  never reach code inside the program: one while Node.js reads it, and
  memory that runs out, which ends a thread with an error and the main thread
  with a dump. The stack is 256 MB: memory is only taken as the stack is
  used, a recursion that never ends is reported in a fifth of a second, and
  four times as much would take half a second and a gigabyte to say so.
- **A loop copies a parameter that a function made inside it reads.** A loop
  has one set of variables for all its turns, where a recursion has one for
  each call, so an `fn` made in the third turn would otherwise read what the
  last turn left behind. Leaving such functions as recursions would be
  simpler, and would make the depth a function can reach depend on whether
  its body happens to hold an `fn`.
- **Parentheses group in a pattern.** `::` made them necessary:
  `(first :: _) :: others`. They cost the grammar nothing, and `(a, b)` is
  still an error, so a tuple pattern stays free.
- **A column counts characters, not bytes.** A string can hold any text, so a
  line can too, and a column in bytes would point to the right of what it
  means after the first `é`.
- **The lambda arrow is `->`,** as in Elm, OCaml and Elixir, and the branches
  of a `match` use it too. `=>` would have bought only a return type
  annotation on lambdas, which they do without (see the grammar constraints).
- **A `match` ends with `end`.** `if`, `let` and `fn` have a fixed number of
  parts, so the last one can run as far to the right as it likes. A `match`
  is a list of branches, and the other list in the language, the declarations
  of a `let`, is closed by `in`. Without a closing word a `|` after a `match`
  inside a branch could belong to either `match` (see the grammar
  constraints), and without tuples, matching on two values means exactly
  that nesting. The price is a line for each `match` and a reserved
  word that would have made a good parameter name.
- **Every branch starts with `|`, the first one too.** The branches then line
  up and can be reordered a line at a time. A type declaration takes no
  leading `|`: its constructors usually fit on one line, and the stricter
  form can be loosened.
- **No shadowing,** as in Elm. This is also the strict choice: allowing it
  later breaks no program, banning it later would. To be revisited if it
  chafes in practice.
- **A name in a pattern never compares.** In Erlang a name that is already
  bound makes the pattern test for that value, and in OCaml it quietly
  shadows. No shadowing leaves one reading, a new value, and makes the other
  two an error.
- **`_` is not a name.** It used to be one: `fun echo(_) = _` compiled and
  `fun first(_, _) = 1` failed with "`_` is already defined". A wildcard
  needs to be repeatable and to have nothing to refer to, in a parameter as
  much as in a pattern.
- **A `match` covers every case and has no unreachable branch.** Both are
  errors, not warnings: there are no warnings, and no failure at run time for
  a missed case to fall back on. An unreachable branch is nearly always a
  mistake in the order of the branches.
- **A `Float` is not a pattern.** `NaN` would never match, and neither would
  `0.3` against `0.1 +. 0.2`. A comparison in the branch says the same thing
  and can be given a tolerance.
- **Constraints will be passed, not copied.** On a native backend a generic
  function that compares needs to be told how: one hidden argument for each
  constraint, or one copy of the function for each type it is used at. Copies
  alone cannot work here. A `fun` whose signature is complete can call itself
  at a new type each time, as in
  `fun depth(x : a, n : Int) : Int = if n == 0 then 0 else 1 + depth(fn () -> x, n - 1)`,
  which compiles today, so the set of types is not known before the program
  runs. Copies remain an optimisation for the calls where it is. The
  JavaScript backend passes nothing, because its `<` and `$equal` look at the
  values, and that is a property of the backend, not of the language.
- **A use that leaves a constrained type open is an error,** as in
  `same(None, None)`. JavaScript could run it, and Elm accepts the like. But
  there would be nothing to pass: no one comparison is right for an `Option`
  of a type that was never chosen, and choosing one quietly, as Haskell does
  for numbers, is a type that comes from nowhere.
- **A type variable that is written has to state its constraint.** Inferring
  it would be less to type, and it would make
  `fun same(x : a, y : a) : Bool` promise less than it says. This is the
  "promise, not a wish" rule again. Only the signature that introduces a
  variable can constrain it, or a local `fun` could change what the function
  around it promised. A constraint that the body does not use is allowed, as
  a parameter that the body does not use is: the signature is what callers
  are promised, and it can ask for more than today's body needs.
- **`round` takes halves away from zero,** as in OCaml, Rust and C.
  JavaScript and Elm round `-2.5` to `-2`.
- **Built-in names cannot be redefined.** That falls out of no shadowing, and
  it means `round` or `floor` cannot name a parameter. Modules would ease it,
  for example as `Float.round`.

## Grammar constraints

Found with throwaway LALR(1) grammars covering declarations, calls, `if`,
`let` blocks, lambdas, `match`, operators and types, written without
precedence declarations so that nothing is hidden. The syntax as chosen
parses without conflicts. These are the walls nearby:

- **A binding that starts with `(`** inside a `let` block, such as
  `(a, b) = pair`, reads as a call on the previous binding's value. A rule
  like "a `(` at the start of a line never continues a call" would resolve it,
  and would be the one place a newline matters. This needs settling if
  tuples arrive, and it is one of the reasons they may not.
- **`let x = …` with no `in`** (F# and Gleam style) conflicts on `(` and `-`.
- **A lambda with `->` and a return annotation** conflicts because a type can
  start with a parenthesised list: `fn (a : Int) : (Int, Int) -> …` could be a
  function type. There is no conflict without the annotation, and none with
  `=>` as the lambda arrow.
- **A parenthesised type that is not followed by `->`** is rejected, so
  `(Int)` and `(Int, Float)` mean nothing on their own today. That leaves
  tuples free to take `(Int, Float)`, and `(Int)` to become grouping or stay
  an error. Whatever tuples do, `(Int, Float) -> Bool` keeps meaning two
  parameters: a function of one tuple is `((Int, Float)) -> Bool`, as its call
  is `f((a, b))`.
- **A standalone signature line** (`square : (Int) -> Int`) conflicts with
  juxtaposed type application (`List a`). It parses cleanly with `List(a)`.
- **A `match` with no closing word** has one shift/reduce conflict: after
  `| A -> match y with | B -> 1`, a following `|` can continue either
  `match`. Two rules remove it. One is `end`, which was chosen. The other
  keeps a `match` open-ended and requires parentheses around one that ends a
  branch of another; it parses without conflicts as well, and is the way back
  if `end` proves too heavy. Going back changes every `match` ever written,
  so it is not a loosening.
- **Room that `end` leaves.** Each of these parses without conflicts, alone
  and all together: a leading `|` in a type declaration, a first branch
  without `|`, several patterns in a branch (`| A | B -> …`), an `if`
  condition on a branch, and a constructor pattern on the left of `=` in a
  `let`. The `where` clause was on this list, and the rest still parses with
  it and with lists, strings and parenthesised patterns in place. So does a
  pattern for the start of a `String`, `"http:" <> rest`.
- **A binding that starts with `[`** inside a `let` block, such as
  `[a, b] = pair`, parses on its own. It conflicts with `list[i]`, the way
  `(a, b) = pair` conflicts with a call: the bracket could continue the
  previous binding's value. One of the two can be added, not both.
- **A binding that starts with `-`**, such as `-1 :: rest = list`, conflicts
  on the minus, which could subtract from the previous binding's value. A
  pattern on the left of a binding cannot start with a negative number.
- **`..` as an operator and `[a..b]` as a form of list** each parse alone and
  conflict together, on what `[a..b]` then is: a list of one run, or the run.

## Open questions

- **Constraints: what is left.** `Eq` and `Comparable` are built in and are
  the only two. Still open: whether a program will ever declare a constraint
  of its own, which nothing needs yet; and what a collection with keys does,
  since a dictionary keyed by a declared type wants an order and declared
  types have none. A `String` is the likeliest key and has no order yet
  either. Modules add one more, a type that hides how it is built and so
  wants to opt out of `==`. A type variable takes one constraint
  today, which is enough only because `Comparable` includes `Eq`; a third
  constraint that neither includes would need a way to write two.
- **Tuples, or none.** Leaning towards none. A declared type does the work
  today, `type Pair(a, b) = Pair(a, b)`, and a record will do it with names,
  which read better than positions. What only a tuple gives is a pair with no
  declaration: two results from one function, two values in one `match`. What
  it costs is a binding that starts with `(` (see the grammar constraints), a
  second meaning for parentheses in a type, and a largest size to pick. To be
  decided with records. Until then nothing is designed so that it needs a
  tuple, and the functions that return one in Elm, such as `partition` and
  `unzip` on lists, are the test of whether records are enough.

  Lists are the first evidence, and it points both ways. Nothing in the
  language itself needed a pair. Functions over lists do, in two places. A
  function over two lists, such as `zip` or the `merge` of a merge sort,
  cannot match both at once: it is a `match` inside a `match`, and where the
  two share an outcome the branch is written twice. And a function that
  returns two lists, such as `partition`, declares a `Pair` and then takes
  its own result apart with a `match` of one branch, because a `let` has no
  patterns. A record would name the two lists and fix the second. It does
  nothing for the first, which is about matching and not about returning.
- **What one character is.** Nothing takes a `String` apart yet, because
  every such function has to answer this first. The candidates are a Unicode
  scalar value, which is what `\u{…}` writes and what the language already
  calls a character; a grapheme cluster, which is what a reader sees as one
  and needs Unicode's tables, in a version, to find; and the backend's unit,
  which is ruled out. Whether there is a `Char` type or a character is a
  `String` of one is the same question from the other side: Elm has `Char`
  as a scalar value, Elixir has graphemes that are `String`s. It decides
  `length`, reversing, taking a prefix, and whether a pattern can match the
  start of a `String`, which the grammar has room for.
- **Putting a value into a string.** `"hello, #{name}"` reads better than
  `"hello, " <> name`, and it is type safe under one rule: what stands between
  the braces is an expression of type `String`, and the literal means the
  `<>` of its parts. A number is then converted where it is written,
  `"n = #{int_to_string(n)}"`, as it is today. What would not be safe, or
  rather not Midnite, is converting whatever stands there: that is the
  `to_string` that takes anything, which needs a constraint or a look at the
  value at run time. Open: whether it earns its place beside `<>`, since it
  is a second way to write the same thing; whether the opener is `#{` or
  `${`, both of which are errors today; and what may stand inside, since a
  string literal there puts a quote inside quotes and the lexer reads a
  string as one token.
- **Strings that span lines.** `"""` is reserved for them. Open: what happens
  to the indentation of the lines, and to the line break after the opening
  quotes. Elixir removes as much indentation as the closing `"""` has.
- **How deep a program can recurse.** On JavaScript, a call that a function
  makes to itself as the last thing it does is a loop, and `midnite run`
  gives every other recursion 256 MB of stack, about two million elements for
  a `map` written the natural way. Open: whether the language promises the
  loop, so that a program may rely on it on every backend, or whether it
  stays something a backend is free to do. A promise has to say which calls
  count. Today two functions that call each other are still calls, and so is
  the natural `map`, which puts an element in front of the answer after the
  call returns; making a loop of that shape as well would lift the limit for
  most functions over lists. A module from `midnite build` runs on the stack
  of whatever imports it, which on Node.js is a few thousand calls deep.
- **No shadowing and the parameters of an `fn`.** The rule covers them, so
  `fn (x) -> …` is an error wherever an `x` is in scope. A parameter also
  cannot share a name with any top-level declaration, which higher-order
  functions make easier to hit: a file with `fun twice(f : (Int) -> Int, …)`
  cannot declare a top-level `f`. If the rule chafes, it will be here first.
  Letting parameters shadow, and nothing else, would be the smallest way out.
  The names in a pattern are under the same rule and meet it the same way:
  `| Some(value) -> …` is an error in a file with a top-level `value`.
- **Numbers.** The goal is math that is not slow the way JavaScript's is,
  about "80% of the way" to fast, and not designed around JavaScript.
  Proposed: `Int` is a 64-bit signed integer and `Float` a 64-bit IEEE double,
  defined by the native target. Undecided: whether overflow wraps or stops the
  program. `^` makes this pressing, since on JavaScript `10 ^ 21` is already
  inexact.
- **Named arguments.** Wanted, because without currying a library function
  takes all its arguments in one call, and several of them often have the
  same type, as in `String.pad(text, 10, " ")`. Open: the syntax, and whether
  a name is required at the call. The early sketch is
  `fun add(~x : Int, ~y : Int)`, called as `add(~x: 1, ~y: 2)`, and the worry
  is that passing an argument then looks like annotating a type. To be
  designed together with records, which write the same pairs of a name and a
  value, and with a pipe operator if there is one, since it decides which
  argument stays unnamed. It has to happen before the first library function
  is published: if names are required, adding one to an existing function
  breaks its callers. The data of a constructor waits for the same decision.
  It is told apart by position today, and `Rectangle(width : Float, …)` is an
  error.
- **Showing where a type was settled.** A parameter or a local value without
  an annotation gets its type from the first use that needs one, and the
  error lands on a later use that disagrees. The hint says so in words,
  "`n` has no annotation, so its type comes from how it is used, and an
  earlier use made it an Int", but not where the earlier use is. Sometimes
  it cannot say even that:

  ```
  fun total(f, x) =
    f(x) + f(1.5) + x
  ```

  The error is at the last `x`, "`+` needs an Int on each side, but this is a
  Float", and nothing says that `f(1.5)` is what made `x` a `Float`. Showing
  the place is two pieces of work, and they can land separately.

  The first is a diagnostic with a second location. `Diagnostics.t` holds one
  location, one message and one hint, and `render` shows one source line. A
  second location with a source line of its own changes what every phase
  prints, and other messages are waiting for it: "`x` is already defined"
  could show the first definition, a call with the wrong number of arguments
  could show the `fun`, and a result that does not fit its annotation could
  show the annotation. Matching added more that name a line in words: a
  branch that can never be chosen and the branch that hides it, a constructor
  or a type declared twice, a `match` that is still open at the end of the
  file, and a branch whose type differs from the first. Lists added an
  element whose type differs from the first one, which could show the first.
  Constraints added one that has nothing to name: where a constraint was
  inferred, as for
  `fun max(a, b) = if a > b then a else b`, the error at `max(True, False)`
  can say that an `Int` or a `Float` is needed and cannot show the `>` that
  needs it. All there is to design is how the output looks.

  The second is the type checker remembering where, and that has questions:

  - *Which use.* A type is often settled in steps and through other names.
    Above, `f(x)` ties `x` to the parameter of `f` and `f(1.5)` makes that
    parameter a `Float`: the first settles nothing and the second does not
    mention `x`. Showing only the use that made the type concrete is simple
    and sometimes puzzling. Showing the whole chain explains it and can get
    long.
  - *Whose mistake.* The first use wins only because of the order of
    checking: left to right, and a declaration after what it mentions. The
    reader may well have meant the later use. The message has to show two
    uses that disagree, not a rule and the code that broke it, and "must be
    a Bool, but this is an Int" leans towards the first.
  - *Where to keep it.* On each type variable when it is solved, which means
    either that `Types.unify` learns about locations or that the checker
    keeps a table beside it. Or nowhere: once an error is found, the
    declaration is checked a second time with a trace. That costs a correct
    program nothing, because a phase stops at its first error.

  One fact bounds all of it. A type never comes from a use outside the
  declaration, or outside the group of functions that call each other, so
  the place to show is always nearby and in the same file.

  When: not scheduled. Whether a second location earns its place is being
  watched as features are added: a message that would be better with one is
  added to the list above, and the length of that list is the argument. If
  it is built, it gets a branch of its own, because it changes no accepted
  program. The branches of a `match` have to agree, and a pattern settles the
  type of what it matches, so matching is the largest source of "an earlier
  use" so far, and the questions above should be answered with it in view.
  With lists and strings, functions are long enough for the missing place to
  cost time.
- **Reporting more than one error.** Each phase stops at its first error. The
  type checker reports a comparison whose type was never settled, or a use of
  a constrained function, only when its declaration ends, so a mistake
  further down in the same declaration is reported first, although it comes
  second in the file. Putting the two in
  order means checking on after an error, which is most of the way to
  reporting several errors in one run. That is a decision about every phase,
  and nothing needs it yet.

Sketched in early notes and not discussed since:

- **Foreign functions:**
  `foreign fun bitwise_and(x : Bool, y : Bool) : Bool = "zig_bitwise_and"`.
- **Visibility:** whether functions are public or private by default, and how
  a module exposes them.
