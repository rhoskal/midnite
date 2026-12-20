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
- **Every parameter is required, and none has a default.** A default is a
  value that a call does not show, and changing it changes every call that
  left it out, without an error. It also has to live somewhere. In the type,
  a function type would carry names and say which can be left out, as
  OCaml's does, and that is where OCaml's inference asks for annotations.
  Outside the type, the compiler fills it in at a call by name, so a name is
  no longer only a check, and the default is lost when the function is
  passed as a value. One name that is called with two arguments or with
  three is also overloading, by count. Elm and Gleam have no defaults
  either. Adding them later breaks no program.
- **`fun` and `fn`, not `let`, for functions.** The parser does not need a
  keyword in front of a declaration; this is for the reader. Standard ML uses
  the same pair, and it leaves `let` to mean local values only, with no
  `let` versus `let rec` and no two idioms for defining a function.
- **A value is never just an `fn`.** `double = fn (x : Int) -> x * 2` is an
  error that points to `fun`. Allowing it would bring back two idioms for
  defining a function, and they would differ in power: a value cannot refer to
  itself, so only the `fun` form could recurse or be generic. That is `let`
  versus `let rec` again. Allowing it later breaks no program.
- **Top-level values have no keyword,** as in Elm. A value is then written
  the same way in a file and in a `let` block.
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
  unobservable, which is what lets a foreign function passed as a value be a
  fresh wrapper each time. A type that holds a function has no `==` for the
  same reason, and keeps everything else.
- **Every other type has `==` without asking for it.** The stricter rule is
  that a type states it can be compared, and it would put that marker on
  nearly every declaration. The reason to withhold equality from a type is to
  hide how it is built, which only an opaque type does. An opaque type keeps
  `==` as well for now, and a way to opt out is an open question.
- **A declared type has no `<`.** An order that came by itself would be the
  order the constructors are written in, so sorting them alphabetically would
  change what a program does. `Comparable` is `Int`, `Float`, `Char` and
  `String`.
- **The order of a `String` is by the numbers of its characters,** which is
  also the order of the bytes of UTF-8 and so costs a native backend
  nothing. JavaScript's own `<` is not that order. It compares UTF-16 units,
  so it puts `"\u{1F600}"` before `"\u{FF5E}"`, and using it would let the
  backend's storage show. Getting it right takes a helper and a `Comparable`
  that is no longer "a JavaScript number" (see "Why characters and the rest
  of `String` are this way").
- **`==` on `String`s does not normalise.** An `é` written as one character
  and an `e` with a combining accent look the same and are not equal. Making
  them equal would put a Unicode table, and its version, into `==`. A function
  can normalise for the programs that need it.
- **A `String` is characters, and nothing can observe how it is stored.**
  JavaScript holds UTF-16 and a native backend will hold UTF-8. A length or a
  position counted in either unit would tie the language to that backend, so
  whatever counts the characters of a `String` or reaches one counts
  characters.
- **A character is a Unicode scalar value, and `Char` is its type,** as
  in Elm. It is what `\u{…}` writes and what a column in a diagnostic counts,
  and it agrees with `==`, which compares scalar values and does not
  normalise. A grapheme cluster, which is what a reader sees as one
  character, needs Unicode's tables, in a version, to find, so the length of
  a `String` could change with the tables: that is a function for a library,
  later. The backend's unit was never a candidate.
- **`$equal` has no shortcut for one and the same object.** `a === b ||` at
  its top would be faster, and it would make `Circle(nan) == Circle(nan)`
  depend on whether the two sides were built once or twice. Sharing has to
  stay as unobservable as it is for functions.
- **Argument names are not part of a function's type.** A name belongs to
  the `fun` that declares it: it is used where that function is called by
  name, and a function passed as a value takes its arguments by position, as
  in Gleam and Swift. OCaml puts labels in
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
  from a use. Modules are the way to have two: the rule holds within a
  module, and between two of them the module's name says which.
- **A constructor cannot be taken for another type with its arguments, and
  can otherwise have its name.** `type Names = List(String)` is an error
  because it reads as an alias and is not one: it declares a constructor
  `List`, and `Names` and `List<String>` stay different types. It reads so
  to whoever applies a type the way Gleam does, with parentheses; the alias
  as this language would write it, `type Names = List<String>`, is an error
  of its own, since what stands there is a constructor. With the
  two written differently the rule is no longer needed to tell them apart.
  It was kept as the stricter one, and dropping it breaks no program.
  `type Thing = Shape(Shape)`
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
- **Every inferred type must be writable as an annotation.** It is why
  `max` could not be generic before there was a `where` clause to write its
  constraint in. It is not enough that the parser takes back what
  `midnite check` prints: giving a function that signature must not change
  what a caller can do. For a callback that can need at most a clock,
  writing `uses Time` on the call would take away the caller's ability to
  make a pure call with a pure callback. `uses e` with
  [`where e fits (Time)`](language.md#bounds-on-effect-variables) keeps it.
- **One `fits` rule, not a way to subtract groups from a call.** Two
  callbacks can contribute to one call, one with a clock already covered
  and the other with a log covered. Subtracting both from the call would
  hide a clock that the second needs. Subtracting from each callback
  separately would work there, but still could not say that what a job
  needs must fit what an adapter takes. `needs fits (allowed)` says that
  directly. `needs fits (Time, allowed)` is the same rule with a clock
  covered. The [examples](effects.md#writing-the-contract) need no second
  spelling.
- **One unknown at most on the right of `fits`.** In `e fits (Time, h)`,
  whatever `Time` does not cover has to go into `h`. In `e fits (h, k)`
  nothing would say which of the two should take it, and a caller might
  need `h` now and `k` only later. There is no smallest answer. Combining
  known contributions, `uses h, k` on the result, has no such choice.
- **A `?` promises a `Bool`, not a pure call.** Otherwise adding the mark
  to `fun late(deadline) = deadline <= now()` would make it an error where
  every other name leaves the requirements to inference. The `Bool` still
  counts towards a complete ordinary signature for recursive calls. A
  written return type goes further: a reader of a signature with no `uses`
  can count on a pure call.
- **`List<a>`, not `List(a)`, `List a` or `'a`.** Angle brackets hold what a
  type is applied to, and parentheses hold what a function or a constructor
  is given: values, or the types of those values. `List(a)` was the first
  choice, as in Gleam, so that applying a type looked like a call. It gave
  parentheses three jobs in one signature, the parameters of the `fun`, the
  arguments of a type and the parameters of a function type, with the last
  two side by side in `f : (a) -> Option(b)`. It also made a type and a
  constructor one text, as in `type Pair(a, b) = Pair(a, b)`. A signature is
  read more often than anything else in a library, and with the brackets it
  is read at a glance. The price is three things. `<` and `>` each mean two
  things, though never in one place: no type stands in an expression. The
  `>` that closes a list can be the first character of a `>=` (see the
  grammar constraints). And an applied type in the text of a doc comment is
  HTML to Markdown, so it has to stand between backticks. `List[a]` costs
  none of the three and was weighed: brackets are a list already, in a value
  and in a pattern, and `list[i]` is still open. OCaml needs the apostrophe
  only because its type names are lowercase too; here a capital letter
  already tells a type from a type variable.
- **Separate operators for `Int` and `Float`.** The operator alone tells the
  types, and the type checker needs no overloading. Inference depends on it:
  `fun double(x) = x * 2` needs no annotation because `*` can only mean
  `Int`s. A `/` from two `Int`s to a `Float` would break that rule, so there
  is no plain `/` at all.
- **An `Int` is 64 bits, and arithmetic that does not fit stops the
  program.** The other answers are an `Int` that wraps round and one that
  grows without bound. Stopping is the one that can still become either: a
  program that ran means the same the day overflow wraps or an `Int` grows.
  The other two cannot be taken back, since a program comes to rely on the
  wrapping, as a hash does, or on a number of any size. It is also what
  `div` by zero does. The size is the native target's: 64 bits are one
  instruction there, which is the goal of math that is "80% of the way" to
  fast, and a size that depends on the backend is one program with two
  meanings. Gleam has that, with an `Int` of any size on Erlang and a
  JavaScript number elsewhere.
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
- **An `Int` has a literal in hexadecimal, and in no other base.**
  Hexadecimal has a use today: the number of a character is written that way
  everywhere else, as in `'\u{1F600}'`, while `Int.to_char` and a comparison
  with `Char.to_int(char)` had to have it in decimal. Binary and octal are
  for bit masks and for the modes of files, and Midnite has neither
  operations on bits nor files. `and`, `or` and `xor` are words for `Bool`s,
  so operations on bits are a design of their own, and the two literals
  belong with it. Until then `0b101` and `0o17` are errors that give the
  number in decimal and in hexadecimal. Elm has the same one base beside
  ten, with the same lowercase `x`. The `x` is lowercase only because that
  is the stricter rule, and `0X1F` sets the prefix apart from its digits
  less well. The digits are in either case because `\u{…}` takes them so.
  `-0x10` is the rule for `-1.5` again and not a kind of literal.
- **A `Float` literal has an exponent, and keeps its point with it.**
  `Float.to_string` wrote `1e+21` and `String.to_float` read it before a
  program could write such a number at all. `1e3` is an error and `1.0e3`
  the literal, because the point is what tells a `Float` from an `Int`
  everywhere else, and a reader should not have to find an `e` to know
  which of the two a number is. The rest is the stricter choice each time,
  so that a number has one spelling: a lowercase `e`, a `-` or no sign, as
  no number takes a `+` anywhere else, and no underscore in an exponent,
  which is never long enough to need one. Each can be loosened later. So a
  literal does not take what `Float.to_string` writes, and the error for
  `1e+21` says to write `1.0e21`. What a text may look like is another
  question, with another answer: `String.to_float` still reads `"1e3"` and
  `"1E+3"`.
- **A `Float` literal that no `Float` holds is an error,** with an exponent
  or without. `1.0e400` would be infinity and `1.0e-400` would be zero, and
  nobody who writes either means that. The line is drawn there because it
  can be: a literal that is only rounded, as `0.1` is, is the nearest
  `Float`, and every `Float` literal is rounded. A text is treated
  otherwise, since a program that reads one cannot stop to ask: a number
  that is too large is `None` there, and one too small reads as `0.0`. The
  rule is the lexer's and not a backend's, on the proposal that a `Float`
  is the same 64 bits on every backend (see the open questions).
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
- **There is no `..` and no `list[i]`.** A run of numbers is a function,
  `List.range`, by the rule that prefers a function to a new operator, and
  `1..5` and `[1..5]` cannot both be added to the grammar (see the grammar
  constraints). A position in a list has no answer when the list is too
  short, and failures are values: that is a function that returns an
  `Option`, `List.at`, not an operator. It would also be slow in a way that
  `list[i]` does not look.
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
- **`Int.to_string` and `Float.to_string`, not one `to_string`.** One function
  for both would be overloading. A `to_string` that takes anything needs
  either a constraint that says a type can be written out, or a backend that
  can look at a value and tell what it is, which JavaScript nearly can and
  native code cannot.
- **When `midnite run` prints `main`, it prints a `String` as its text, and
  any other value the way it is written.** A program that builds a report
  wants the report, not a literal with `\n` in it. Inside another value the
  quotes stay, so that `["a, b"]` cannot be read as two elements.
- **A [command-line program](language.md#command-line-programs) carries the
  type of its action.** With one fixed `Cli.Program` holding a function
  allowed to use all the groups of the host, even a pure action would need
  every one of them when called through the program. The ordinary type
  argument of `Cli.Program<action>` keeps the requirements without a new
  kind of parameter. The constructor is private: `Cli.program` checks the
  argument and result types, and `Cli.run` lets a test supply its own
  handlers. Only the type of the selected `main` asks the host to call it.
  A runtime tag would run a `Program` of the user's own, and a check for a
  call of `Cli.program` in the source would miss a value from another file.
- **[Scheduling](effects.md#structured-concurrency) is a requirement even
  for two pure jobs.** A race can reveal the order chosen by the host. An
  ordinary operation that merely asks permission to race could be answered
  with `Unit`, making that choice look pure. An operation that takes the
  jobs and runs them in its answer has another problem: the jobs would see
  the answering handler's parent instead of the handlers at the call.
  `Task.Concurrent` has no operations. Only the host and the deterministic
  `Task.simulate` supply it.
- **The call that starts jobs owns them.** An opaque handle would keep a
  caller from making up a job but not from returning one, even hidden in a
  function. Joining before returning needs no lifetime in a type. And one
  stateful handler still has one final state: copying it per job needs a
  rule for combining arbitrary values, even functions, and retrying a
  conflicting answer could repeat a write. Let each whole answer take its
  turn instead.
- **[File grants](effects.md#file-permissions) belong to the host, not to
  the type of a function.** A function that needs to write a file can be
  passed a path it may not write. Refusing to start the program would also
  refuse the code it has for dealing with that failure. Granting read access
  with write access would let a program that delivers a report inspect
  earlier reports too.
- **Open each name relative to an open directory.** Resolving a path, checking
  it and then opening it by name leaves time for a symbolic link to take the
  place of a directory. `openat` with `O_NOFOLLOW` protects only the last
  name, so make each name the last in turn, starting with the grant itself.
  A hard link is not a symbolic link: changing the contents of a file by one
  name changes what another name reads. Refuse files with more than one link
  and check the open file before truncating it. Node.js has no `openat`.
  Keep the grants in the command, with a private connection for requests,
  rather than weaken the policy for the JavaScript backend.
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
- **`handle … with … end` answers calls, `match … with … end` takes a
  value apart.** They have the same shape, but `match` first computes its
  subject and then chooses one branch. A handler must be in place *before*
  its target runs, and can answer any number of calls along the way. `try`
  would suggest that a call stops the computation, as an exception does.
- **Every branch starts with `|`, the first one too.** The branches then line
  up and can be reordered a line at a time.
- **A type can have a `|` in front of its first constructor, and its layout
  has one.** The reasons to write it are the ones for branches, and a
  second: the `=` ends the first line, as in every other declaration, and a
  first constructor without a `|` then has nothing to line up with. Elm
  lines it up by starting a line with the `=`, which no other declaration
  here does. The compiler does not ask for the `|`, as it does in front of a
  first branch. A type on one line without it, `type Bool = True | False`,
  is what most languages write, and an error there would only do in the
  compiler what `midnite fmt` is for: the one layout is the formatter's to
  give, as it gives a pipeline a line for each step. Nor could the `|` be
  asked for only where the constructors are on lines of their own, since
  whitespace is not significant. A type with one constructor takes no `|`:
  it has no choice to mark, a `|` in front of a record reads as the start of
  a list that never comes, and this is the stricter rule, which can be
  loosened. The layout takes a line for each constructor however short they
  are, so that a type has one layout and not one for each length.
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
  `fun same?(x : a, y : a) : Bool` promise less than it says. This is the
  "promise, not a wish" rule again. Only the signature that introduces a
  variable can constrain it, or a local `fun` could change what the function
  around it promised. A constraint that the body does not use is allowed, as
  a parameter that the body does not use is: the signature is what callers
  are promised, and it can ask for more than today's body needs.
- **`round` takes halves away from zero,** as in OCaml, Rust and C.
  JavaScript and Elm round `-2.5` to `-2`.
- **A function that returns a `Bool` ends its name in `?`,** as in Elixir
  and Ruby. A prefix does not fit every such function. The library had
  `is_empty` beside `contains`, `starts_with`, `any` and `all`, four shapes
  for one kind of function, with `has_` and `can_` still to come. One mark at
  the end fits them all and reads as the question it is. The price is the
  character: a `?` can never be an operator that follows a name directly,
  which gives up Rust's `value?` for passing a failure on and `Int?` for an
  `Option<Int>`. Neither was wanted. The first leaves a function from the
  middle, which an expression has no way to do, and the second is another
  spelling of a type that has one.
- **The compiler holds the `?` to its word, and asks for it nowhere.** A name
  that ends in `?` returns a `Bool`, and that is checked: it is what makes
  the mark worth reading, and it costs inference nothing, being a return type
  that is written in the name. Ruby and Elixir leave it to convention, and
  Ruby's own `nonzero?` returns a number or `nil`. The other direction is
  style. `is_even` is a correct program, a name is a convention
  everywhere else, as `snake_case` is, and there are no warnings to nudge
  with. It belongs to a linter.
- **Only a function ends in `?`,** as in Ruby. A `Bool` in a value or in a
  parameter is an answer and not a question. For a parameter that holds a
  predicate, as in `fun filter(list, keep?)`, the mark would read well, and
  its type would have to be checked like a function's. That and a reserved
  word with a `?`, such as `match?`, are the stricter choice for now:
  allowing either later breaks no program.
- **There is no `!` to go with the `?`.** Ruby and Elixir mark with it the
  function that changes its argument or raises, and no function here does
  either.
- **`empty?` is `empty$q` to JavaScript, as an export too.** A module could
  export it under its own name, since `export { empty$q as "empty?" }` is
  valid. JavaScript would then have to reach it as `List["empty?"]`, and
  fewer tools read such a module. This is the one place where a name is not
  exported as Midnite writes it, and it is the backend's limit.

## Why modules are this way

Modules are built, with a first
[standard library](language.md#the-standard-library), and
[described](language.md#modules) as they are. These are the choices in them
that someone will want to reopen.

- **A module is a file with a header, not a block closed by `end`.** `end` is
  on a `match` because the grammar had a conflict without it. A module that
  cannot nest and is alone in its file ends where the file ends, so the word
  would close nothing. It would put every declaration of every file one level
  in, and it would make one diagnostic worse: when the last `match` of a file
  forgets its `end`, the module's `end` would close the `match`, and the
  error would come at the end of the file and be about the module. Blocks can
  still be added inside a file that has a header (see the grammar
  constraints). Taking an `end` away later would change every file.
- **A module has the name of its file, enforced.** That is what lets
  `import Geometry` be found from the entry file alone, with no project file.
  Elixir leaves it a habit and can, because it compiles every file of a
  project. Of the rules that enforce, this one has a single spelling in the
  header, in the imports and in the directory. A snake_case file for a
  capitalised module needs a mapping with awkward corners, such as
  `HTTPClient`, and taking the name from the file, as OCaml does, leaves it
  out of a header that is there anyway. The price is capitalised file names.
  The case is compared with the directory's own listing, because macOS would
  open `geometry.nite` for `import Geometry` and Linux would not.
- **A file with no header is a script,** although every file having one is
  the stricter rule. The header of a file that nothing imports says nothing:
  its name is never used and its exposing list has no reader. It would be a
  line on every script and every example. The entry is the file the command
  names, as in Elm, so no file has to be called `Main`.
- **No project file yet.** A module is looked for from the directory of the
  entry, or in the standard library when it has a standard name, and that is
  enough until there are packages: dependencies from elsewhere are the first
  thing that needs a file to list them.
- **A dotted name is a path and nothing more.** OCaml nests modules, and in
  Rust a module sees the private names of the ones around it. Here "private
  unless the header lists it" has no second case: a directory groups files
  for the reader, and `Geometry.Shape` is as far from `Geometry.Point` as
  from any other module.
- **The name in an import is the whole path, whichever file writes it.** A
  module then has one name in the whole program, in its header, in every
  import and in every message. A name that counted from the importing file
  would give `Geometry.Point` a second one, `Point`, inside `Geometry`, and
  moving a file would change the imports written in it as well as the
  imports of it.
- **The header of the entry says where the program is.** With no project
  file, something has to say which directory the dotted names count from.
  The directory the command runs in would make `midnite run ../app/main.nite`
  find nothing. The header is there anyway and already has to agree with the
  path: `module Geometry.Demo` in `Geometry/Demo.nite` puts the program one
  directory up. The path is compared as it was typed, so
  `cd Geometry && midnite run Demo.nite` is an error and not a guess; asking
  the file system where the file really is would accept it, and can come
  later.
- **Without `as`, a module goes by its whole name.** Elixir's
  `alias Geometry.Shape` and Rust's `use` give the last part as the short
  name without anyone writing it. Here every module a file uses has an
  import, so `Geometry.Shape` and `Drawing.Shape` would clash by being
  imported, and what `Shape.` means in a file would be a convention and not
  a line. Elm and Haskell make the file say `as Shape`, and so does this.
  The error for the last part alone says both ways to write it.
- **`as` gives a module its only name in the file,** as in Elm and Haskell;
  in OCaml and Rust the long name stays. With both, one type has two
  spellings in one file, `Shape.Shape` and `Geometry.Shape.Shape`, and a
  message has to pick one. The rule for printing a type is that the file
  could write what it reads, and here it reads exactly what it wrote.
- **The name that `as` gives cannot be the name of a module of the program,
  imported in that file or not.** A type of a module that a file does not
  import still reaches it, as the result of a function of a third module,
  and is printed under its module's whole name. If a file could call
  `Geometry.Shape` by the name of a module `Shape` that it does not import,
  `Shape.Shape` in its messages could be either type. The check needs the
  whole program, so it comes after every file is loaded. It is stricter
  than a program needs to compile, and it means that a program with both
  modules calls neither `Shape` with `as`.
- **A name that starts with a standard one is kept for the library:**
  `List.Extra` as well as `List`. It costs a program nothing it can miss
  yet, and it is the room the library has to grow in without taking a name
  from a program (see "The names of future standard modules").
- **A module is imported before its name is used.** OCaml and Elixir reach
  any module by its qualified name with no line at all. Here the imports of a
  file are everything it depends on, so the compiler finds the files of a
  program from them, and a cycle is reported at a line that someone wrote.
- **The word is `import`, not `open`.** In OCaml, F# and Agda `open` means
  "everything unqualified", which is the one thing the plain form does not
  do, and `open Foo.Bar as Bar` would open nothing. `exposing` says the same
  thing in the header and in an import.
- **Nothing imports everything, and nothing is hidden or renamed.** The
  module's name is how a program says which `map`, where another language
  would overload: a data-first library repeats its names, and Elm's core has
  a `map` in `List`, `Maybe`, `Result`, `Dict`, `Set` and `Array`. Importing
  two of those whole is a clash on the second import. Under no shadowing an
  import of everything also takes every name the module exposes from the
  whole file, including the names it adds later, so a library that added a
  function would break the files that import it. Allowing shadowing would not
  rescue it: the later import would win silently, as in OCaml, and a new
  function in a library could change what a name means in a file nobody
  touched. `hiding` exists to patch those clashes, and its list names what a
  file does not use. Renaming one import has one job, to settle a clash, and
  the qualified name does that at the same length; a renamed function has no
  definition under its new name, and messages in two files would describe one
  function under two names. Each of these can be added without breaking a
  program, and `import Foo exposing (ys as zs)` needs no new word.
- **`Read(..)` exposes a group and all its operations.** A type can be
  useful without its constructors: a caller can pass a value along. A
  [handler](language.md#handlers) for `Read` has to answer every
  operation. Hiding one would leave another module able to name the group
  but unable to handle it. Listing `Read`, `list` and `read` separately
  would obscure which operations go together. Adding an operation to the
  group already changes what a handler must do, unlike adding a private
  helper to a module. An import decides only which names can be written
  without the module in front, so it can list `Read` or `read` alone.
- **A module exposes only what it declares.** A re-export would give one type
  two public names, and every message that prints a type would have to pick
  one. The exposing list would no longer be a module's whole interface in one
  place, and it is one more "everything" form: a name added to the inner
  module could clash in the outer one. Its uses are the front module of a
  package and a prelude. There are no packages, and the prelude is a list of
  imports. To be looked at again with packages.
- **The default imports bring capitalised names only.** Every unqualified
  name that is there by default is taken from every file, by no shadowing,
  and the set could never grow: a function added to it would break each
  program that uses the name. A capitalised name cannot collide with a
  parameter or a local value. This is stricter than Elm, OCaml and Elixir,
  which each open a module of functions. It is a list of imports and not a
  `Prelude` module, because that module would need both an import of
  everything and re-exports.
- **An import of a default module adds to it, and one that adds nothing is
  an error.** After `import Float exposing (round)` a file has `round` and
  still has `Float.floor` and `Some`. The import that replaces the default
  one, as `import Prelude` does in Haskell, makes a line that reads as adding
  a name take others away, and what `Some` means in a file would depend on
  its imports again. Making every such import an error would leave the most
  used modules as the only ones whose functions cannot be listed. So it adds,
  as in Elm. `import Float` on its own and
  `import Option exposing (Option(..))` say nothing, and are errors under
  "pick the stricter rule": a file's imports are written one way, and
  accepting them later breaks no program. The cost comes when a module joins
  the defaults after programs import it by hand: its plain import has to be
  accepted from then on, or those programs stop compiling. `as` is an error
  on a default module for the same reason an import cannot replace one:
  `Float` would still be there beside the new name.
- **A qualified name has no spaces in it.** "Whitespace is not significant"
  is about layout; which characters make one token already depends on what
  touches what, as in `+.`, `1.5` and `::`. The dot that reads a field
  follows the same rule. That keeps a dot with a space beside it free, and
  allowing the spaces later breaks no program. A capitalised name before a dot is always a module for
  the same reason: it is what leaves room for `point.x` (see the grammar
  constraints).
- **A clash is an error where the second name enters scope.** Elm and Elixir
  report it where the name is used, and OCaml lets the later one win. A
  redefinition is reported where it is written today, and because an import
  lists its names one by one, a clash can only come from a line the author
  wrote. It costs `Some`, `None`, `Ok` and `Err` in every file, the way
  `True` and `False` are taken today.
- **Every exposed name is listed.** With `exposing (..)` a helper added
  tomorrow is public without anyone deciding so, which undoes "private unless
  listed" for that module. The file that would want it most is a script, and
  a script has no header.
- **An exposed declaration mentions only exposed types and groups.** This is "every
  inferred type can be written as an annotation" carried across modules. Elm
  allows the other thing, and the importer then holds a value whose type it
  cannot write, and `midnite check` would print one. The check is on the
  inferred type, since an exposed function needs no annotation.
- **A type prints the way the file being reported on would write it.** The
  same rule again. Always bare gives "expected a Shape, but this is a Shape"
  for two types from two modules, and always qualified gives
  `Option.Option<Int>` in every message.
- **`main` is listed to be run and cannot be imported.** If it were never
  listed, the command would reach a private name, and nothing in the header
  would say that the module can be run. If it were a name like any other, as
  in Elm, another module could depend on `App.main`, and `main` is the
  choice of what to run, not an API for the module. A program that another
  file should be able to run as well can be exposed under another name.
- **Imports cannot form a cycle,** as in Elm and OCaml; Elixir allows one. It
  is what makes the rest simple. The types of a module are known before
  anything that imports it is checked, which is why an exposed function needs
  no annotation, and the order of values needs no analysis across modules: if
  a value in `App` mentions `Shape.unit`, then `App` imports `Shape`, and
  `Shape` cannot import `App`.
- **Each phase covers the whole program before the next starts.** Going
  module by module would report a type error deep in a dependency before a
  syntax error in the entry. Reading the files is one walk along the imports,
  and each file is parsed as it is reached, so a missing module, a wrong
  name, a cycle and a syntax error are all errors of the first phase, and
  which comes first is fixed by the order the imports are written in.
- **The standard library is inside the compiler.** One binary, nothing to
  find when it runs, and a library that cannot be of another version than the
  compiler. Elm fetches its core as a package, and OCaml and Elixir install a
  directory beside the compiler. Its module names are reserved, but a
  library module need not be imported by default. An explicit import for
  `Console` keeps `Write` and `Error` free for a program to declare.
- **A function lives in the module of the type of its first argument.** That
  is "data first" applied to modules, and it is why converting an `Int` to a
  `Float` is `Int.to_float` and not `Float.from_int`. There is no flat
  `round` beside `Float.round`: it would be a second spelling of one thing,
  and a name taken from every program. It is also why joining is
  `List.join(words, ~separator = ", ")`, as `Enum.join` is in Elixir. Elm
  and OCaml have it in `String`, with the separator first. `List.range` and
  `Cli.program` are named for what they build. `Int.range(1, ~through = 5)`
  would say nothing of what comes back. An operation belongs to its group:
  `Console.write_line` does not work on the text, it sends it somewhere.
- **The functions of `List` are loops, at the price of walking twice.**
  `List.map` written the natural way puts each element in front of the
  answer after its call to itself returns, so it is as deep as the list is
  long, and a module from `midnite build` runs on a stack that holds a few
  thousand calls. A library function that stops at 7,000 elements is not one
  to build on. So each calls itself as the last thing it does, which the
  backend turns into a loop, and the ones that keep the order build their
  answer from the back and reverse it. The other way out was a foreign
  function that fills the cells in place, in one walk; it was left because
  the library is the first program of any size in the language and should
  be written in it. If the language comes to promise loops for more shapes of
  call (see "How deep a program can recurse"), `List.nite` can go back to the
  natural definitions and nothing else changes.
- **`List.fold` gives its function the value so far first,** as in OCaml;
  Elm and Elixir give it the element first. It is "data first" for the
  function that is passed in: one that adds an element to something takes
  that something first, so it can be handed to `fold` as it is.
- **A position counts from 0, and a range includes both its ends.**
  `List.at(list, ~index = 0)` is the first element, as with `List.nth` in
  OCaml and `Enum.at` in Elixir. A negative position is `None`; in Elixir it
  counts from the end, which turns an arithmetic slip into an answer.
  `List.range(1, ~through = 5)` ends with 5, as in Elm and as `1..5` does in
  Elixir, and
  is empty when the first number is the larger one, where Elixir counts
  down.
- **The first functions over lists and strings are few.** Adding one later
  breaks no program, and each of these needs a decision that was not ready.
  A sort has to say where a `Float` that is not a number goes. `sum` would be
  two functions, one for each type of number. Changing the case of a
  `String` needs Unicode's tables (see the open questions). There
  is no `String.empty?`, because `text == ""` says it; `List.empty?` is
  there because `list == []` needs elements that can be compared.
- **Every value after the first has a name in the library.** The library is
  where the language is first read, so it uses what the language has, and it
  could change every call it wanted to: nothing was published. Named
  arguments are there so that a call says what its values are, which a row
  of values in other languages does not: `List.take(list, ~count = 3)`,
  `List.join(words, ~separator = ", ")`, `List.range(1, ~through = 5)`. The
  rule has no judgement in it, so the next function needs none: what a
  function works on comes first without a name, a function that it applies
  has none either, and every other value has one. A test holds the library
  to it. Two narrower rules were possible. One names only a third value and
  later, and names nothing, since no function takes three. The other names
  a value that has the type of one before it, because those two can change
  places without an error; it gives
  `String.starts_with?(url, ~prefix = "http")` a name and
  `List.take(list, 3)` none, and a reader has to know why. What the rule
  costs is a name that says little where the function says it already, as in
  `Option.with_default(option, ~fallback = 0)`, and a `List.fold` whose
  first value follows its function, since an argument with a name comes
  last: `List.fold(numbers, add, ~initial = 0)`.
- **A function that the library keeps to itself names its values too.**
  Nobody calls `partition_onto` but `List`, and the reason for the names is
  stronger there than in what a module exposes: a function that carries its
  answer along takes two lists of one type side by side, `kept` and
  `others`, or two `Int`s, and those change places without an error. The
  code of the library is also what a newcomer reads to see how a function is
  written, and with a rule for what is exposed and none for the rest it
  would show two ways and not say which is meant. What it costs is a longer
  call where the name says little, `length_from(tail, ~count = count + 1)`.
  What it gives beside the check is a call that shows what a turn of the
  loop changes, since a value that is passed on as it is needs no `=`:
  `partition_onto(tail, f, ~kept, ~others = head :: others)`.
- **In the library a pipe is for two calls or more.** Without a rule that a
  test can hold, one function is a pipeline and its twin in the next module
  is three calls inside each other. So a call whose first argument is a call
  is a pipeline, and one call is a call, because
  `list |> length_from(~count = 0)` says nothing that
  `length_from(list, ~count = 0)` does not; Credo, the linter of Elixir, has
  a check against a pipe of one step. A constructor is left out:
  `text |> as_int() |> Some()` reads as a step where nothing happens to the
  value. The rule reaches a call that only turns an argument into what the
  next one takes, which is why `String.pad_start` has a `padding` beside it
  and not `repeat(Char.to_string(fill), …) <> text`. Neither this nor the
  names is a rule for a program: both are for a linter to offer, if one is
  built.
- **The end of a range is `~through`.** `to` would be the shorter word, and
  in Swift it leaves the end out, where `through` includes it. A range here
  includes both its ends, and the name says so. Its start has no name, as
  the first value never has: `List.range(~from = 1, ~through = 5)` would be
  an exception for the one function that has no data.
- **`List.zip` takes its two lists by position.** It works on both alike,
  and the order of the two is the order within each pair. The word that
  would read well for the second is `with`, which is reserved.
- **`List.zip` stops at the end of the shorter list,** as in Elm, Elixir and
  Haskell, and does not answer with an `Option` when the lengths differ, as
  Base does in OCaml. A list is often zipped with one that is long enough on
  purpose, such as a range that numbers its elements, and an `Option` there
  would have every call take apart an answer that is always there. Neither
  choice can be changed later without breaking programs, so the rule of
  picking the stricter one does not choose between them.
- **`Result<value, error>`, the value first,** as in OCaml and Rust; Elm puts
  the error first. It is "data first" once more: the value is what the type
  is about and what the functions over it will work on, and the error is the
  rest. It is hard to change once annotations are written against it.
- **`with_default`, not `unwrap`.** Rust and Gleam call it `unwrap` or
  `unwrap_or`, and in Rust the plain `unwrap` is the one that stops the
  program, which nothing here does. `with_default` says what the call gives
  back and reads with the data in front: an `Option`, with a default. It is
  the same function under one name in `Option` and in `Result`, as `map` is
  in those two and in `List`: the module's name says which, where another
  language would overload.
- **`Result.map` works on the value, and the error has `map_error`.** The
  value is what the type is about, so the plain name goes to it, by the same
  rule that puts it first in `Result<value, error>`. `Result.with_default`
  throws the error away without looking at it; a function that takes the
  error to make the default is one more that can be added.
- **A primitive is declared in the library's source and implemented by each
  backend.** The alternative that keeps it in the compiler leaves `Float.nite`
  without `round`, so the source of a module is not its listing.
  The one that names backend code in the declaration, as in the early sketch
  `foreign fun … = "zig_bitwise_and"` and in Elm's kernel files, cannot serve
  two backends with one string. OCaml's `external … = "%addint"` is the model:
  a name that every backend knows. The signature is complete because there
  is no definition for a type to come from.
- **Only the standard library declares a foreign function.** One is trusted
  to need only what its signature allows and to return what it says, and
  nothing checks that. `foreign` is not reserved, so the rule
  takes no name from a program.
- **A standard module is loaded only where it is used.** A module of the
  program is imported in JavaScript by every file that imports it, used or
  not, because the language promises that its values are computed. The
  library is exempt: every file imports its default modules without saying
  so, and no program of one file would build to one file. Nothing can tell
  the difference as long as no top-level value of the library can stop the
  program, which the library has to keep true. `midnite run` describes only
  the types that `main` is made of, for the same reason.
- **One ES module for each module, each with its own `$` helpers.** The
  output mirrors the source, JavaScript's own modules compute the values in
  the order the language promises, no name has to be rewritten to keep
  modules apart, and a JavaScript program can import what any module exposes.
  The helpers can be copied because nothing compares by identity, which
  `$equal` already had to guarantee: two modules with a copy each exchange
  lists and agree on `==`, `match` and `++`. A module is imported as `$Shape`
  because JavaScript has one namespace where Midnite has several, and
  `import * as Shape` beside a constructor `Shape` does not load. The dots of
  a name become `$` too, `$Geometry$Shape`: an underscore there would give
  `Geometry.Shape` and a module called `Geometry_Shape` one name. One file
  for a whole program, and one shared module of helpers, give smaller output
  and the same behaviour, so either can come at any time.
- **Without `-o`, the output of a build is beside the source, file by
  file; with it, the entry is at the top of the output.** The first is the
  only layout in which an entry called `Geometry.Demo` and the
  `Geometry.Shape` it imports both sit where their names say. The second is
  for the entry that is given a name and a place of its own: it is written
  there, whatever its module is called, and the other modules below it. So
  the entry is compiled for one place or the other, and the JavaScript of
  the same program differs in the paths of the entry's imports.
- **A script exports everything to JavaScript.** Exporting only `main` would
  be stricter, and it would be a rule about nothing: to Midnite a script
  exposes nothing either way. A file meant to be used from JavaScript should
  have a header.

## Why records, names and pairs are this way

Names for the data of a constructor, reading a field with a dot, updating a
value, named arguments, pairs and patterns in a `let` are built. They were
designed as one thing, because each writes a name
beside a value. These are the choices in them that someone will want to
reopen.

- **A record is a constructor whose data has names, not a new kind of type.**
  Elm's records are structural: `{ x = 1.0 }` needs no declaration, and
  `fun x_of(point) = point.x` is generic in every record that has an `x`.
  That asks for no annotation anywhere and lets any two records share a
  field, and it is paid for elsewhere. Every inferred type can be written, so
  a type gets a second kind of variable, as in `{ r | x : a }`. A record type
  is then spelled out in every annotation and every message, or it gets an
  alias, and an alias is a second spelling of one type, which nothing else
  here has. A type that is its own shape cannot be opaque. And on a native
  backend a function that is generic in a record has to be told where the
  field is, the way it is told how to compare. Declared, `Point` is a type
  like `Shape`: one spelling, exposed with its constructor or without, one
  layout, and a field that is misspelt is an error at the dot and not where
  two shapes meet. The names serve the data of every constructor, which had
  waited for this.
- **No braces, and no `record` keyword.** `Point(x = 0.0, y = 0.0)` reads as
  a call with named arguments, which is how Kotlin, Swift, Gleam and Python's
  dataclasses build theirs. A literal in braces does not say what it builds.
  With declared types the compiler would find that from the names of the
  fields, or from where the value is going, and the second is a type that
  comes from a use. `record Point(x : Float, y : Float)` would spare the name
  that `type Point = Point(…)` writes twice. It would also be a second way to
  declare one thing, and it would leave the named data of a type with several
  constructors to `type` all the same. The price is that name written twice,
  as in `type Meters = Meters(Float)`.
- **The type of the value says which field a dot reads, and an annotation is
  required where nothing says the type and the name is shared.** This is the
  first place where a type decides what a name means; everywhere else the
  spelling decides the type, as `*` says `Int`. Three other rules were
  weighed. A field could belong to one type in a file, as a constructor
  does, so that `value.x` says what `value` is. That needs no annotation
  ever and is the stricter rule, and its price is more than names: `id` and
  `name` would force a module for each type, two such modules could not
  both be imported with `(..)`, and a field of a value from another module
  would need an import or a module in the middle of the read, as in
  `parts.List.rest`. OCaml and Haskell both began there and left. The type
  could always have to be known, as in Gleam, and then
  `fun x_of(point) = point.x` needs an annotation in every program. Or a
  function could be generic in "any type with an `x`", through a constraint
  that holds a field: structural records by the back door, passed on a native
  backend like any other constraint. Going from the first of these to the
  rule that was chosen breaks no program, so starting there would have been
  safe. It was judged a stage to skip.
- **A read waits for the end of its declaration.** The simpler rule is
  reading order: the type has to be known at the dot. Then
  `user.name <> describe(user)` is an error and
  `describe(user) <> user.name` is not, and until now the order of two uses
  decided only which of them a message blames, never whether a program
  compiles. The checker already waits this way for a comparison.
- **Each field decides alone.** The compiler could look for the one type that
  has every field that is read. Then a field added to a type far from a
  function could change what the function takes, without an error. Alone, a
  field either belongs to one type in scope or decides nothing.
- **The dot is for a type with one constructor.** A field that every
  constructor of a type has, with one type, could be read as well. Allowing
  it later breaks no program.
- **`=` gives a value and `:` gives a type.** The early sketch of a named
  argument was `add(~x: 1, ~y: 2)`, and the worry was that passing an
  argument looked like annotating a type. `name : value` parses as well as
  `name = value` does; the choice is for the reader. It holds in every place
  that writes a name beside something: a field, a parameter, an argument.
- **A name at a call is a check.** Named arguments are written in the order
  the function declares them, after the others, and they are passed in the
  order they are written. Nothing is matched up, so a name never reaches the
  types or a backend, and passing a function as a value only drops the
  check. Any order would be a loosening, and it would give the backend
  arguments to move.
- **A name is required where it is declared.** The author of a function
  decides which arguments a call has to name. The other rule, that every
  parameter can be named at any call and none has to be, keeps
  `String.pad(text, 10, " ")` legal, which is the call that names exist to
  prevent, and makes the name of every parameter of every exposed function a
  thing that callers depend on. Making a required name optional later breaks
  no program.
- **`~` marks a named parameter where it is declared and where it is passed,
  and the data of a constructor has none.** The declaration needs a mark,
  because every parameter has a name and only some are for callers. The call
  does not need one, since `width = 3` between the parentheses of a call can
  be nothing else, and has it for now, as in OCaml (see the open questions).
  A constructor's data is marked by having a name at all, so it is written
  `x : Float` and `x = 0.0`. That keeps the mark that is on trial out of
  every record and every pattern.
- **The shorthand is the argument without its value.** `Point(x, y)` and
  `pad(text, ~width)`. Without it the names that a pattern gives would nearly
  always be written twice, `Rectangle(width = width, height = height)`,
  because no shadowing leaves a part few other good names. Only a name on its
  own is read this way, so that `Point(y, x)` is an error.
- **A constructor names all of its data or none.** Unnamed data in front of
  named, as in a `fun`, would work. All or none is the stricter rule and
  leaves a constructor one of two things in every message.
- **An update names its constructor,** as in Gleam: `Point(..point, x = 3.0)`.
  Elm's `{ point | x = 3.0 }` would bring braces in for this alone, and it
  does not say what `point` is, so it would have to wait for a type the way a
  read does. `point with (x = 3.0)` conflicts with `match … with`. The `..`
  is the one of `Shape(..)`, "all of them", and not a range: a run of
  numbers is `List.range`.
- **A pair is a declared type of the library, not syntax.** What a tuple
  gives is two values with no declaration: two results from one function,
  two values in one `match`. What it costs is a binding that starts with `(`
  (see the grammar constraints), a second meaning for parentheses in a type,
  and a largest size to pick. `Pair(a, b)` is declared once, in the library,
  and costs none of the three: its binding starts with a capital, its type is
  written like any other, and it holds two because its declaration says so.
  The price is the word, as in `match Pair(left, right) with`. `(a, b)` as
  another way to write one can be added without breaking a program.
- **Two values, and no more.** Past two or three, which value stands where is
  hard to remember, and a name for each reads better. Elm stops at three.
  Two is the stricter rule, and what a function returns in threes has so far
  always had names worth writing.
- **A pattern before `=` cannot fail, and stands only in a `let`.** In
  Elixir `{:ok, value} = result` fails while the program runs when the result
  is an error. Here nothing fails that way, so `=` takes only a pattern that
  covers every value. At the top level a value is exposed, ordered and
  printed by its name, and one definition with two names changes each of
  those. The cost is that a file and a `let` block no longer hold exactly
  the same declarations. Allowing it at the top level later breaks no program.
- **[`<-` answers the `let`, not the function](language.md#fallible-bindings).**
  An inner block that reads numbers can give `None` and let the outer block
  supply a default. Moving that inner block into a helper changes nothing.
  The constructor before `<-` says which failure to pass on, even when the
  right side has no type yet. Its contents must match every success: there
  is no error to pass on when `Ok(Some(x))` meets `Ok(None)`.
- **`Unit = …`, not `_ = …`.** A binding with no name must still say what
  the answer is. If `step` starts returning a `Result<Unit, Problem>` instead
  of `Unit`, `Unit = step(n)` stops compiling where the error needs handling.
  `_ = step(n)` would quietly lose the error. A `Unit` is a constructor, so
  the rules for patterns already do the check. `Ok(_) <- step(n)` can
  ignore the success because it still passes on the error.
- **There is no `match` on several values at once.** `match left, right with`
  parses, with `| [], _ -> …` for a branch. It would be a second way to write
  what `Pair` does, for the sake of one word.

## Why the pipe is this way

The pipe is built, and [described](language.md#the-pipe-operator) as it is,
and so are the two functions that
[chain an `Option` or a `Result`](language.md#chaining-an-option-or-a-result).
That the piped value is the first argument was never open: the library is
data first, and every other value has a name. These are the choices in the
rest that someone will want to reopen.

- **The right of a pipe is a call, with its parentheses.** Elm, F#, OCaml
  and Gleam pipe into a bare name, `numbers |> List.length`. Here a call has
  parentheses and a name without them is the function as a value, in every
  place, and that would be the one place where a bare name is called. It
  would also be a second spelling of `numbers |> List.length()`. Elixir
  takes both, and its formatter writes the parentheses. An `fn` on the right
  would take the rest of the pipeline with it, since its body extends as far
  to the right as it can. Allowing either later breaks no program.
- **Anything that can be called can stand there, not only a name.** The
  narrower rule would take `f()`, `Shape.area()` and `Some()` and refuse
  `adder(3)()` and `button.on_click()`. It buys nothing: the one rule, that
  the value goes in front of the arguments of the call on the right, already
  says what each of them means.
- **The value is always the first argument.** Gleam reads `x |> f(a)` as
  `f(x, a)` and, where that does not type check, as `f(a)(x)`. What a call
  means would then depend on a type, and an error in a piped call would have
  to be about one of two readings. There is no mark for another place
  either, as in Gleam's `x |> f(a, _)`: it would be a second way to write an
  anonymous function, and `_` has no value here. A value that is not the
  first argument of the next step gets a name.
- **A pipe keeps the [evaluation order](language.md#evaluation-order) of a
  call.** In `read() |> first()() |> second()()`, `second()` runs before
  `first()` and both before `read()`. The functions they give back are
  called in pipeline order. Reading first would be natural on the page,
  but then rewriting the pipe as `second()(first()(read()))` could change
  the program. Even in pure code it could change which arithmetic error
  stops it. A `let` already says what has to happen first.
- **A piped call gives its named arguments by name.** The pipe could have
  let them go, on the grounds that a pipeline is short. A pipeline is where
  a call is read fastest, and `|> List.take(3)` is the call that the names
  are there to prevent. It also keeps the pipe from changing anything but
  where one value is written: a piped call becomes a direct one, and back,
  by moving that value.
- **`|>` binds more tightly than the comparisons and more loosely than
  everything that makes a value.** This is where Elixir has it. In Elm it is
  the loosest operator, so `numbers |> List.length == 3` pipes into a
  comparison, and what a pipe can take whole there, `ready and done |> f`, is
  a `Bool` that nobody pipes. As the tightest, like the dot of a method
  call, `a ++ b |> List.reverse()` would reverse `b` alone and say nothing,
  and a line that starts with `|>` reads as working on all of the line above
  it. The three differ in what a program means, not in which programs
  compile, so none of them can be changed for another later, and the rule of
  picking the stricter one does not choose.
- **An operator after the call on the right is an error.** By the table,
  `x |> f() + 1` is `x |> (f() + 1)`, which pipes into something that is not
  a call. Since the right of a pipe has to be a call, the parser could stop
  there and read `(x |> f()) + 1`. A pipe would then bind more tightly on
  its right than on its left, which no row of a table says, and
  `a + b |> f() + c` would group in a way that has to be learnt. The error
  is the stricter rule, and reading it the other way later breaks no
  program.
- **A pipe after an `if` belongs to its `else`.** It is the rule for every
  operator, and here it bites, because a pipeline is written down the page
  and the line that starts with `|>` looks as if it took everything above
  it. A rule against it would have to make the line break count, or refuse
  `if c then a |> f() else b |> g()`, which is what was meant. It is left to
  the formatter to show by its indentation.
- **`and_then`, not `flat_map`.** The name reads as what a program does with
  it: this, and then that. `flat_map` says how it is done, a `map` and a
  `flatten`, fits beside `List.flatten` and would bring a `List.flat_map`
  after it. `bind` is Haskell's word and says nothing to anyone else, `try`
  reads as catching an exception, and `then` is reserved. `and_then` had
  been held back because it reads well only after a pipe.
- **A pipe is a node of its own in the AST, not a call that the parser makes
  of it.** As a call it would cost the type checker and the backend nothing,
  and a function that calls itself through a pipe would be a loop with no
  work. But a message has to speak of what is written:
  `numbers |> List.length(1)` passes one argument between its parentheses,
  and a call would report two. A hint would show the direct call to someone
  who wrote a pipeline, and a formatter could not print the pipe back.
- **A `|` after a value starts the next branch in a `match`, whatever was
  meant by it.** Everywhere else it is the error for what a shell writes for
  a pipe. The parser could tell the two apart inside a `match` as well, by
  reading ahead for the `->` of a branch, but a branch that is itself a
  mistake has no `->` where one is looked for: two patterns with a `|`
  between them, a guard, `first : rest`. Those have messages of their own,
  and a guess would take them away. So the parser keeps the one thing it
  needs to know, whether a `match` or a list is open with no parenthesis
  opened since, and guesses nothing.
- **`>>` and `<<` are the parser's to report, and say nothing about
  functions between numbers.** The lexer cannot make one token of two `>`:
  `List<List<Int>>` ends with two, and that type has a message of its own.
  In C and the languages after it the two are shifts, so the hint about
  making one function of two is left out where a number stands on either
  side. Nothing shifts the bits of an `Int` yet, so there is nothing to say
  in its place.

## Why characters and the rest of `String` are this way

[`Char`](language.md#characters) is built: its literal and its pattern,
`==` and `<`, and its functions. So is what
[counts the characters of a `String`](language.md#the-characters-of-a-string)
and reaches them, what
[splits one, replaces a part of it and trims it](language.md#splitting-replacing-and-trimming),
what [reads a number from one](language.md#reading-a-number), the
[pattern for the start of one](language.md#a-pattern-for-the-start-of-a-string)
and [its order](language.md#the-order-of-a-string). That a character is a Unicode scalar value, that everything
counts characters and that `==` does not normalise were settled before. These
are the choices in the rest that someone will want to reopen.

- **The test for each function was a second backend.** JavaScript is the
  only backend and will not stay the only one, and its strings have a
  function for nearly everything here, each a little off. `length`, `slice`
  and `padStart` count UTF-16 units. `split("")` and `replaceAll("", …)` cut
  between them. `trim` goes by a list of its own, `<` compares units,
  `Number` reads `""` as zero, and `toUpperCase` follows the Unicode version
  of the engine. Taking any of them as the definition would have made the
  language whatever JavaScript does. So each function is said in characters
  and held to one test: a backend that stores UTF-8 and links no Unicode
  library has to give the same answer, at a cost that it would have chosen
  itself. What fails the test is not in this round.
- **With four of them, nearly all the others could be written in Midnite.**
  `String.to_list`, `List.to_string`, `Char.to_int` and `Int.to_char` are
  enough to define every other function here except the two that read a
  number, which have to know how large a number the backend holds and how to
  round one. A backend will implement more than those four itself, for
  speed. The property is worth keeping all the same: a function over text
  that could not be written from those four would be leaning on its backend,
  and a definition in Midnite is something to test a backend's own against.
  As built, a backend supplies `String.length`, `String.take`,
  `String.drop` and `String.to_list`, each a walk that it does without
  making a cell for every character. The rest is Midnite: `String.at` is a
  `drop`, a `take` and a `match`, which is also what keeps a foreign
  function from building an `Option`; a pad is `String.repeat`; and
  `List.to_string` is a fold with `<>`. Each of the two that read a number
  is a function in Midnite around two that the backend supplies and `String`
  keeps to itself: one says whether the text writes a number that the
  backend holds, and the other reads a text that does. So the `Option` is
  built in Midnite, and what a platform reads numbers with, `Number` in
  JavaScript or `strtod` in C, is only ever handed a text that has passed
  the check. Neither is the definition, and each reads more than a number:
  white space around it, `0x`, `Infinity`.
- **A `String` always holds whole characters, and `Int.to_char` is what
  keeps that true.** If a `Char` could be any number up to `10FFFF`, half of
  a UTF-16 pair would be one, `List.to_string` could put it into a `String`,
  and that `String` would have no UTF-8 at all. So `Int.to_char` returns an
  `Option`, and every function that cuts a `String` cuts between two
  characters. It is also what lets a backend search by bytes or by units and
  answer for characters, as `String.contains?` does today.
- **No function promises a position in constant time.** A `String.at` that
  had to be fast would decide how every backend stores a `String`: four
  bytes for each character, or an index beside the text. Said as a walk, it
  leaves UTF-8 and UTF-16 as they are, and a backend that does better breaks
  nothing. `String.length` is the same promise.
- **A `Char` is written between single quotes,** as in Elm, OCaml and Rust.
  `?a`, as in Elixir and Ruby, collides with the `?` that ends the name of a
  predicate: after a name it is part of that name. Double quotes with the
  type deciding, as in Swift, would make `"a"` a `Char` here and a `String`
  there, which is a type that comes from a use. A prefix, as in `c"a"`, is
  free and reads like nothing else in the language. No literal at all, with
  `Char`s only out of functions, leaves no pattern for one. The price of
  the quotes: `'a'` was an error that pointed to `"a"`, for those who write
  a `String` that way, and is a type error now where a `String` was meant.
  The message for that mismatch says the same thing.
- **Each literal escapes its own quote and not the other's.** `\'` in a
  `String` was an error already, and `\"` in a `Char` is its mirror. Most
  languages take both in both, which is two ways to write a `"` in a `Char`.
  Allowing either later breaks no program.
- **The lexer knows a few blocks of Unicode, for one message.** `'é'` typed
  as an `e` and an accent is told from `'ab'` by a character that shows as
  part of its neighbour: a combining accent, a variation selector, the
  joiner of an emoji, the tone of a skin, a letter of a flag. Those are
  blocks, which Unicode does not move, and they choose between two errors
  and nothing else. No program means something else because of them, which
  is why this is not the data that the library does without.
- **`Int.to_char` checks its number in Midnite.** The backend's part is a
  foreign function that `Int` keeps to itself, which makes a `Char` of a
  number that is known to be one. So the ranges are written once for every
  backend, and no foreign function has to build an `Option`, which would
  have each backend know how a declared type is laid out.
- **A `Char` is a number to JavaScript, not a string of one character.** As
  a string it would be compared by UTF-16 units, which is the wrong order
  between a character of two units and one from `E000` to `FFFF`, and the
  helper that compares a type left open could not tell a `Char` from a
  `String`. As a number, `==`, `<` and a pattern are JavaScript's own, and
  `Comparable` stays "a JavaScript number" until `String` joins it. The cost
  is in printing, which has to know a `Char` from an `Int`, and `midnite run`
  carries the types of `main` already, to know an `Int` from a `Float`. A
  native backend holds a `Char` in 32 bits. Neither can be observed.
- **`length`, `at`, `take` and `drop` are the four that `List` has, and
  there is no `slice`.** A slice has to say whether its end is included,
  what a negative position means and what happens past the end, and
  languages disagree on each. A `drop` and then a `take` say it with rules
  that the library has already. `String.at` is there because `List.at` is,
  though both walk. The stricter choice was to leave it out, as Rust does,
  and let `String.to_list(text) |> List.at(~index = 2)` show the cost.
- **The fill of a pad is a `Char`.** This is the function that waited for
  `Char`. A `String` there has two cases with no good answer: an empty one,
  and one that is longer than the gap, which JavaScript cuts, so that
  `"7".padStart(3, "ab")` is `"ab7"`. A `Char` has neither. The two ends are
  `start` and `end`, the words of `starts_with?` and `ends_with?`; `left`
  and `right` are wrong for a script that is written from the right.
- **A `String` is walked as a list.** There is no `String.map`,
  `String.fold` or `String.any?`: `String.to_list` gives a list, and `List`
  has them. That is a cell for each character, on any backend, where a
  function over the `String` itself would make none, so a large text is
  costly to walk this way. Functions that walk in place can be added without
  breaking a program (see the open questions), and were left until programs
  show which are wanted.
- **`Int.to_char` and `List.to_string` are where the rule puts them.** A
  function lives in the module of its first argument, and the rule was kept
  where it reads oddly instead of bent: `Char.from_int` and
  `String.from_list` would be the first two functions of a second
  convention. Elixir has `List.to_string` under that name. `String.to_int`
  is the same rule, where other languages have `Int.parse`.
- **The empty `String` is found before every character and at the end.**
  `String.contains?`, `String.starts_with?` and `String.ends_with?` are
  built, and all three say `True` for `""`: it is at the start, at the end
  and everywhere between. Splitting on it then gives
  `["", "a", "b", "c", ""]`, as in Rust and Elixir, by the one rule that
  holds for every separator: a part more than the times it is found, and
  `List.join` undoes the split. JavaScript, Elm and Go give the characters,
  `["a", "b", "c"]`, which is what someone who writes it mostly wants. That
  takes an exception at each end, it is the one input for which JavaScript's
  own `split` returns an empty list, and it is a second way to get the
  characters, as `String`s. Giving the whole text back, `["abc"]`, is
  harmless, and says that `""` is found nowhere, against `contains?`. None
  of the three can be changed for another later, so the rule of picking the
  stricter one does not choose among them. The strict choice was a separator
  that cannot be empty, a `Char`, as in OCaml's `split_on_char`, at the
  price of `", "` and `"\r\n"`.
- **`String.split` returns a `List<String>`, although the list is never
  empty.** A type for a list that cannot be empty would say so, and was
  weighed. What it buys is one thing, a first element without an `Option`.
  What it costs is a second list type in a language without overloading: a
  `map`, a `filter` and a `length` of its own, or a conversion at every use,
  when the parts of a split mostly go on to `List.map`, `List.filter` and
  `List.join`. Elm, OCaml, Elixir and Gleam return the plain list. The price
  here is a branch for `[]` that never runs, in a `match` that takes the
  first part, and since nothing stops a program that branch has to make a
  value. A pattern in brackets reads a known number of parts without it.
  Changing the type later breaks every program that splits, so this is
  decided and not put off: if such a type comes, it comes with a function
  from a `List` to an `Option` of it, and `String.split` stays as it is.
- **The separator is `~separator`, and replacing takes `~each` and `~by`.**
  `~on`, as in Gleam, reads better in one call. `~separator` is the name
  that `List.join` has, and the two calls undo each other: one word for one
  thing. `~each` says that every one is replaced, where JavaScript's
  `replace` takes the first. The word that reads best for the other value is
  `with`, which is reserved. `~by` reads nearly as well and asks nothing of
  the parser.
- **`String.replace` is defined as a split and a join,** as in Elm. That
  leaves it no question of its own: which finds overlap, whether what is put
  in is searched again, what an empty `String` to find does. The last comes
  out as `"-a-b-c-"`, which is what JavaScript, Python, Rust and Elixir give
  for a replace.
- **White space is 25 characters, written into the reference.** Trimming was
  put off as needing Unicode's tables. It needs one list, and a short one
  that changes rarely. Naming Unicode's property would tie the answer to a
  version of Unicode, and on JavaScript to the engine; writing the list out
  makes it the language's. Two other lists were possible. ASCII alone, as
  OCaml trims, leaves a no-break space at the end of text that was pasted
  from a page. JavaScript's own `trim` differs from Unicode's list in two
  characters: it takes `FEFF` and leaves `85`. `Char.whitespace?` is exposed
  so that what a trim does can be said in the language. The two that trim
  an end are the backend's all the same, since written over
  `String.to_list` they would make a cell for every character of a text to
  look at its ends. So a backend has the list a second time, and a test
  asks both about every character there is.
- **Changing case is left out, and so is asking whether a `Char` is a
  letter.** `ß` becomes `SS`, a sigma at the end of a word is lowered
  differently from one inside it, Turkish has an `i` that English does not,
  and versions of Unicode add letters. On JavaScript the answer would be the
  engine's, so a program could print differently on two versions of Node.js,
  and a native backend would have to carry the tables. That is a decision
  about Unicode's data as a whole (see the open questions). For the letters
  `a` to `z` alone, a `Char` has an order and `Int.to_char` is there, so a
  program can write it.
- **Reading a number returns an `Option`, and that says what a `Result` is
  for.** It is the first function whose failure anyone would call an error,
  so it sets the rule: an `Option` where there is one way to have no answer
  and the call tells which, a `Result` where the caller cannot tell why.
  `String.to_int` has one failure, that the text is not a number, and the
  caller holds the text. A `Result` would need an error made up now: a
  message in English inside the library, or a type whose constructors could
  never grow, since a new one breaks every `match` on it. Elm, OCaml and
  Elixir all answer without a reason. It also keeps the first chains in one
  type: `List.first`, `List.at` and `List.find` return `Option`s, and a
  `Result` here would have needed a function from one to the other at once
  (see the open questions). A function that says why a text is not a number
  can be added beside this one. By the same rule, the failures that stop a
  program today would each be an `Option` if they became values, and whether
  they do is still open.
- **A number is read strictly, and no white space is skipped.** What a text
  has to look like cannot be loosened later without changing what programs
  do, so nothing here is "stricter for now". The rule was picked for what is
  being done: a text that is read is being checked. `" 42"`, `"+5"`,
  `"1_000"` and `"0x1F"` are each something that one reader takes and
  another refuses, and a program that wants one of them says so, with
  `String.trim` or `String.replace`. An `Int` literal takes underscores and
  `0x`, and this takes neither: a literal is written by a programmer and a
  text by anyone.
  The exponent of a `Float` is read because `Float.to_string` writes one for
  a large number, and a language should read what it writes. It is read
  with a `+` or without, and with no point before it, because JavaScript
  writes `1e+21` and another backend may not, though a literal takes
  neither. `"NaN"` and `"Infinity"` are
  refused: nobody types them as a number, and a `Float` that is not a number
  spoils every sum it enters.
- **A `String` where a number is needed is not told about
  `String.to_int`.** The hint was tried and taken out. The function gives an
  `Option`, so a program that follows the hint gets a second error, and where
  the `String` stood in the wrong place for another reason, an argument too
  many or one in the place of another, it hid the hint that said so. One case
  keeps a hint: a literal that writes a number, `"3"`, is told to lose its
  quotes.
- **A `Char` is a pattern, and a range of them is not.** A `Char` is exact,
  like an `Int`, so nothing that keeps a `Float` out of a pattern applies.
  `'a'..'z'` parses, and `..` is being kept out of expressions and patterns.
  With an order on `Char`, a comparison in the branch says it.
- **A pattern matches the start of a `String`, and no other part.** Elixir
  writes it the same way. A function would do, such as
  `String.drop_prefix(text, ~prefix)` with an `Option`, and a function is
  the default. The pattern earns its place where there are several
  prefixes: a `match` stays one flat list, where the function nests a
  `match` for each, and `String.starts_with?` with `String.drop` writes the
  length of every prefix a second time, as a number. It is narrow on
  purpose. Only a literal stands on the left, because a name there has
  nowhere to stop. A pattern on the right, a second literal and a pattern
  for the end of a `String` all parse (see the grammar constraints), and
  each can be allowed later. What it costs the compiler is the check for a
  branch that can never be chosen, which has to know that `"a" <> _` takes
  everything that `"ab"` would.
- **`Char` has an order from the start, and `String` gets its own in the
  same round.** For a `Char` there is one candidate, its number, and without
  it a test for a digit or a small letter goes through `Char.to_int`. A
  `String` was waiting for something to need its order, such as sorting. It
  comes now because nothing was left to decide, and because `'a' < 'b'`
  compiling while `"a" < "b"` does not would have every program write the
  comparison by hand, over two lists. On JavaScript it turns `<` on a
  `String`, and on a type that a function leaves open, into a helper, which
  is slower for the numbers in a generic function too. The helper says which
  of two values comes first with a number below zero, zero or above it, and
  each of the four operators asks that of the number. For two `Float`s of
  which one is not a number it answers with a `NaN`, so that all four stay
  `False` there, as they are outside a generic function. On a native backend
  it is a comparison of bytes, passed to a generic function like any other.

## Why doc comments are this way

The compiler keeps a [doc comment](language.md#doc-comments) with what it
documents, and `midnite docs` writes
[the reference](language.md#generated-documentation) of a module from them,
once it has checked
[the examples in them](language.md#examples-in-a-doc-comment). A doc has two
readers, that command and an editor that shows the doc of a name, and Elixir
is the model for what one is: it belongs to a module or a declaration, it is
text with markup, and tools read it. These are the choices in the rest that
someone will want to reopen.

- **A doc comment is a comment with a second `#`.** Elixir writes a doc as
  an attribute that holds a string, `@doc """…"""`, which would take an
  attribute syntax and a string that spans lines, and the language has
  neither. Gleam and Rust write `///` beside their `//`, a comment with one
  mark more, and `##` is that. It is exactly two, as Rust's is exactly
  three, where `////` is only a comment: a row of `#` stays a comment, and a
  doc comment is commented out by a `#` in front of each line.
- **The doc of a module stands above its header, with no marker of its
  own.** Rust has `//!` and Gleam has `////` for it, and nothing in a file
  of theirs declares the module, so there is nothing for its doc to stand
  above. Here the header is that line, and one rule covers a module and a
  `fun`. A second marker would let a script have a doc, and would keep a
  long doc from pushing the header down the file. It would also be a
  second thing to learn that differs from the first by a character. Elm
  puts the doc after the `module` line and before the imports, with the
  marker of every other doc. Then only an empty line tells the doc of a
  module from the doc of its first declaration, in a file without imports,
  and whitespace would decide what a comment means.
- **A script has no doc of its own.** There is no header for it to stand
  above, and nothing imports a script, so no reference would show it.
  Allowing one later breaks no program.
- **A doc comment stands directly above its declaration, and an empty line
  between them is an error.** Rust reads a doc comment as an attribute of
  the next item, so empty lines and comments can come between. Gleam did
  nearly that, and its changelog tells what it cost: a definition that was
  commented out left its doc to be joined with the doc of the next one,
  until 1.4 cut it off at the `//` comment and 1.14 added a warning for it.
  With "directly above", what a doc belongs to is seen at a glance and that
  mistake is an error at the doc that was left behind. OCaml goes by empty
  lines as well: a `(** … *)` with one after it belongs to nothing. It is
  the stricter rule, and it is the first that lets an empty line decide
  whether a file compiles. It does not let
  one decide what a file means, which is what "whitespace is not
  significant" is there to prevent. A comment was always a matter of lines.
- **A doc comment in the wrong place is an error.** Rust warns about one on
  a statement, OCaml warns about one that it cannot attach, and Elixir warns
  and drops a doc on a private function. There are no warnings here, and
  the other choice is to drop the text without a word, as the lexer did
  before: someone would write the doc of a constructor and never learn that
  nothing reads it.
- **A declaration carries a doc whether its module exposes it or not.**
  Only what is exposed is in a reference, so the stricter rule is that only
  that takes a `##`. The marker would then be a second place that says what
  is public, and taking a name out of a header would make an error of a
  comment far below it. The editor is the reader of such a doc, for whoever
  works on the file. Rust, Gleam and OCaml allow it.
- **A declaration of a `let` block carries none.** Nothing outside its
  expression can name it, so it has no user to write for. Allowing it later
  breaks no program.
- **The constructors of a type and the names of their data wait.** Gleam,
  Rust and OCaml document each, and a record wants it for its fields. It
  has a place in the design, directly above the constructor or the name,
  and that place is an error until it is built, so that a doc written there
  is not lost. Until then a type says in its own doc what its constructors
  are, which is how the library's first three types read best anyway.
- **The lexer hands the parser the doc comments beside the tokens, not
  among them.** As a token, a doc comment would be one more thing that can
  follow any expression: every place that reads ahead would have to step
  over it, and every "expected …, but found …" would have to know it. Kept
  beside the token that follows it, the declarations ask for it and nothing
  else sees it, and a doc comment that nothing asked for is reported when
  that token is read. The lexer still fails nowhere, and still drops a `#`
  comment.
- **The text is Markdown, and all of it.** The protocol that editors speak
  with a language server takes the text of a hover as Markdown, so a doc
  goes to an editor as it was written. OCaml has a markup of its own, with
  `[code]` and `{b bold}`, and every reader of it needs that tool. A part
  of Markdown that the compiler defines would be a dialect: text that one
  reader shows as a list and another as a paragraph.
- **The first paragraph is the summary.** Rust takes everything before the
  first empty line, and Elixir's tools take the first line. OCaml's older
  tool takes the first sentence, up to a dot with a blank after it, and so
  `e.g.` ends one. A doc that starts with an empty line would
  have no summary, so the first line has text. That the last has it too is
  only so that a doc has one spelling.
- **There are no tags yet, and their line is kept free.** `@since` has
  nothing to say while the version of the library is the compiler's and
  nothing is published, and a tag that no tool reads is text that rots.
  They are wanted later (see the open questions). A line that starts with
  `@` and a name is an error until then, by the reasoning that makes `${`
  an error in a string: if it were plain text today, the day it becomes a
  tag would change what every doc that has such a line says.
- **An example is an expression that is `True`.** Elixir writes an example
  as it would look in its shell, `iex>` and then what is printed, which
  needs a prompt, a printed form for every value and a rule for the values
  that have none. Rust runs a block of code and has it check itself with
  `assert_eq!`. Elm's convention is the third, `expr == value`, and it is
  already a Midnite expression of type `Bool`: no prompt, no new syntax,
  and the type checker checks all of it. `midnite repl` is a stub, and this
  form does not wait for it: `midnite test` runs an example by working out
  the expression. The very first notes had a
  prompt and the type of the answer after it; the type is in the signature
  that a reference shows above the doc.
- **An example is written from outside its module.** Inside `List.nite` the
  function is `take`, and nobody who reads the reference can write that:
  for them it is `List.take`. So an example is a line of a file that uses
  the module, and it documents the call that its reader will write.
- **A block with nothing after its backticks holds examples.** Rust reads
  such a block as Rust and runs it, so the plain way to write code in a doc
  is the one that is checked. A piece of a program, such as a declaration,
  is no expression and cannot be an example: it is marked as
  ```` ```midnite ```` and shown as it is. Checking those as well needs a
  rule for what such a piece is, and can come later.
- **The commands that compile do not read examples.** Checking them on
  every build is the stricter rule, and it would make the files of a
  program depend on its comments: an example in `Option` that calls
  `List.first` would have `Option` load `List`, which imports `Option`. So
  the examples are checked where the docs are read, by `midnite docs`, and
  run by `midnite test`.
- **`midnite test` runs the examples of everything that its file reaches.**
  Running only those of the module that is named would take a command for
  each module, and no command would say that a program is right. As it is,
  the entry of a program is the one file to name, and the modules are the
  ones that `midnite docs` writes pages for.
- **A script is taken, and an example in one is an error.** A program most
  often starts at a script, so refusing one, as `midnite docs` does, would
  refuse the file that reaches everything. Its own doc comments are where
  the rule for what a module keeps to itself applies: no file can import a
  script, so an example there would be a line that looks run and is not.
- **An example runs like a [named test](#why-tests-are-this-way).** The
  difference is what is in scope, not what `True` means or what a failure
  can show.
- **An example of what a module keeps to itself is an error.** It cannot be
  written from outside, and the two other answers are worse. Left alone, it
  is a line that looks checked and is not, in the one place of a doc comment
  that promises to be true. Checked from inside the module, it is a second
  way to write an example, which the doc of a private function would then
  have to change the day the header lists the function. An error can still
  become either.
- **A line that starts with a blank goes on with the example above it.**
  Whitespace chooses nothing in a program, and an example is no exception
  once it is read: this says only where one ends, in a text that is lines
  already. One example to a block would need no rule and three fences for
  three calls, and a mark at the end of each example is syntax that only a
  comment has.
- **No name between backticks is checked.** Backticks hold any code, a
  parameter as often as a function, so a name there that nothing declares
  cannot be an error. Rust checks a name that is written as a link,
  `[Name]`, and warns when it leads nowhere. That would be a form of its
  own here too (see the open questions). The reference makes a link of a
  code span that is exactly a name it documents, which can only add.
- **The reference is HTML, and Markdown beside it.** HTML is what a reader
  of a library wants, and it takes a library to turn Markdown into it:
  `cmarkit`, the compiler's first dependency beside its command line. A
  renderer written here would be the dialect again. Markdown needs none of
  that, since a doc is Markdown already, and it is what a forge shows.
- **Every page is beside the index, whatever dots its module has.**
  `midnite build` makes a directory of each name before a dot, because that
  is where an import looks. Nothing looks for a page, and a link between two
  pages is the same from wherever it is written. The price is a name: a
  module called `Index` would be `Index.html`, which is the index wherever a
  file system ignores case. It is an error, since the other way out is an
  index under a name that no web server serves for a directory.
- **Only HTML has links.** A page in Markdown is the text of the doc
  comments as it was written. A link there would be to a heading, and what
  a heading is called in a link is each forge's own rule.
- **HTML in a doc comment does not reach an HTML page.** CommonMark lets it
  through, and a reference is read by people who did not write the code:
  the day there are packages, it is someone else's script on their page.
- **A type with its arguments stands between backticks in a doc comment.**
  To CommonMark the `<a>` of a `List<a>` in a sentence is HTML, so an HTML
  page left it out without a word, and a page in Markdown loses it wherever
  it is shown. `Pair<a, b>` happens to survive, since no tag has a comma,
  and a rule that follows what CommonMark takes for a tag would be one that
  nobody could remember. So every applied type outside backticks is an
  error: the stricter rule, and the one that says what to do. Rust's
  `rustdoc` warns about the same slip. Showing HTML as the text it was
  written as would have saved the HTML page and not the Markdown one.
- **The library's reference is committed, and generated.** The tables of
  functions in the language reference were written by hand, and a doc
  comment beside each would be the same sentence a second time. So the
  tables are what `midnite docs --library` writes, a test keeps them equal
  to the doc comments, and nobody edits them. The reference still says by
  hand what holds for the library as a whole.
- **A page shows a declaration as its own file writes it,** which is what
  `midnite check` prints: `fun area(shape : Shape) : Float` on the page of
  `Shape`. An example on that page says `Shape.area`. Those are the two
  views that a module has, from its own file and from a file that uses it,
  and a page has one of each: the declaration is the author's, and the call
  is the reader's.

## Why tests are this way

- **A [test](language.md#named-tests) has a name but is not a binding.**
  A string can say what should happen, as in Zig, and gives the command
  something to select. A named function would need a naming convention
  and an answer to who can call it. Tests share the file's private scope,
  as in Rust. They need neither a place in the header nor a way to import
  another module's `main`: test the command in its own file.
- **`test import` is a dependency of the tests, not of the file.** A
  helper that builds sample values of `Counter.Count` must import `Counter`.
  An ordinary import of that helper in `Counter` would close a cycle. Even
  without a cycle, dropping tests after checking the file is too late:
  another constructor in scope can change which type a field name picks,
  and an unused ordinary import still initializes a module. Finish checking
  the program first. Give the tests the extra modules by name only, so no
  bare name in the file can change its meaning. Follow ordinary imports for
  discovery too: using a helper should not bring in its own tests and all
  the helpers they use.
- **The answer is a `Bool`, not an assertion effect.** An `Err` or a
  `Cli.Failure` can be just the answer wanted. An assertion operation
  would add a requirement to the code under test, need an answer inside
  `Task.simulate` and raise questions about the order of failures in
  concurrent jobs. Return the observations as data and compare them after
  the handlers finish. The same expression works outside a test.
- **Keep the operands, not a way to run them again.** After `==` gives
  `False` a function given that `Bool` cannot show the two values or say
  where they came from. The compiler can. It uses the ordinary comparison
  and keeps what it compared. A failed comparison of two simulations
  should cost two simulations, not four. Follow only expressions that can
  decide the case: a false condition of an `if` is not a failed test.
- **A case is a separate call.** As a top-level value, a test that stops
  the program would prevent every other one from running. The compiler
  knows the cases, their types and their source locations before it makes
  any JavaScript. A native backend can use the same information and a table
  of calls. Neither needs to search exports or interpret a stack trace.

### First-party property testing and fuzzing

These are planned parts of Midnite, not work left to a third-party test
framework. The compiler team will maintain the generators and shrinkers
with the standard library and the execution and replay support with
`midnite test`. The [surface syntax](language.md#property-testing-and-fuzzing)
is still open. The constraints on the design are:

- Use the same case identity, private scope, selection and failure reporting
  as for one example input. A generated case needs a typed input and a
  repeatable call, not a list of eagerly computed `Bool`s. A fresh call
  also gives a simulation or stateful handler a fresh start.
- Derive an input stream from a seed and the case's identity, not its place
  in a run. Record the seed, trial, size and generator version for replay.
  Keep the failing input itself: a seed may not reproduce it after a change
  to the generator. A fuzz run should be able to replay a saved input
  directly, without repeating the search.
- Bound trials, discarded inputs and shrinking. Giving up before enough
  inputs have been tried is different from passing. Report the original
  counterexample and the best smaller one found that preserves the failure.
  Trying a new candidate is another invocation; displaying its failure is
  not. Turn a useful counterexample into a named regression test.
- Generating latencies and cancellation points already exercises many
  outcomes with the same simulated scheduler. Exploring scheduling choices
  themselves would need a separate record of those choices for replay. A
  seed must not silently change the meaning of `Task.simulate`.

## Grammar constraints

Found with throwaway LALR(1) grammars covering declarations, calls, `if`,
`let` blocks, lambdas, `match`, operators and types, and later modules,
records and named arguments, and last the pipe and characters, written
without precedence declarations so that nothing is hidden. The syntax
as chosen parses without conflicts. These are the walls nearby:

- **A binding that starts with `(`** inside a `let` block, such as
  `(a, b) = pair`, reads as a call on the previous binding's value: 1
  shift/reduce conflict. Allowed at the top level too it has 3 more, after
  the last constructor of a `type` and after the return type of a
  `foreign fun`. A rule like "a `(` at the start of a line never continues a
  call" would resolve it, and would be the one place a newline matters.
  Looking past the closing `)` resolves it as well: no expression is followed
  by `=`, so `(…) =` can only start a binding, and every program has one
  reading. LALR(1) cannot look that far, and a parser written by hand can.
  Neither was needed, because a pair is `Pair(a, b)` and a binding that
  starts with a capital has no conflict.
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
  is `f((a, b))`. Tuples as a value, a pattern and a type parse without a
  conflict, apart from the binding above; a tuple type and a return
  annotation on a lambda conflict together.
- **A standalone signature line** (`square : (Int) -> Int`) conflicts with
  juxtaposed type application (`List a`). It parses cleanly with `List<a>`.
- **The arguments of a type in angle brackets** parse without a conflict,
  and so do its parameters: nothing that follows a type is a `<`, and no
  type stands in an expression. Naming the types at a call would end that:
  `f<Int>(x)` is two comparisons to a grammar, as C++ and Rust found. A
  type comes from a definition and never from a use, so nothing asks for
  it. The wall here is in the lexer. A `>` that closes a list can be written
  right in front of a `=`, as in `x : List<Int>= []`, and the longest token
  there is `>=`. Whitespace is not significant, so the parser takes that
  token apart where it waits for a `>`. Two `>` in a row are two tokens
  already, which an operator `>>` would have to respect.
- **A `match` with no closing word** has one shift/reduce conflict: after
  `| A -> match y with | B -> 1`, a following `|` can continue either
  `match`. Two rules remove it. One is `end`, which was chosen. The other
  keeps a `match` open-ended and requires parentheses around one that ends a
  branch of another; it parses without conflicts as well, and is the way back
  if `end` proves too heavy. Going back changes every `match` ever written,
  so it is not a loosening.
- **`handle` is reserved like `match`.** `handle(x)` could be a call or
  the start of `handle (x) with … end`. A space cannot tell them apart,
  and it would not help with `handle -1` or a name starting the next
  declaration. Even finding the `with` would not suffice: in
  `match handle(x) with … end` it could belong to the `match`. A small
  grammar for these cases has four shift/reduce conflicts with `handle`
  also a name, none with it reserved, with or without a state binding.
- **Room that `end` leaves.** Each of these parses without conflicts, alone
  and all together: a first branch without `|`, several patterns in a branch
  (`| A | B -> …`), an `if` condition on a branch, and a constructor pattern
  on the left of `=` in a `let`. The `where` clause was on this list, and the rest still parses with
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
- **`exposing` and `as` have to be reserved.** Left as plain names they give
  2 shift/reduce conflicts. `foreign` does not: it stays a name, and so could
  `opaque`.
- **A module as a block closed by `end`** parses as well as the header does,
  one to a file or several. Blocks can be added later inside a file that has
  a header without a conflict. A file with no header that may start with a
  block has 1 shift/reduce conflict.
- **`import List (map)`,** with no word in front of the list, parses today
  and adds a conflict to the wall of a binding that starts with `(`: 3
  against 2. With `exposing` in front it adds none.
- **Record access, `point.x`,** has 1 reduce/reduce conflict with qualified
  names, on a capitalised name before a dot: a module, or a constructor whose
  field is read. Dotted module names make it 2. With the rule that a capital
  before a dot is always a module, there is none, and none either for a field
  written with its module, `point.Geometry.x`.
- **Room that records leave.** These parse without conflicts, each alone and
  all together, and with everything under "room that `end` leaves" and "room
  that modules leave": names for the data of a constructor, `name = value`
  and `~name = value` in a call, `~name` on its own there, `~name` on a
  parameter, `value.field`, `Point(..point, …)`, and a constructor pattern on
  the left of `=`, in a `let` block or at the top level. So do these beside
  them: `name : value` for an argument; a `;` between the unnamed and the
  named parameters, in place of the `~`; a second name for a parameter,
  `from = low : Int`; a constructor pattern in place of a parameter; `..` for
  the other fields in a pattern; `match a, b with` and `| p, q -> …`; and a
  range, `a..b` or `[a..b]`, beside the `..` of an update, though the two
  ranges still conflict with each other. Records in braces parse as a whole
  too: a literal, a type with a row variable, `{ point | x = 1.0 }`, a
  pattern, and a binding that starts with `{`.
- **Walls that records found.** `point with (x = 1.0)` has 1 shift/reduce
  conflict with `match … with`. `point { x = 1.0 }` parses alone and has 1
  with a binding that starts with `{`. `record Point(x : Float)` had 1 with
  the parameters of a type while those stood in parentheses, as in
  `record Box(a)(value : a)`, whether `record` was reserved or not. With
  them in angle brackets, `record Box<a>(value : a)` parses with `record`
  reserved.
- **Room that modules leave.** Each of these parses without conflicts: an
  import anywhere among the declarations, `exposing (..)` in a header or in
  an import, a new name for one import (`map as list_map`), constructors
  listed one by one (`Shape(Circle)`), `opaque type`, and a `foreign fun`
  that names backend code with `= "name"` beside the one that has no body.
  The words of an earlier sketch of imports, `open`, `using`, `renaming`,
  `hiding` and `include`, each have to be reserved to parse; `to` does not.
  The whole module grammar still parses with everything under "room that
  `end` leaves", and with record access.
- **Room that characters leave.** A `Char` literal as an expression and as a
  pattern, and a pattern for the start of a `String` one level under `::`,
  parse without conflicts, alone and together, with the pipe, records and
  named arguments in place. So do these beside them: `<>` between any two
  patterns, which covers a pattern on the right of a literal and a literal
  on the right of a name; a range of two `Char`s or of two `Int`s as a
  pattern, also beside `..` as an operator; several patterns on a branch and
  a condition on one, which are under "room that `end` leaves" and still
  parse; and a binding in a `let` that starts with a `String` or a `Char`,
  also beside `list[i]`, since no expression is followed by a literal. What
  keeps those out is what they would mean, not the grammar.
- **The single quote was free, and `?a` is not.** Every `'` was an error, no
  name holds one, and `'a -> 'b` never has exactly one character between two
  quotes, so the lexer reads a `Char` by looking no further than its closing
  quote. A `?` that follows a name is part of that name, so `?a` for a
  character would mean two things after one.

## Open questions

- **Type constraints: what is left.** `Eq` and `Comparable` are built in and
  are the only two. Still open: whether a program will ever declare a constraint
  of its own, which nothing needs yet; and what a collection with keys does,
  since a dictionary keyed by a declared type wants an order and declared
  types have none. A `String` is the likeliest key, and its order is
  designed. Opaque types add one more, a type that wants to give up `==`,
  which has a question of its own below. A type variable takes one constraint
  today, which is enough only because `Comparable` includes `Eq`; a third
  constraint that neither includes would need a way to write two.
- **Opaque types: `==`, and a lock.** An opaque type keeps `==` outside its
  module, as in Elm, OCaml and Elixir, which all compare through the
  abstraction. The trap is a type whose values can be built in two ways and
  mean the same thing, such as a set held as a tree or a fraction that is not
  reduced: `==` then says `False` for two values that are equal, and Elm
  special-cases its own `Dict` and `Set` inside `==` for that reason. The
  strict rule, no `Eq` for an opaque type outside its module, rejects the
  commonest correct programs instead. Most opaque types are wrappers such as
  `UserId(Int)`, where comparing how the value was built is exactly right,
  and under that rule `id == other` is an error, and so is `==` on anything
  that holds a `UserId`. Since a program cannot declare an `Eq` of its own,
  the strict rule also needs a marker to opt back in. So the type keeps `==`
  and may get a way to opt out, which breaks no program. Not settled, and to
  be judged on a real case: the first library has none, since `Option`,
  `Result` and `List` hide nothing.

  The lock is an `opaque` keyword on the declaration, `opaque type UserId`,
  as in Gleam. A type is opaque today by what the header lists, so changing
  `UserId` to `UserId(..)` there breaks the module's contract with nothing to
  stop it. With the keyword that edit is an error until someone changes the
  declaration as well. It can be added as an optional check without breaking
  a program, and it parses without a new reserved word. A marker on the
  declaration is also the likeliest home for the opt-out, so the two are to
  be designed together, with the first collection that has keys.
- **Type aliases.** There are none, and none is designed. What is new is
  that one has a spelling to itself: with the arguments of a type in angle
  brackets, `type Names = List<String>` can be nothing but an alias, since
  the data of a constructor goes in parentheses. Today it is an error that
  points to the wrapper, `type Names = Names(List<String>)`, which is a type
  of its own and not a second name for one. Open, if an alias is wanted: one
  of a type without arguments has no such spelling, because
  `type Meters = Float` is a constructor without data to the parser, and
  only the rule about a constructor with the name of a type stands in its
  way, so what it meant would come from what is in scope. A message would
  have to choose which of the two names it prints, where a type has had one
  spelling in a file until now. And whether an alias takes parameters, as in
  `type Pairs<a> = List<Pair<a, a>>`, and whether a header exposes it like a
  type.
- **Unicode's data in the library.** Nothing in the language or in the
  library consults a table of Unicode, and the functions over text were
  designed to keep it so. These wait for a decision about that: changing the
  case of a `String`, asking whether a `Char` is a letter or a capital,
  comparing without regard to case, finding what a reader sees as one
  character, normalising, and the order that the readers of one language
  expect. Open: which version of Unicode the answers follow, and whether
  that is the compiler's, so that a program means one thing wherever it
  runs; how a native backend carries the tables, and whether a program that
  uses none of them pays for them; whether the JavaScript backend may use
  its engine's, whose version is not the compiler's to choose; and whether
  any of it is the standard library's or belongs in a package beside it. A
  function for the letters `a` to `z` alone, under a name that says so,
  needs none of this and could come first.
- **What a `String` can still be given.** Each of these was left out as the
  stricter choice, and adding it breaks no program: a `slice`; the first and
  the last character, and a `take` and a `drop` from the end; functions that
  walk a `String` without making a list of it, such as a fold; splitting
  into lines, into words, or at the first separator only, which gives a
  pair; where a part is found; replacing the first one only; trimming other
  characters than white space; `String.empty?` and `String.reverse`; reading
  a number in another base, or from the start of a text with the rest given
  back, as Elixir's `Integer.parse` does; a function that says why a text is
  not a number, with a `Result`; the `Int` that a digit stands for; a range
  of `Char`s in a pattern; and a pattern for the end of a `String`, or a
  pattern on the right of the `<>`. Not on this list, because nothing is
  designed: a type for a list that is never empty, which `String.split`
  would not change to.
- **From an `Option` to a `Result` and back.** A chain often starts with a
  step that has no answer to give, such as `List.first`, and goes on with one
  that says why it failed. The function between them would be
  `Option.to_result(option, ~error = "no numbers")`, and nothing but a
  `match` does that today. Its mirror, `Result.to_option`, belongs in
  `Result` by the rule that a function lives in the module of its first
  argument. `Option` would then import `Result` and `Result` would import
  `Option`, and imports cannot form a cycle. Open: whether only one of the
  two is there, whether both go into one module against that rule, as
  `Result.fromMaybe` and `Result.toMaybe` do in Elm, or whether the two
  types move into one module. The first costs the output something as well:
  with `Option` importing `Result`, every program that builds a `Some` loads
  both modules. Reading a number returns an `Option`, so the first
  chains over text stay in one type. A program that checks what it reads
  will want to say which text was wrong, with an error of its own, and
  `String.to_int(text) |> Option.to_result(~error = BadAge(text))` is the
  call it would write. That is the case to judge this by.
- **Putting a value into a string.** `"hello, #{name}"` reads better than
  `"hello, " <> name`, and it is type safe under one rule: what stands between
  the braces is an expression of type `String`, and the literal means the
  `<>` of its parts. A number is then converted where it is written,
  `"n = #{Int.to_string(n)}"`, as it is today. What would not be safe, or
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
  makes to itself as the last thing it does is a loop, and `midnite run` gives
  every other recursion 256 MB of stack, about two million elements for a
  `map` written the natural way. Open: whether the language promises the loop,
  so that a program may rely on it on every backend, or whether it stays
  something a backend is free to do. Leaning towards the promise. A promise
  has to say which calls count. Today two functions that call each other are
  still calls, and so is the natural `map`, which puts an element in front of
  the answer after the call returns; making a loop of that shape as well would
  lift the limit for most functions over lists. A module from `midnite build`
  runs on the stack of whatever imports it, which on Node.js is a few thousand
  calls deep. The library is written around the limit: `List.map` builds its
  answer from the back and reverses it.
- **No shadowing and the parameters of an `fn`.** The rule covers them, so
  `fn (x) -> …` is an error wherever an `x` is in scope. A parameter also
  cannot share a name with any top-level declaration, which higher-order
  functions make easier to hit: a file with `fun twice(f : (Int) -> Int, …)`
  cannot declare a top-level `f`. If the rule chafes, it will be here first.
  Letting parameters shadow, and nothing else, would be the smallest way out.
  The names in a pattern are under the same rule and meet it the same way:
  `| Some(value) -> …` is an error in a file with a top-level `value`. The
  shorthand of a record pattern will meet it more often, since it calls each
  part by the name of its field: `Point(x, y)` is an error where an `x` is in
  scope, and has to say `x = other`.

  Modules pull both ways. They ease the rule where it chafed first: a
  qualified name takes nothing from a file, so `round` and `floor` are names
  a program can use, and no function is in scope by default. And they add to
  it: every
  name an import lists is one more that no parameter, local value or pattern
  in that file can use. Nothing in the design of modules depends on the
  answer. All of it still works if parameters are allowed to shadow, and
  leaving out the import of everything rests on overloading as much as on
  this rule.
- **A 64-bit `Int` on JavaScript.** An `Int` is designed as 64 bits whose
  arithmetic stops the program when the answer does not fit, and the
  JavaScript backend has a number that is exact up to 2^53 - 1 and loses
  precision beyond it without saying so. Open: how that backend holds the
  rule. A `BigInt` is exact, is slow, and does not mix with a number, so
  every `Int` would be one. Two halves of 32 bits are exact as well and
  cost a call for each operation. Stopping at 2^53 instead keeps the speed
  and makes the `Int` of that backend smaller but never wrong, at the price
  of a program that runs natively and stops there. `^` makes this pressing,
  since `10 ^ 21` is already inexact, and `String.to_int` depends on the
  answer in a way that a program can see: it is `None` for a number that
  does not fit an `Int`. Still proposed and not settled: that a `Float` is
  a 64-bit IEEE double on every backend, which is what it is today.
- **`~` at the call.** A named argument is written `~width = 3`, with the
  mark that its parameter has in the declaration, as in OCaml. The `=` alone
  would say as much: between the parentheses of a call, `width = 3` can be
  nothing but a named argument, and a call would then read the way a
  constructor with named data does. What the mark gives is a named argument
  that can be seen at a glance, and a shorthand, `~width`, that cannot be
  taken for an argument by position. It is built this way. To be weighed
  again, keep or drop, once there are programs that use it; nothing else in
  the design depends on the answer, the pipe included. A pipeline is where
  the mark will be read most, since the value without a name is on the other
  side of the `|>` and what stands between the parentheses is mostly named:
  `|> List.take(~count = 3) |> List.join(~separator = ", ")`. That is the
  place to judge it by, and the functions over a `String` are designed to
  give it programs: every value after the text has a name, as in
  `|> String.split(~separator = ",") |> List.map(String.trim)`, and the
  first programs that read text will be pipelines of them. Dropping it
  changes every call that names an
  argument, which a tool can do, and that is why the data of a constructor
  was kept without the mark.
- **A reserved word as the name of an argument.** `with` is the word that
  would read best in `List.zip(names, ~with = ages)`, and it was the first
  word for what `String.replace` puts in, which is designed as `~by`. It is
  reserved, so it cannot follow a `~`. At a call nothing but a name can
  follow the mark,
  so the parser could allow it there. The parameter is a value in the body
  of its function, though, and there the word still starts something else:
  the name at the call would have to differ from the name in the body, as a
  label does in Swift, or these functions take another word. Nothing needs
  the answer yet, and `List.zip` takes both its lists by position meanwhile.
  The pipe does not press for it: `names |> List.zip(ages)` reads as well by
  position as the direct call does.
- **What a pipe can still be given.** Each of these was left out as the
  stricter choice, and adding it breaks no program: a bare name on the right
  of a `|>`, as in `numbers |> List.length`; an `fn` there; an operator
  after the call on the right, read as working on the whole pipeline, as in
  `x |> f() + 1`; a mark for a place other than the first, as in
  `x |> f(a, _)`; and a value piped into a first parameter that has a `~`,
  or into the first field of a constructor that names its data. Not on this
  list, because nothing is designed: an operator that makes one function of
  two, which Elm writes `>>`. It would be the second operator about
  functions, and has to earn its place on its own.
- **What records can still be given.** Each of these was left out as the
  stricter choice, and adding it breaks no program: named arguments in any
  order; `..` for the other fields in a pattern; the dot on a type whose
  constructors all have the field; unnamed data in front of named in one
  constructor; an update that changes a parameter of the type; an update
  that lists every field; a field that decides together with the other
  fields read; a pattern in place of a
  parameter, as in `fn (Pair(name, age)) -> …`; a pattern binding at the top
  level; a nameless `=` binding other than `Unit = …`; `(a, b)` as a
  way to write a pair; and a pair of three.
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
  needs it. Modules added the first ones whose second place is in another
  file, or on another line that no message shows: a name that a module
  declares and does not expose, a clash between an import and a declaration,
  and a header that differs from the name of its file. They say it in words,
  as in "`area` is imported from `Shape` on line 1". All there is to design
  is how the output looks.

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
  the place to show is always nearby and in the same file. Modules do not
  change that: no type is inferred across them.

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
  and nothing needs it yet. Modules make one step cheap: the first error of
  every module whose imports compiled, which needs no recovery inside a
  phase.
- **Foreign functions for programs.** Wanted, and not designed. Only the
  standard library can declare a `foreign fun`, because nothing checks what
  one is trusted for: that it is pure, returns what its signature says and
  never fails without saying so. Opening it to programs waits for the design
  of effects and for a second backend to test the design against. The form
  that names backend code, `foreign fun f(x : Int) : Int = "name"`, is kept
  free for it: a `foreign fun` with a body is an error today, and the two
  forms parse side by side.
- **An import of everything.** Left out, for the reasons above. The case for
  it is a module that reads like a vocabulary, such as HTML tags or the
  assertions of a test library, where the module's name in front of every
  word is noise. To be decided when such a library exists; adding it breaks
  no program.
- **The names of future standard modules.** The names of the modules of the
  library and `Bool` are reserved, and every dotted name under them. A later
  `Dict` or `Set` would take a name that a program may already use for a
  module of its own, and that program would stop compiling. Open: whether
  the library grows only under the names it has, whether it gets one more
  name of its own to grow under, or whether a program's own modules go
  under a prefix once there are packages.
- **What `midnite lint` asks for.** The command is a stub. Its first rule is
  known: a function that returns a `Bool` ends in `?`. Open: whether a rule
  can be turned off, for a file or for a line; whether `lint` only reports or
  also rewrites, since this rule is a rename that touches every caller; and
  whether what a linter finds is an error for the commands that compile. The
  compiler has no warnings, and that should not change by the back door.
- **Tags in a doc comment.** Wanted, and not designed. The first would say
  since which version something is there and that it should no longer be
  used, and neither has a reader yet: the version of the library is the
  compiler's, and a warning for a name that is on its way out is one that
  the compiler does not have. Open: whether a tag is a line of the text, as
  `@since 0.1.0` is in OCaml, or stands beside the text, as Elixir's
  `@doc since: "1.3.0"` does, which keeps it out of the Markdown; which tags
  there are, since one that nothing checks is text under another name; and
  whether a name that is marked as no longer to be used is an error for the
  commands that compile, which is the question of what `midnite lint` asks
  for. A line that starts with `@` and a name is an error in a doc comment
  until then, so the first form stays free.
- **What an example can still be given.** Each of these was left out as the
  stricter choice, and adding it breaks no doc comment: another module of
  the program in an example, which sees only its own module and what every
  file has; a piece of a program that is checked, where ```` ```midnite ````
  is only shown; an example of what a module keeps to itself, or in the doc
  comment of a script; and a link to a name that the compiler checks, where
  a name between backticks is code and nothing more. Not on this list,
  because nothing is designed: an example of something that fails.
