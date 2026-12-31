A doc comment starts each of its lines with `##` and stands directly above
what it documents: the header of a module, a type, a function or a top-level
value. It changes neither the answer nor the signatures.

  $ midnite run documented/report.nite
  Celsius(100.0)
  $ midnite check documented/Temperature.nite
  type Temperature =
    | Celsius(Float)
    | Fahrenheit(Float)
  # derives Eq
  freezing : Temperature
  fun to_celsius(temperature : Temperature) : Temperature
  fun scale(degrees : Float) : Float

An empty line between a doc comment and a declaration leaves it documenting
nothing, and a doc comment is not for the end of a line of code.

  $ midnite check documented/apart.nite
  documented/apart.nite:1:1: error: this doc comment is not directly above a declaration
  
   1 | ## Twice a number.
     | ^^^^^^^^^^^^^^^^^^
  
  hint: no empty line and no `#` comment comes between a doc comment and what it documents; remove the line after this one, or start its lines with one `#`
  
  midnite: could not compile documented/apart.nite
  [123]
  $ midnite check documented/trailing.nite
  documented/trailing.nite:1:22: error: a doc comment stands on lines of its own
  
   1 | fun twice(n) = n * 2 ## Twice a number.
     |                      ^^^^^^^^^^^^^^^^^^
  
  hint: move it to the line above the declaration it documents, or write one `#` for a comment after code
  
  midnite: could not compile documented/trailing.nite
  [123]

A line of a doc comment that starts with `@` and a name is kept for tags,
which it does not have yet.

  $ midnite check documented/tagged.nite
  documented/tagged.nite:3:4: error: `@since` starts a line of this doc comment, and a doc comment has no tags yet
  
   3 | ## @since 0.1.0
     |    ^^^^^^
  
  hint: a line that starts with `@` and a name is kept for them; say it in a sentence, or put another word first
  
  midnite: could not compile documented/tagged.nite
  [123]

`midnite docs` writes the reference of a module from its doc comments: a page
for the module, one for each module of the program that it reaches, and an
index.

  $ midnite docs documented/Weather.nite -o reference
  Documented documented/Weather.nite in reference
  $ ls reference | LC_ALL=C sort
  Temperature.html
  Weather.html
  index.html

A page shows what the header exposes, in its order: each declaration as
`midnite check` prints it, and the doc comment under it. As Markdown, the
text is as it was written.

  $ midnite docs documented/Weather.nite -o reference/markdown --format markdown
  Documented documented/Weather.nite in reference/markdown
  $ cat reference/markdown/index.md
  # Modules
  
  - [Temperature](Temperature.md): Temperatures, and what they are in another scale.
  - [Weather](Weather.md): What the weather is like.
  $ cat reference/markdown/Weather.md
  # Weather
  
  What the weather is like.
  
  - `Weather`: The weather at one moment.
  - `at`: The weather at a temperature.
  - `mild?`: Whether it is neither cold nor hot: from 10 to 25 degrees Celsius.
  
  ## `Weather`
  
  ```midnite
  type Weather
  ```
  
  The weather at one moment.
  
  ## `at`
  
  ```midnite
  fun at(temperature : Temperature) : Weather
  ```
  
  The weather at a temperature.
  
  The temperature is given in either scale, and `Temperature.to_celsius`
  brings it to one. See `mild?` for what it is like then.
  
  ## `mild?`
  
  ```midnite
  fun mild?(weather : Weather) : Bool
  ```
  
  Whether it is neither cold nor hot: from 10 to 25 degrees Celsius.

In HTML, a name between backticks that the reference documents leads to it:
on its own page, on the page of another module, or from the index.

  $ grep -o -e '<title>[^<]*</title>' -e '<a href="[^"]*">' reference/Weather.html | LC_ALL=C sort -u
  <a href="#Weather">
  <a href="#at">
  <a href="#mild?">
  <a href="Temperature.html#to_celsius">
  <a href="index.html">
  <title>Weather</title>
  $ grep -o '<a href="[^"]*">' reference/index.html
  <a href="Temperature.html">
  <a href="Weather.html">

The reference of the standard library comes out of the compiler.

  $ midnite docs --library -o reference/library --format markdown
  Documented the standard library in reference/library
  $ ls reference/library | LC_ALL=C sort
  Bitwise.md
  Bytes.md
  Char.md
  Cli.md
  Clock.md
  Console.md
  Date.md
  Env.md
  File.md
  Float.md
  Function.md
  Http.Server.md
  Http.md
  Int.md
  Json.Decode.md
  Json.md
  List.md
  Map.md
  NonZero.md
  Numeric.md
  Option.md
  Order.md
  Pair.md
  Rational.md
  Result.md
  Set.md
  String.md
  Task.md
  Test.md
  Time.md
  TimeZone.md
  Timestamp.md
  Tzdb.md
  Unit.md
  index.md
  $ cat reference/library/Pair.md
  # Pair
  
  Two values together.
  
  A `Pair` is for a function that has two things to give back, as
  `List.partition` has. More than two belong in a type that names each of
  them. Every file has `Pair` without an import.
  
  - `Pair`: Two values, side by side.
  - `first`: The first of the two.
  - `second`: The second of the two.
  
  ## `Pair`
  
  ```midnite
  type Pair<a, b> = Pair(a, b)
  # derives Eq where a : Eq, b : Eq
  ```
  
  Two values, side by side.
  
  ```
  Pair(1, "one") /= Pair(2, "two")
  List.partition([1, 2, 3], fn (n) -> n > 1) == Pair([2, 3], [1])
  ```
  
  ## `first`
  
  ```midnite
  fun first(pair : Pair<a, b>) : a
  ```
  
  The first of the two.
  
  ```
  Pair.first(Pair(1, "one")) == 1
  ```
  
  ## `second`
  
  ```midnite
  fun second(pair : Pair<a, b>) : b
  ```
  
  The second of the two.
  
  ```
  Pair.second(Pair(1, "one")) == "one"
  ```

An indexer in Midnite. The plan reads up to four sources concurrently;
a write is a function inside its result. Updating needs both permissions.
In the simulation handlers supply the answers from memory. Starting
without an index, two updates write exactly once. The examples also try
a stale index, two malformed sources that answer out of order, a draft,
a single staged write under two different permissions and a denied index read.

  $ midnite check index/Indexer.nite | tail -n 4
  fun render() uses File.Read, Task.Concurrent : Result<String, Problem>
  fun plan() uses File.Read, Task.Concurrent : Result<Option<() uses File.Write -> Result<Unit, File.Error>>, Problem>
  fun check() uses File.Read, Task.Concurrent : Result<Bool, Problem>
  fun update() uses File.Read, File.Write, Task.Concurrent : Result<Change, Problem>
  $ midnite run index/Example.nite
  Report(before = Ok(False), updates = [Ok(Index.Updated), Ok(Index.Unchanged)], writes = 1, after = Ok(True))
  $ midnite docs index/Example.nite -o reference/indexer --format markdown
  Documented index/Example.nite in reference/indexer
  $ grep '^fun with_' reference/indexer/Memory.md
  fun with_sources(files : Map<String, String>, run : () uses F.Read, e -> a) uses e : a
  fun with_files(initial : Map<String, String>, run : () uses F.Read, F.Write, e -> a) uses e : Pair<a, Map<String, String>>
  fun with_draft(draft : Source, run : () uses F.Read, e -> a) uses F.Read, e : a
  $ midnite test index/Example.nite
  The 5 examples of index/Example.nite are `True`

Run the same indexer against real files in a scratch tree. Check promises
not to write. Update imports no File itself but needs File.Read and File.Write.
Both commands need to read the previous index. A denied read is not evidence
that it is missing, even with permission to write it.

  $ midnite check index/Check.nite
  fun start() uses File.Read, Task.Concurrent : Cli.Exit
  main : Cli.Program<() uses File.Read, Task.Concurrent -> Cli.Exit>
  $ midnite check index/Update.nite
  fun start() uses File.Read, File.Write, Task.Concurrent : Cli.Exit
  main : Cli.Program<() uses File.Read, File.Write, Task.Concurrent -> Cli.Exit>
  $ mkdir -p stdlib docs/library
  $ cp ../../stdlib/*.nite stdlib/
  $ echo 'Not a module' > stdlib/README.md
  $ midnite run index/Check.nite
  Cannot read stdlib: permission denied.
  [1]
  $ midnite run index/Update.nite --allow-read=stdlib --allow-write=docs/library/index.md
  Cannot read docs/library/index.md: permission denied.
  [1]
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md
  The library index is out of date.
  [1]
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md
  Cannot write docs/library/index.md: permission denied.
  [1]
  $ test ! -e docs/library/index.md

Grant the one write, then take it away. The entire page must match both the
one generated above and the checked-in reference. Updating again needs no
write permission because the index is current.

  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  $ cmp reference/library/index.md docs/library/index.md
  $ cmp ../../docs/library/index.md docs/library/index.md
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md

A stale page fails the check without changing it. An error in a source
stops even a permitted update. Fix it and the update replaces the page.

  $ echo stale > docs/library/index.md
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  The library index is out of date.
  [1]
  $ echo 'module Broken' > stdlib/Broken.nite
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  No module summary in stdlib/Broken.nite.
  [1]
  $ cat docs/library/index.md
  stale
  $ rm stdlib/Broken.nite
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  $ cmp reference/library/index.md docs/library/index.md

The library reference as HTML, too.

  $ midnite docs --library -o reference/library
  Documented the standard library in reference/library
  $ grep -c '<section' reference/library/List.html
  25

A script exposes nothing, so it has no reference. The command wants a file or
the library, and a place to write to.

  $ midnite docs documented/report.nite -o reference
  midnite: documented/report.nite has no header, so it is a script and exposes nothing to document
  [123]
  $ midnite docs -o reference
  midnite: name the file of the module to document, or write --library for the standard library
  [123]
  $ midnite docs documented/Weather.nite --library -o reference
  midnite: --library writes the reference of the standard library, and takes no file
  [123]
  $ midnite docs documented/Weather.nite 2>&1 | grep -v Usage | grep -v OPTION
  midnite: required option --output is missing

A mistake in a doc comment stops it, as it stops every command.

  $ midnite docs documented/tagged.nite -o reference
  documented/tagged.nite:3:4: error: `@since` starts a line of this doc comment, and a doc comment has no tags yet
  
   3 | ## @since 0.1.0
     |    ^^^^^^
  
  hint: a line that starts with `@` and a name is kept for them; say it in a sentence, or put another word first
  
  midnite: could not compile documented/tagged.nite
  [123]

An example in a doc comment is a line of a code block that says nothing about
what it holds. `midnite docs` checks each one as a file that imports the
module would, so a call that the function no longer takes gets into no
reference. `midnite test` runs them, and no other command reads one.

  $ midnite check documented/Rounding.nite
  fun nearest(degrees : Float, ~step : Int) : Int
  $ midnite docs documented/Rounding.nite -o reference/rounding
  documented/Rounding.nite:8:27: error: the argument `step` of `Rounding.nearest` is passed by name
  
   8 | ## Rounding.nearest(23.0, 5) == 25
     |                           ^
  
  hint: write `~step = …`
  
  midnite: could not compile documented/Rounding.nite
  [123]
  $ test -e reference/rounding
  [1]

An example is `True`, so one that is not a `Bool` says nothing.

  $ midnite docs documented/Halves.nite -o reference/halves
  documented/Halves.nite:7:4: error: an example in a doc comment is `True`, but this is an Int
  
   7 | ## Halves.half(7)
     |    ^^^^^^^^^^^^^^
  
  hint: write what the expression gives after `==`, as in `List.length([1, 2]) == 2`; a block of code that is not a list of examples names what it holds, as in ```` ```midnite ````
  
  midnite: could not compile documented/Halves.nite
  [123]

`midnite test` runs the examples of a program: those of the module in the
file that it is given, and of every module that the file reaches. A script
has none of its own.

  $ midnite test documented/Weather.nite
  The 2 examples of documented/Weather.nite are `True`
  $ midnite test documented/report.nite
  The 2 examples of documented/report.nite are `True`
  $ midnite test documented/Index.nite
  documented/Index.nite has no examples to run

An example that is not `True` is reported where it is written, and the
others are run all the same. One that is an `==` shows what its two sides
are, and one that stops the program says why.

  $ midnite test documented/Sums.nite
  documented/Sums.nite:18:4: error: this example is `False`
  
   18 | ## Sums.total([]) == Sums.Sum(total = 0, count = 1)
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  Sums.Sum(total = 0, count = 0)
  right: Sums.Sum(total = 0, count = 1)
  
  documented/Sums.nite:30:4: error: this example stops the program: assertion failed at documented/Sums.nite:30:50: answer /= None
  
   30 | ## let answer = Sums.mean(Sums.total([])) assert answer /= None in True
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:39:4: error: this example is `False`
  
   39 | ## Sums.positive?(Sums.total([-1]))
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:47:4: error: this example is `False`
  
   47 | ## Sums.label(Sums.total([1, 2])) < "4"
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:48:4: error: this example is `False`
  
   48 | ## Sums.label(Sums.total([1, 2]))
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  "sum: 3"
  right: "the sum\tis 3"
  
  midnite: 5 of the 9 examples of documented/Sums.nite are not `True`
  [1]

A failed assertion stops only its own example. The next example shows
both exact decimal values even beyond a machine word.

  $ cat > Limits.nite <<'EOF'
  > module Limits exposing (next)
  > ## Add one.
  > ##
  > ## ```
  > ## Limits.next(-1) == 0
  > ## Limits.next(18446744073709551616) == 18446744073709551616
  > ## ```
  > fun next(n) = let assert n >= 0 in n + 1
  > EOF
  $ midnite test Limits.nite
  Limits.nite:5:4: error: this example stops the program: assertion failed at Limits.nite:8:26: n >= 0
  
   5 | ## Limits.next(-1) == 0
     |    ^^^^^^^^^^^^^^^^^^^^
  
  Limits.nite:6:4: error: this example is `False`
  
   6 | ## Limits.next(18446744073709551616) == 18446744073709551616
     |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  18446744073709551617
  right: 18446744073709551616
  
  midnite: 2 of the 2 examples of Limits.nite are not `True`
  [1]

The examples have to pass the type checker first, as they do for
`midnite docs`, and then none is run.

  $ midnite test documented/Halves.nite
  documented/Halves.nite:7:4: error: an example in a doc comment is `True`, but this is an Int
  
   7 | ## Halves.half(7)
     |    ^^^^^^^^^^^^^^
  
  hint: write what the expression gives after `==`, as in `List.length([1, 2]) == 2`; a block of code that is not a list of examples names what it holds, as in ```` ```midnite ````
  
  midnite: could not compile documented/Halves.nite
  [123]

No file can import a script, so an example in a doc comment of one is a line
that nothing could run.

  $ midnite test documented/noted.nite
  documented/noted.nite:4:4: error: this example is in the doc comment of `twice`, and a script exposes nothing
  
   4 | ## twice(2) == 4
     |    ^^^^^^^^^^^^^
  
  hint: an example is written the way a file that uses the module writes it, and no file can import a script; give the file a header that lists `twice`, or name what the block holds if it is not a list of examples, as in ```` ```midnite ````
  
  midnite: could not compile documented/noted.nite
  [123]

An empty project isn't a passing test run. The library is selected alone.

  $ mkdir empty-project
  $ (cd empty-project && midnite test)
  midnite: no tests or documentation examples found; put a module such as `CounterTest` in `test/CounterTest.nite`
  [123]
  $ midnite test documented/Weather.nite --library
  midnite: --library runs the examples of the standard library, and takes no file
  [123]

The examples of the standard library hold.

  $ midnite test --library
  The 461 examples of the standard library are `True`

Every page is written beside the index, so no module can have its name.

  $ midnite docs documented/Index.nite -o reference/book
  midnite: Index.html and index.html would be one file where a file system ignores case, and the second is the list of the modules; give the module `Index` another name
  [123]
