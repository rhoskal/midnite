A `Char` is one character, written between single quotes. `midnite run`
prints one the way it is written, also when it is all there is to print, and
`Int.to_char` has no character for a number that is not one's.

  $ midnite run library/chars.nite
  Report(codes = [44, 39, 128512], chars = ['a', 'é', '\n', '\t', '\'', '\\', '"', '\u{7}', '😀'], made = [Some('a'), Some('é'), None, None, None], text = "a!😀", same = True)
  $ midnite check library/chars.nite
  type Report = Report(codes : List<Int>, chars : List<Char>, made : List<Option<Char>>, text : String, same : Bool)
  # derives Eq
  comma : Char
  quote : Char
  smile : Char
  fun code(char : Char) : Int
  fun shout(char : Char) : String
  main : Report
  $ cat > letter.nite << EOF
  > main = '\u{e9}'
  > EOF
  $ midnite run letter.nite
  'é'

In JavaScript a `Char` is a Unicode code point, and `Char.to_int` converts
that number to a bigint.

  $ midnite build library/chars.nite -o chars/chars.mjs
  Compiled library/chars.nite to chars/chars.mjs
  $ node --input-type=module -e '
  > import { comma, quote, smile, code, shout } from "./chars/chars.mjs";
  > console.log(comma, quote, smile, code(smile), shout(smile));
  > '
  44 39 128512 128512n 😀!
  $ find chars -type f | LC_ALL=C sort
  chars/chars.mjs
  chars/midnite/Int.mjs
  chars/midnite/Option.mjs

A `Char` is exactly one character, so none between the quotes is an error.
More than one is still how another language writes a string.

  $ cat > several.nite << EOF
  > main = ['a', '']
  > EOF
  $ midnite run several.nite
  several.nite:1:14: error: `''` holds no character, and a Char is exactly one; the empty String is `""`
  
   1 | main = ['a', '']
     |              ^^
  
  midnite: could not compile several.nite
  [123]

A `Char` can be a pattern, and two of them have an order, the one of their
numbers. `Char.digit?` and `Char.whitespace?` say what a `Char` is.

  $ midnite run library/letters.nite
  Pair(["a space", "the end of a line", "a digit", "a small letter", "white space", "white space", "something else", "something else"], 'z')
  $ midnite check library/letters.nite
  fun kind(char : Char) : String
  fun largest(a : a, b : a) : a where a : Comparable
  kinds : List<String>
  main : Pair<List<String>, Char>

No list of characters covers every `Char`, and a range is not a pattern.

  $ cat > vowel.nite << EOF
  > fun vowel?(char) =
  >   match char with
  >   | 'a' -> True
  >   | 'e' -> True
  >   end
  > main = vowel?('a')
  > EOF
  $ midnite run vowel.nite
  vowel.nite:2:3: error: this `match` does not cover every case: nothing matches `'b'`
  
   2 |   match char with
     |   ^^^^^
  
  hint: no list of characters covers every Char; match the rest with a name or with `_`, as in `| _ -> …`
  
  midnite: could not compile vowel.nite
  [123]
  $ cat > small.nite << EOF
  > fun small?(char) =
  >   match char with
  >   | 'a'..'z' -> True
  >   | _ -> False
  >   end
  > main = small?('a')
  > EOF
  $ midnite run small.nite
  small.nite:3:5: error: a range cannot be a pattern
  
   3 |   | 'a'..'z' -> True
     |     ^^^^^^^^
  
  hint: match a name and compare it in the branch, as in `| c -> if 'a' <= c and c <= 'z' then … else …`
  
  midnite: could not compile small.nite
  [123]

`String.length`, `String.take` and `String.drop` count characters.
`String.to_list` gives the characters as a list, and `List.to_string`
makes a `String` of one.

  $ midnite run library/counting.nite
  ["******", "desserts", "dni", "b😀a"]
  $ midnite check library/counting.nite
  fun stars(password : String) : String
  fun backwards(text : String) : String
  fun middle(text : String) : String
  main : List<String>

A character counts as one even when JavaScript stores it in two units.

  $ midnite build library/counting.nite -o counting/counting.mjs
  Compiled library/counting.nite to counting/counting.mjs
  $ node --input-type=module -e '
  > import { stars, backwards, middle } from "./counting/counting.mjs";
  > console.log(stars("a😀b"), backwards("a😀b"), middle("12😀34!"));
  > '
  *** b😀a 😀34
  $ find counting -type f | LC_ALL=C sort
  counting/counting.mjs
  counting/midnite/Function.mjs
  counting/midnite/Int.mjs
  counting/midnite/List.mjs
  counting/midnite/Option.mjs
  counting/midnite/Order.mjs
  counting/midnite/Pair.mjs
  counting/midnite/Rational.mjs
  counting/midnite/String.mjs

A `String` is not a list, and neither has methods.

  $ cat > size.nite << EOF
  > main = List.length("abc")
  > EOF
  $ midnite run size.nite
  size.nite:1:20: error: argument 1 of `List.length` must be a List<a>, but this is a String
  
   1 | main = List.length("abc")
     |                    ^^^^^
  
  hint: `List.length` takes a List<a>; for a String, use `String.length(…)`
  
  midnite: could not compile size.nite
  [123]
  $ cat > method.nite << EOF
  > fun long?(text : String) = text.length > 80
  > main = long?("abc")
  > EOF
  $ midnite run method.nite
  method.nite:1:33: error: `text` is a String, not a record
  
   1 | fun long?(text : String) = text.length > 80
     |                                 ^^^^^^
  
  hint: write `String.length(text)` or `text |> String.length()`
  
  midnite: could not compile method.nite
  [123]
  $ cat > slice.nite << EOF
  > main = String.slice("midnite", 2, 5)
  > EOF
  $ midnite run slice.nite
  slice.nite:1:15: error: the module `String` has no value named `slice`
  
   1 | main = String.slice("midnite", 2, 5)
     |               ^^^^^
  
  hint: there is no slice: drop what comes before the part and take the part, as in `text |> String.drop(~count = 2) |> String.take(~count = 3)` for the three characters from position 2 on
  
  midnite: could not compile slice.nite
  [123]

When a program uses another language's names for string functions or
arguments, the hint gives the Midnite spelling.

  $ cat > swap.nite << EOF
  > main = String.replace("a-b", ~each = "-", ~with = "+")
  > EOF
  $ midnite run swap.nite
  swap.nite:1:44: error: `with` is a reserved word, so no argument is given by that name
  
   1 | main = String.replace("a-b", ~each = "-", ~with = "+")
     |                                            ^^^^
  
  hint: `String.replace` takes what it puts in as `~by`: `String.replace(text, ~each = "a", ~by = "b")`
  
  midnite: could not compile swap.nite
  [123]
  $ cat > lines.nite << EOF
  > main = String.lines("a\nb")
  > EOF
  $ midnite run lines.nite
  lines.nite:1:15: error: the module `String` has no value named `lines`
  
   1 | main = String.lines("a\nb")
     |               ^^^^^
  
  hint: split the text where a line ends: `String.split(text, ~separator = "\n")`
  
  midnite: could not compile lines.nite
  [123]
  $ cat > shout.nite << EOF
  > main = String.upcase("a")
  > EOF
  $ midnite run shout.nite
  shout.nite:1:15: error: the module `String` has no value named `upcase`
  
   1 | main = String.upcase("a")
     |               ^^^^^^
  
  hint: the function is `String.to_upper`
  
  midnite: could not compile shout.nite
  [123]

The pipeline returns `None` for a missing field or one that is not a number.

  $ midnite run library/numbers.nite
  [Some(30), None, None]
  $ midnite check library/numbers.nite
  fun third_number(line : String) : Option<Int>
  main : List<Option<Int>>

Read scores line by line and print a table, keeping the invalid entries.

  $ midnite run library/entries.nite
  Ada......12
  Grace.....7
  not an entry: nobody
  not an entry: Lin: 3: 4
  not an entry: Lin: x
  $ midnite check library/entries.nite
  type Entry = Entry(name : String, score : Int)
  # derives Eq
  fun parse(line : String) : Option<Entry>
  fun row(entry : Entry) : String
  fun show(line : String) : String
  main : String

A name that another language has for one of them is an error that names it,
and a literal in quotes where a number is needed is told to lose them.

  $ cat > parse.nite << EOF
  > main = Int.parse("5")
  > EOF
  $ midnite run parse.nite
  parse.nite:1:12: error: the module `Int` has no value named `parse`
  
   1 | main = Int.parse("5")
     |            ^^^^^
  
  hint: the function is `String.to_int`
  
  midnite: could not compile parse.nite
  [123]
  $ cat > global.nite << EOF
  > main = parseFloat("2.5")
  > EOF
  $ midnite run global.nite
  global.nite:1:8: error: there is no function named `parseFloat` in scope
  
   1 | main = parseFloat("2.5")
     |        ^^^^^^^^^^
  
  hint: the function is `String.to_float`
  
  midnite: could not compile global.nite
  [123]
  $ cat > in_quotes.nite << EOF
  > main = Float.round("2.5", ~mode = Rounding.NearestEven)
  > EOF
  $ midnite run in_quotes.nite
  in_quotes.nite:1:20: error: argument 1 of `Float.round` must be a Float, but this is a String
  
   1 | main = Float.round("2.5", ~mode = Rounding.NearestEven)
     |                    ^^^^^
  
  hint: a Float is written without quotes: `2.5`
  
  midnite: could not compile in_quotes.nite
  [123]
  $ cat > twice.nite << EOF
  > main = String.to_int(5)
  > EOF
  $ midnite run twice.nite
  twice.nite:1:22: error: argument 1 of `String.to_int` must be a String, but this is a number
  
   1 | main = String.to_int(5)
     |                      ^
  
  hint: this is already an Int, so there is nothing to convert
  
  midnite: could not compile twice.nite
  [123]

A pattern matches the start of a `String`: a literal, `<>`, and a name for
what follows, which may be nothing. It nests inside other patterns, and binds
more tightly than `::`.

  $ midnite run library/commands.nite
  Pair(42, Pair(["verbose", "", "out"], ["42", "", "?", "", "😀!", "only a smile", "é", ""]))
  $ midnite check library/commands.nite
  fun amount(text : String) : Int
  fun step(total : Int, command : String) : Int
  fun flags(arguments : List<String>) : List<String>
  fun id(field : Option<String>) : String
  fun after_smile(text : String) : String
  main : Pair<Int, Pair<List<String>, List<String>>>

A branch under a shorter start that it has can never be chosen, no list of
starts covers every `String`, and only a literal can stand on the left.

  $ cat > scheme.nite << EOF
  > fun scheme(url) =
  >   match url with
  >   | "http" <> _ -> "web"
  >   | "https:" <> _ -> "safe web"
  >   | _ -> "other"
  >   end
  > main = scheme("https://midnite.dev")
  > EOF
  $ midnite run scheme.nite 2> scheme.txt
  [123]
  $ grep . scheme.txt
  scheme.nite:4:5: error: this branch can never be chosen
   4 |   | "https:" <> _ -> "safe web"
     |     ^^^^^^^^^^^^^
   3 |   | "http" <> _ -> "web"
     |     ^^^^^^^^^^^ already matches everything this pattern matches
  hint: put the more specific pattern first
  midnite: could not compile scheme.nite
  $ cat > starts.nite << EOF
  > fun kind(line) =
  >   match line with
  >   | "#" <> _ -> "a comment"
  >   | "-" <> _ -> "an item"
  >   end
  > main = kind("# a")
  > EOF
  $ midnite run starts.nite
  starts.nite:2:3: error: this `match` does not cover every case: nothing matches `""`
  
   2 |   match line with
     |   ^^^^^
  
  hint: no list of strings covers every String; match the rest with a name or with `_`, as in `| _ -> …`
  
  midnite: could not compile starts.nite
  [123]
  $ cat > ending.nite << EOF
  > fun source?(file) =
  >   match file with
  >   | name <> ".nite" -> True
  >   | _ -> False
  >   end
  > main = source?("main.nite")
  > EOF
  $ midnite run ending.nite
  ending.nite:3:5: error: only a String literal can stand on the left of `<>` in a pattern
  
   3 |   | name <> ".nite" -> True
     |     ^^^^
  
  hint: a name there has nowhere to stop: `"http:" <> rest` matches a String that starts with `http:`; `String.ends_with?(text, ~suffix = ".nite")` asks about the end of one
  
  midnite: could not compile ending.nite
  [123]
  $ cat > joined.nite << EOF
  > fun local?(url) =
  >   match url with
  >   | "http:" <> "//localhost" <> _ -> True
  >   | _ -> False
  >   end
  > main = local?("http://localhost:8000")
  > EOF
  $ midnite run joined.nite
  joined.nite:3:5: error: two literals that are joined in a pattern are written as one
  
   3 |   | "http:" <> "//localhost" <> _ -> True
     |     ^^^^^^^^^^^^^^^^^^^^^^^^
  
  hint: write `"http://localhost" <> _`
  
  midnite: could not compile joined.nite
  [123]

Two `String`s have an order: that of the first characters in which they
differ, by their numbers, with a `String` that another starts with before it.
A function that is generic in what it compares takes `String`s, and is the same
function for numbers.

  $ midnite run library/order.nite
  Pair(["peach", "Zebra", "a"], [True, False, False])
  $ midnite check library/order.nite
  fun first_of(a : a, b : a) : a where a : Comparable
  fun first_string(a : String, b : String) : String
  fun first_int(a : Int, b : Int) : Int
  fun small?(c : Char) : Bool
  fun snake_case?(name : String) : Bool
  main : Pair<List<String>, List<Bool>>

The wrapper for `String` supplies Unicode scalar order, not the order of
UTF-16 units. The same `first_of` also works with an integer order.

  $ midnite build library/order.nite -o order/order.mjs
  Compiled library/order.nite to order/order.mjs
  $ node --input-type=module -e '
  > import { first_string, first_int } from "./order/order.mjs";
  > console.log(first_string("😀", "\uFF5E") === "\uFF5E", first_int(2n, 1n));
  > '
  true 1n

A list of `String`s has no built-in order.

  $ cat > lists_order.nite << EOF
  > main = ["a", "b"] < ["a", "c"]
  > EOF
  $ midnite run lists_order.nite
  lists_order.nite:1:8: error: `<` needs a type that implements `Comparable`, but this is a List<String>
  
   1 | main = ["a", "b"] < ["a", "c"]
     |        ^^^^^^^^^^
  
  hint: to order two lists, take them apart with `match` and compare what is inside
  
  midnite: could not compile lists_order.nite
  [123]
