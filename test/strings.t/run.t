A `Char` is one character, written between single quotes. `midnite run`
prints one the way it is written, also when it is all there is to print, and
`Int.to_char` has no character for a number that is not one's.

  $ midnite run library/chars.nite
  Report(codes = [44, 39, 128512], chars = ['a', 'é', '\n', '\t', '\'', '\\', '"', '\u{7}', '😀'], made = [Some('a'), Some('é'), None, None, None], text = "a!😀", same = True)
  $ midnite check library/chars.nite
  type Report = Report(codes : List<Int>, chars : List<Char>, made : List<Option<Char>>, text : String, same : Bool)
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

In JavaScript a `Char` is the number of its character, so two of them are
compared as numbers are, and `Char.to_int` converts that number to a bigint.

  $ midnite build library/chars.nite -o chars/chars.mjs
  Compiled library/chars.nite to chars/chars.mjs
  $ grep -e '^const [a-z]' -e 'return.*char' chars/chars.mjs
    return BigInt(char);
    return String.fromCodePoint(char) + "!";
  const comma = 44;
  const quote = 39;
  const smile = 128512;
  const main = Report($list([code(comma), code(quote), code(smile)]), $list([97, 233, 10, 9, quote, 92, 34, 7, smile]), $list([$Int.to_char(97n), $Int.to_char(233n), $Int.to_char($checked(-1n)), $Int.to_char(55296n), $Int.to_char(1114112n)]), shout(97) + String.fromCodePoint(smile), comma === 44 && quote !== comma);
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

In JavaScript a `Char` pattern tests the number, and `<=` is JavaScript's own.

  $ midnite build library/letters.nite -o letters/letters.mjs
  Compiled library/letters.nite to letters/letters.mjs
  $ grep -e 'char [=<]' letters/letters.mjs
    if (char === 32) {
    } else if (char === 10) {
      return $Char.digit$q(char) ? "a digit" : 97 <= char && char <= 122 ? "a small letter" : $Char.whitespace$q(char) ? "white space" : "something else";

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

What takes a `String` apart counts characters: `String.length`, `String.at`,
`String.take` and `String.drop` as their twins of `List` count elements, and
the two pads. `String.to_list` gives the characters as a list, and
`List.to_string` makes a `String` of one.

  $ midnite run library/counting.nite
  Pair(["******", "desserts", "dni", "Ada......12", "Grace.....7", "b😀a"], Pair([3, 2, 0], [Some('😀'), Some('b'), None, None]))
  $ midnite check library/counting.nite
  fun stars(password : String) : String
  fun backwards(text : String) : String
  fun middle(text : String) : String
  fun row(name : String, score : Int) : String
  smile : String
  main : Pair<List<String>, Pair<List<Int>, List<Option<Char>>>>

A character is one however many units JavaScript stores it in, so what counts
them is a helper that walks the `String`.

  $ midnite build library/counting.nite -o counting/counting.mjs
  Compiled library/counting.nite to counting/counting.mjs
  $ grep -A 1 -e '^function [a-z]' counting/counting.mjs | grep return
    return $String.repeat("*", $length(password));
    return $List.to_string($List.reverse($list(Array.from(text, (char) => char.codePointAt(0)))));
    return $take($drop(text, 2n), 3n);
    return $String.pad_end(name, 7n, 46) + $String.pad_start(String(score), 4n, 46);
  $ grep -A 6 -e '^function .length' counting/counting.mjs
  function $length(text) {
    let count = 0;
    for (const _ of text) {
      count++;
    }
    return BigInt(count);
  }
  $ find counting -type f | LC_ALL=C sort
  counting/counting.mjs
  counting/midnite/Function.mjs
  counting/midnite/List.mjs
  counting/midnite/Option.mjs
  counting/midnite/Order.mjs
  counting/midnite/Pair.mjs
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

`String.split` gives the parts of a `String` between the places where a
separator is found, one more than the times it is found, and `List.join`
undoes it. `String.replace` is the two together, and the three that trim take
white space off the ends.

  $ midnite run library/scores.nite
  Pair("Ada......12\nGrace.....7\nnot an entry: nobody\nnot an entry: Lin: 3: 4", Pair([["a", "b", "", "c"], [""], ["", "a"], ["", "a", "😀", "b", ""]], ["a+b+c", "-a-b-c-", "5 $&", "a  |", "  a|", "a b"]))
  $ midnite check library/scores.nite
  type Entry = Entry(name : String, score : String)
  fun parse(line : String) : Option<Entry>
  fun row(entry : Entry) : String
  fun show(line : String) : String
  table : String
  main : Pair<String, Pair<List<List<String>>, List<String>>>

White space is the 25 characters that `Char.whitespace?` says, for the
functions that trim as well: the program asks about every character there is.

  $ midnite run library/whitespace.nite
  Pair(True, 25)

In JavaScript a split is JavaScript's own but for the empty separator, and a
trim goes by the white space of Midnite and not by JavaScript's.

  $ midnite build library/scores.nite -o scores/scores.mjs
  Compiled library/scores.nite to scores/scores.mjs
  $ grep -A 2 -e '^function .split' scores/scores.mjs
  function $split(text, separator) {
    return $list(separator === "" ? ["", ...text, ""] : text.split(separator));
  }
  $ grep -e '^const table' scores/scores.mjs
  const table = $List.join($List.map($split(" Ada : 12\nGrace:7\nnobody\nLin: 3: 4", "\n"), show), "\n");
  $ grep -A 1 -e 'function replace' scores/midnite/String.mjs
  function replace(text, each, by) {
    return $List.join($split(text, each), by);
  $ grep -A 1 -e 'function trim(' scores/midnite/String.mjs
  function trim(text) {
    return $trim_end($trim_start(text));

What another language calls one of them, or one of their arguments, is an
error that names it.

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

`String.to_upper` and `String.to_lower` use Unicode's default mappings,
including expansions and the final form of Greek sigma.

  $ midnite run library/casing.nite
  Cases(upper = ["", "STRASSE", "FFI", "II", "ĀĀĂĂ", "CAFÉ😀"], lower = ["", "i", "āāăă", "σ", "σσς", "a σ", "a'ς!", "aσ'b", "aς😀b"], marks = True, supplementary = True, unicode_18 = True)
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

`String.to_int` and `String.to_float` read a number from a `String`, and each
is `None` for a text that does not write one: nothing around the number is
skipped, and nothing but the digits `0` to `9` is a digit.

  $ midnite run library/numbers.nite
  Pair([Some(30), None, None], Pair([Some(42), Some(-7), Some(7), None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None], [Some(42.0), Some(-7.0), Some(7.0), Some(2.5), Some(1000.0), Some(1000.0), None, None, None, None, None, None, None, None, None, None, None, None, None, None, None]))
  $ midnite check library/numbers.nite
  fun third_number(line : String) : Option<Int>
  texts : List<String>
  main : Pair<List<Option<Int>>, Pair<List<Option<Int>>, List<Option<Float>>>>

Both endpoints read back, even after many leading zeros. A number one
past either endpoint, or a text of thousands of significant digits, gives
`None`.

  $ midnite run library/limits.nite
  Pair(Pair(True, True), Pair([Some(9223372036854775807), Some(-9223372036854775808), None, None, None, Some(0)], [None, Some(0.0), Some(0.0), Some(0.1)]))

`List.range` stops before it would step below the smallest Int. A short
string can have an extreme width or index without overflowing either.

  $ midnite run library/count_limits.nite
  Report(ranges = [[-9223372036854775808], [-9223372036854775808, -9223372036854775807], [9223372036854775807], []], lengths = [2, 3], positions = [None, None, None, None], cuts = ["a😀", "", "", "a😀"], pads = ["a", "b"], characters = [None, None, Some('😀')])

With the functions that split, trim and pad, the two read a text line by line
and write it out again.

  $ midnite run library/entries.nite
  Ada......12
  Grace.....7
  not an entry: nobody
  not an entry: Lin: x
  $ midnite check library/entries.nite
  type Entry = Entry(name : String, score : Int)
  fun parse(line : String) : Option<Entry>
  fun row(entry : Entry) : String
  fun show(line : String) : String
  main : String

Both JavaScript readers take more than Midnite does. Check the spelling
before either one reads the text.

  $ midnite build library/numbers.nite -o numbers/numbers.mjs
  Compiled library/numbers.nite to numbers/numbers.mjs
  $ grep -A 2 -e '^function .is_' numbers/midnite/String.mjs
  function $is_int(text) {
    return /^-?0*[0-9]{1,19}$/.test(text) && $in_range(BigInt(text));
  }
  --
  function $is_float(text) {
    return /^-?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?$/.test(text) && Number.isFinite(Number(text));
  }
  $ grep -A 1 -e '^function to_' numbers/midnite/String.mjs
  function to_int(text) {
    return $is_int(text) ? $Option.Some(BigInt(text)) : $Option.None;
  --
  function to_float(text) {
    return $is_float(text) ? $Option.Some(Number(text)) : $Option.None;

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
  > main = Float.round("2.5")
  > EOF
  $ midnite run in_quotes.nite
  in_quotes.nite:1:20: error: argument 1 of `Float.round` must be a Float, but this is a String
  
   1 | main = Float.round("2.5")
     |                    ^^^^^
  
  hint: a Float is written without quotes: `2.5`
  
  midnite: could not compile in_quotes.nite
  [123]
  $ cat > twice.nite << EOF
  > main = String.to_int(5)
  > EOF
  $ midnite run twice.nite
  twice.nite:1:22: error: argument 1 of `String.to_int` must be a String, but this is an Int
  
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

In JavaScript the test is `startsWith`, and the rest is cut after the UTF-16
units of the literal, which the compiler counts.

  $ midnite build library/commands.nite -o commands/commands.mjs
  Compiled library/commands.nite to commands/commands.mjs
  $ grep -B 1 -A 2 -e 'startsWith' commands/commands.mjs
  function step(total, command) {
    if (command.startsWith("add ")) {
      const text = command.slice(4);
      return $checked(total + amount(text));
    } else if (command.startsWith("sub ")) {
      const text = command.slice(4);
      return $checked(total - amount(text));
  --
        return $empty;
      } else if (arguments$.$ === "::" && arguments$.$0.startsWith("--")) {
        const flag = arguments$.$0.slice(2);
        const rest = arguments$.$1;
  --
  function id(field) {
    if (field.$ === "Some" && field.$0.startsWith("id:")) {
      const number = field.$0.slice(3);
      return number;
  --
  function after_smile(text) {
    if (text.startsWith("😀é")) {
      const rest = text.slice(3);
      return rest;
    } else if (text.startsWith("😀")) {
      return "only a smile";
    } else {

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
  Pair(Pair(["peach", "Zebra", "a"], [True, False, False]), Pair([[True, True, False, False], [False, True, False, True], [False, False, True, True], [True, True, False, False], [False, True, True]], [[True, True, False, False], [False, False, True, True], [False, False, False, False], [False, True, False, True]]))
  $ midnite check library/order.nite
  fun first_of(a : a, b : a) : a where a : Comparable
  fun small?(c : Char) : Bool
  fun snake_case?(name : String) : Bool
  fun order(a : a, b : a) : List<Bool> where a : Comparable
  nan : Float
  main : Pair<Pair<List<String>, List<Bool>>, Pair<List<List<Bool>>, List<List<Bool>>>>

JavaScript orders two strings by their UTF-16 units, which puts a character
above `\u{FFFF}` before some that are below it, so `<` on two `String`s is a
helper that goes by characters. On numbers it stays JavaScript's own.

  $ midnite build library/order.nite -o order/order.mjs
  Compiled library/order.nite to order/order.mjs
  $ grep -A 11 -e '^function .compare' order/order.mjs
  function $compare(a, b) {
    if (typeof a !== "string") {
      return a < b ? -1 : a > b ? 1 : a === b ? 0 : NaN;
    }
    const length = Math.min(a.length, b.length);
    for (let index = 0; index < length; index++) {
      if (a.charCodeAt(index) !== b.charCodeAt(index)) {
        return a.codePointAt(index) - b.codePointAt(index);
      }
    }
    return a.length - b.length;
  }
  $ grep -A 2 -e '^function first_of' -e '^function small' order/order.mjs
  function first_of($e1, a, b) {
    return $relation($e1, a, b) < 0 ? a : b;
  }
  --
  function small$q(c) {
    return 97 <= c && c <= 122;
  }

The four operators say about two `String`s what the order of their characters
says, also where JavaScript's own order differs: the program asks about every
two of 57 `String`s.

  $ midnite run library/agree.nite
  Pair(True, 3249)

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
