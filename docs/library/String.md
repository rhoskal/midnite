# String

Text: how long it is, the parts of it, and what it reads as.

Pass the text first and name settings such as `~count` and `~separator`.
Lengths and positions count characters, not bytes.

- `at`: The character at a position, counted from 0, or `None` when the text has no such position.
- `contains?`: Whether `part` is somewhere in the text. `""` is in every `String`.
- `drop`: The text without its first `count` characters.
- `ends_with?`: Whether the text ends with `suffix`.
- `length`: The number of characters.
- `pad_end`: The same with the `fill` after the text.
- `pad_start`: The text with as many `fill` in front of it as bring it to `width` characters. A text that is that long already comes back as it is.
- `repeat`: The text `times` times over, and `""` when `times` is 0 or less.
- `replace`: The text with `by` in the place of every `each`.
- `split`: The parts of the text between the places where `separator` is found, from the left. There is one part more than the times it is found, so the list is never empty, and `""` is found before every character and at the end.
- `starts_with?`: Whether the text begins with `prefix`.
- `take`: The first `count` characters, or the whole text when it has no more.
- `to_dec`: Read an exact `Dec`, or `None` if the text is not a number, the value is out of range or it would need rounding. Write an optional `-`, digits, an optional point followed by digits, and an optional exponent (`e` or `E`, an optional sign and digits).
- `to_float`: The `Float` nearest to the number that the text writes, or `None` when it writes none: what an `Int` is written as, then a point with digits after it or none, then an exponent or none.
- `to_int`: The `Int` that the text writes, or `None` if the number does not fit or the text is not a number. A `-` or none, then one decimal digit or more, and nothing else.
- `to_list`: The characters, in order.
- `to_lower`: The text in lowercase, using the default rules of Unicode 18.0.0, not the machine's language. The letters around a Greek `Σ` decide its form.
- `to_upper`: The text in uppercase, using the default rules of Unicode 18.0.0, not the machine's language. One character can become several.
- `trim`: The text without the white space at its start and at its end. White space is what `Char.whitespace?` says it is.
- `trim_end`: The text without the white space at its end.
- `trim_start`: The text without the white space at its start.

## `at`

```midnite
fun at(text : String, ~index : Int) : Option<Char>
```

The character at a position, counted from 0, or `None` when the text has no
such position.

```
String.at("abc", ~index = 0) == Some('a')
String.at("abc", ~index = 3) == None
String.at("abc", ~index = -1) == None
```

## `contains?`

```midnite
fun contains?(text : String, ~part : String) : Bool
```

Whether `part` is somewhere in the text. `""` is in every `String`.

```
String.contains?("hello", ~part = "ell")
not String.contains?("hello", ~part = "L")
```

## `drop`

```midnite
fun drop(text : String, ~count : Int) : String
```

The text without its first `count` characters.

```
String.drop("hello", ~count = 2) == "llo"
String.drop("hi", ~count = 5) == ""
String.drop("hello", ~count = 0) == "hello"
```

## `ends_with?`

```midnite
fun ends_with?(text : String, ~suffix : String) : Bool
```

Whether the text ends with `suffix`.

```
String.ends_with?("photo.png", ~suffix = ".png")
```

## `length`

```midnite
fun length(text : String) : Int
```

The number of characters.

```
String.length("héllo") == 5
String.length("") == 0
```

## `pad_end`

```midnite
fun pad_end(text : String, ~width : Int, ~fill : Char) : String
```

The same with the `fill` after the text.

```
String.pad_end("7", ~width = 3, ~fill = '.') == "7.."
```

## `pad_start`

```midnite
fun pad_start(text : String, ~width : Int, ~fill : Char) : String
```

The text with as many `fill` in front of it as bring it to `width`
characters. A text that is that long already comes back as it is.

```
String.pad_start("7", ~width = 3, ~fill = '0') == "007"
String.pad_start("1234", ~width = 3, ~fill = '0') == "1234"
```

## `repeat`

```midnite
fun repeat(text : String, ~times : Int) : String
```

The text `times` times over, and `""` when `times` is 0 or less.

```
String.repeat("ab", ~times = 3) == "ababab"
String.repeat("ab", ~times = 0) == ""
```

## `replace`

```midnite
fun replace(text : String, ~each : String, ~by : String) : String
```

The text with `by` in the place of every `each`.

```
String.replace("a-b-c", ~each = "-", ~by = "+") == "a+b+c"
```

## `split`

```midnite
fun split(text : String, ~separator : String) : List<String>
```

The parts of the text between the places where `separator` is found, from
the left. There is one part more than the times it is found, so the list is
never empty, and `""` is found before every character and at the end.

```
String.split("a,b,c", ~separator = ",") == ["a", "b", "c"]
String.split("a,b,,c", ~separator = ",") == ["a", "b", "", "c"]
String.split("abc", ~separator = ",") == ["abc"]
String.split("ab", ~separator = "") == ["", "a", "b", ""]
```

## `starts_with?`

```midnite
fun starts_with?(text : String, ~prefix : String) : Bool
```

Whether the text begins with `prefix`.

```
String.starts_with?("https://midnite", ~prefix = "https")
```

## `take`

```midnite
fun take(text : String, ~count : Int) : String
```

The first `count` characters, or the whole text when it has no more.

```
String.take("hello", ~count = 2) == "he"
String.take("hi", ~count = 5) == "hi"
String.take("hello", ~count = 0) == ""
```

## `to_dec`

```midnite
fun to_dec(text : String) : Option<Dec>
```

Read an exact `Dec`, or `None` if the text is not a number, the value
is out of range or it would need rounding. Write an optional `-`, digits,
an optional point followed by digits, and an optional exponent (`e` or
`E`, an optional sign and digits).

```
String.to_dec("19.90") == String.to_dec("19.9")
String.to_dec("1E+3") == Some(Int.to_dec(1000))
String.to_dec("1.0e-19") == None
```

## `to_float`

```midnite
fun to_float(text : String) : Option<Float>
```

The `Float` nearest to the number that the text writes, or `None` when
it writes none: what an `Int` is written as, then a point with digits
after it or none, then an exponent or none.

```
String.to_float("2.5") == Some(2.5f64)
String.to_float("1e3") == Some(1000.0f64)
String.to_float("two") == None
```

## `to_int`

```midnite
fun to_int(text : String) : Option<Int>
```

The `Int` that the text writes, or `None` if the number does not fit or
the text is not a number. A `-` or none, then one decimal digit or more,
and nothing else.

```
String.to_int("42") == Some(42)
String.to_int("-7") == Some(-7)
String.to_int("9223372036854775808") == None
String.to_int("4.2") == None
String.to_int("") == None
```

## `to_list`

```midnite
fun to_list(text : String) : List<Char>
```

The characters, in order.

```
String.to_list("hi") == ['h', 'i']
String.to_list("") == []
```

## `to_lower`

```midnite
fun to_lower(text : String) : String
```

The text in lowercase, using the default rules of Unicode 18.0.0, not
the machine's language. The letters around a Greek `Σ` decide its form.

```
String.to_lower("Hello!") == "hello!"
String.to_lower("ΟΣ ΟΣΑ") == "ος οσα"
String.to_lower("İ") == "i\u{307}"
```

## `to_upper`

```midnite
fun to_upper(text : String) : String
```

The text in uppercase, using the default rules of Unicode 18.0.0, not
the machine's language. One character can become several.

```
String.to_upper("Hello!") == "HELLO!"
String.to_upper("Straße") == "STRASSE"
```

## `trim`

```midnite
fun trim(text : String) : String
```

The text without the white space at its start and at its end. White space
is what `Char.whitespace?` says it is.

```
String.trim("  hi \n") == "hi"
```

## `trim_end`

```midnite
fun trim_end(text : String) : String
```

The text without the white space at its end.

```
String.trim_end("  hi ") == "  hi"
```

## `trim_start`

```midnite
fun trim_start(text : String) : String
```

The text without the white space at its start.

```
String.trim_start("  hi ") == "hi "
```
