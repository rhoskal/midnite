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
- `to_float`: Read a decimal number as the nearest `Float`, with ties to even. The fractional part and exponent are both optional. A very small number can round to signed zero. Invalid text and overflow give `None`. For an exact value use `String.to_rational`.
- `to_int`: Read an optional `-` followed by one or more decimal digits. Return `None` for any other spelling. No digits are rounded or discarded.
- `to_list`: The characters, in order.
- `to_lower`: The text in lowercase, using the default rules of Unicode 18.0.0, not the machine's language. The letters around a Greek `Σ` decide its form.
- `to_rational`: Read an integer, decimal or ratio exactly. A zero denominator or an invalid spelling gives `None`.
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

## `to_float`

```midnite
fun to_float(text : String) : Option<Float>
```

Read a decimal number as the nearest `Float`, with ties to even. The
fractional part and exponent are both optional. A very small number
can round to signed zero. Invalid text and overflow give `None`.
For an exact value use `String.to_rational`.

```
String.to_float("2.5") == Some(2.5)
String.to_float("1e3") == Some(1000.0)
String.to_float("1e400") == None
String.to_float("two") == None
```

## `to_int`

```midnite
fun to_int(text : String) : Option<Int>
```

Read an optional `-` followed by one or more decimal digits. Return
`None` for any other spelling. No digits are rounded or discarded.

```
String.to_int("42") == Some(42)
String.to_int("-7") == Some(-7)
String.to_int("9223372036854775808") == Some(9223372036854775808)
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

## `to_rational`

```midnite
fun to_rational(text : String) : Option<Rational>
```

Read an integer, decimal or ratio exactly. A zero denominator or
an invalid spelling gives `None`.

An integer or a decimal with digits on both sides of the point can
end in `e` or `E` and a signed or unsigned exponent. A ratio takes
two integers separated by `/`. No spaces, leading `+` or digit
separators.

For a nonzero value the exponent must be between -10,000 and 10,000
inclusive. This limits how far a short input can move the point, not
how many digits you can write out. Zero needs no expansion.

```
String.to_rational("-2/4") == Some(-0.5)
String.to_rational("1.25e2") == Some(125)
String.to_rational("1e10001") == None
String.to_rational("1/0") == None
String.to_rational("NaN") == None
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
