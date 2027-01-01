# String

Search, split and transform text, or read it as a number.

Pass the text first and name settings such as `~count` and `~separator`.
Lengths and positions count Unicode scalar values, not bytes or display
columns. Text isn't normalised. For UTF-8 bytes, use `Bytes.from_string`.

**21 stable** · Since 0.1.0

- `at`: The character at zero-based `index`, or `None` if out of bounds.
- `contains?`: Whether `part` occurs anywhere in `text`, matching case exactly.
- `drop`: Skip the first `count` characters and return the rest.
- `ends_with?`: Whether the text ends with `suffix`.
- `length`: The number of Unicode scalar values in `text`.
- `pad_end`: Add `fill` on the right until `text` is at least `width` characters long.
- `pad_start`: Add `fill` on the left until `text` is at least `width` characters long.
- `repeat`: Repeat `text` the given number of times.
- `replace`: Replace all non-overlapping occurrences of `each` with `by`.
- `split`: Split `text` at each non-overlapping occurrence of `separator`.
- `starts_with?`: Whether the text begins with `prefix`.
- `take`: Take up to `count` characters from the start of `text`.
- `to_dec`: Read a `Dec` without rounding.
- `to_float`: Read a number as the nearest `Float`, or return `None` on failure.
- `to_int`: Read a base-ten `Int`, or return `None` for invalid or out-of-range input.
- `to_list`: The characters of `text` in order.
- `to_lower`: Convert `text` to lowercase using the default rules of Unicode 18.0.0.
- `to_upper`: Convert `text` to uppercase using the default rules of Unicode 18.0.0.
- `trim`: Remove white space from both ends of `text`.
- `trim_end`: Remove trailing white space as defined by `Char.whitespace?`.
- `trim_start`: Remove leading white space as defined by `Char.whitespace?`.

## `at`

```midnite
fun at(text : String, ~index : Int) : Option<Char>
```

The character at zero-based `index`, or `None` if out of bounds.

**Example**

```midnite
String.at("abc", ~index = 0) == Some('a')
String.at("abc", ~index = 3) == None
String.at("abc", ~index = -1) == None
```

**Stable** · Since 0.1.0

## `contains?`

```midnite
fun contains?(text : String, ~part : String) : Bool
```

Whether `part` occurs anywhere in `text`, matching case exactly.

Every string contains `""`.

**Example**

```midnite
String.contains?("hello", ~part = "ell")
not String.contains?("hello", ~part = "L")
```

**Stable** · Since 0.1.0

## `drop`

```midnite
fun drop(text : String, ~count : Int) : String
```

Skip the first `count` characters and return the rest.

A zero or negative `count` leaves `text` unchanged. Skipping past
the end gives `""`.

**Example**

```midnite
String.drop("hello", ~count = 2) == "llo"
String.drop("hi", ~count = 5) == ""
String.drop("hello", ~count = 0) == "hello"
```

**Stable** · Since 0.1.0

## `ends_with?`

```midnite
fun ends_with?(text : String, ~suffix : String) : Bool
```

Whether the text ends with `suffix`.

**Example**

```midnite
String.ends_with?("photo.png", ~suffix = ".png")
```

**Stable** · Since 0.1.0

## `length`

```midnite
fun length(text : String) : Int
```

The number of Unicode scalar values in `text`.

A combining accent counts separately from the letter before it.

**Example**

```midnite
String.length("héllo") == 5
String.length("") == 0
```

**Stable** · Since 0.1.0

## `pad_end`

```midnite
fun pad_end(text : String, ~width : Int, ~fill : Char) : String
```

Add `fill` on the right until `text` is at least `width` characters long.

Longer strings are never truncated.

**Example**

```midnite
String.pad_end("7", ~width = 3, ~fill = '.') == "7.."
```

**Stable** · Since 0.1.0

## `pad_start`

```midnite
fun pad_start(text : String, ~width : Int, ~fill : Char) : String
```

Add `fill` on the left until `text` is at least `width` characters long.

Longer strings are never truncated.

**Example**

```midnite
String.pad_start("7", ~width = 3, ~fill = '0') == "007"
String.pad_start("1234", ~width = 3, ~fill = '0') == "1234"
```

**Stable** · Since 0.1.0

## `repeat`

```midnite
fun repeat(text : String, ~times : Int) : String
```

Repeat `text` the given number of times.

A zero or negative `times` gives `""`.

**Example**

```midnite
String.repeat("ab", ~times = 3) == "ababab"
String.repeat("ab", ~times = 0) == ""
```

**Stable** · Since 0.1.0

## `replace`

```midnite
fun replace(text : String, ~each : String, ~by : String) : String
```

Replace all non-overlapping occurrences of `each` with `by`.

Both strings are literal. If `each` is empty, insert `by` before every
character and at the end.

**Example**

```midnite
String.replace("a-b-c", ~each = "-", ~by = "+") == "a+b+c"
```

**Stable** · Since 0.1.0

## `split`

```midnite
fun split(text : String, ~separator : String) : List<String>
```

Split `text` at each non-overlapping occurrence of `separator`.

Match from left to right and keep empty parts, including those at
either end. The result always has one more part than matches.
An empty separator matches before every character and at the end.

**Example**

```midnite
String.split("a,b,c", ~separator = ",") == ["a", "b", "c"]
String.split("a,b,,c", ~separator = ",") == ["a", "b", "", "c"]
String.split("abc", ~separator = ",") == ["abc"]
String.split("ab", ~separator = "") == ["", "a", "b", ""]
```

**Stable** · Since 0.1.0

## `starts_with?`

```midnite
fun starts_with?(text : String, ~prefix : String) : Bool
```

Whether the text begins with `prefix`.

**Example**

```midnite
String.starts_with?("https://midnite", ~prefix = "https")
```

**Stable** · Since 0.1.0

## `take`

```midnite
fun take(text : String, ~count : Int) : String
```

Take up to `count` characters from the start of `text`.

A zero or negative `count` gives `""`.

**Example**

```midnite
String.take("hello", ~count = 2) == "he"
String.take("hi", ~count = 5) == "hi"
String.take("hello", ~count = 0) == ""
```

**Stable** · Since 0.1.0

## `to_dec`

```midnite
fun to_dec(text : String) : Option<Dec>
```

Read a `Dec` without rounding.

Write an optional `-`, digits, an optional point followed by digits,
and an optional exponent (`e` or `E`, an optional sign and digits).
Invalid text, overflow and values that need rounding all give `None`.

**Example**

```midnite
String.to_dec("19.90") == String.to_dec("19.9")
String.to_dec("1E+3") == Some(Int.to_dec(1000))
String.to_dec("1.0e-19") == None
```

**Stable** · Since 0.1.0

## `to_float`

```midnite
fun to_float(text : String) : Option<Float>
```

Read a number as the nearest `Float`, or return `None` on failure.

Use the same spelling as for `String.to_dec`, without an `f64` suffix.
Very small numbers can round to zero. Invalid text, overflow to infinity,
`"NaN"` and `"Infinity"` give `None`.

**Example**

```midnite
String.to_float("2.5") == Some(2.5f64)
String.to_float("1e3") == Some(1000.0f64)
String.to_float("two") == None
```

**Stable** · Since 0.1.0

## `to_int`

```midnite
fun to_int(text : String) : Option<Int>
```

Read a base-ten `Int`, or return `None` for invalid or out-of-range input.

The whole string must be an optional `-` followed by one or more
digits from `0` through `9`. Leading zeros are allowed, but white
space, a leading `+`, underscores and base prefixes aren't.

**Example**

```midnite
String.to_int("42") == Some(42)
String.to_int("-7") == Some(-7)
String.to_int("9223372036854775808") == None
String.to_int("4.2") == None
String.to_int("") == None
```

**Stable** · Since 0.1.0

## `to_list`

```midnite
fun to_list(text : String) : List<Char>
```

The characters of `text` in order.

Use `List.to_string` to join them again.

**Example**

```midnite
String.to_list("hi") == ['h', 'i']
String.to_list("") == []
```

**Stable** · Since 0.1.0

## `to_lower`

```midnite
fun to_lower(text : String) : String
```

Convert `text` to lowercase using the default rules of Unicode 18.0.0.

The letters around a Greek `Σ` decide its form. The machine's language
has no effect.

**Example**

```midnite
String.to_lower("Hello!") == "hello!"
String.to_lower("ΟΣ ΟΣΑ") == "ος οσα"
String.to_lower("İ") == "i\u{307}"
```

**Stable** · Since 0.1.0

## `to_upper`

```midnite
fun to_upper(text : String) : String
```

Convert `text` to uppercase using the default rules of Unicode 18.0.0.

One character can become several. The machine's language has no effect.

**Example**

```midnite
String.to_upper("Hello!") == "HELLO!"
String.to_upper("Straße") == "STRASSE"
```

**Stable** · Since 0.1.0

## `trim`

```midnite
fun trim(text : String) : String
```

Remove white space from both ends of `text`.

`Char.whitespace?` determines which characters to remove.

**Example**

```midnite
String.trim("  hi \n") == "hi"
```

**Stable** · Since 0.1.0

## `trim_end`

```midnite
fun trim_end(text : String) : String
```

Remove trailing white space as defined by `Char.whitespace?`.

**Example**

```midnite
String.trim_end("  hi ") == "  hi"
```

**Stable** · Since 0.1.0

## `trim_start`

```midnite
fun trim_start(text : String) : String
```

Remove leading white space as defined by `Char.whitespace?`.

**Example**

```midnite
String.trim_start("  hi ") == "hi "
```

**Stable** · Since 0.1.0
