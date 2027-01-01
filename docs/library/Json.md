# Json

Read and write JSON without rounding numbers or merging object members (experimental).

Write `import Json`. Use `parse` to inspect a document, `to_string` to
write compact JSON and `pretty` to indent it. To read a particular shape
into a type of your own, use `Json.Decode`.

This API may change. The parser builds a list of all the characters
and a tree of the whole document. Limit the size of untrusted inputs.

- `Decimal`: A valid JSON number, even if no `Float` can represent it exactly. Two numbers are equal only if they have the same spelling.
- `Error`: Where and why parsing failed. Lines and columns count from one. A column counts source characters, not bytes. CR, LF and CRLF each start one new line.
- `Value`: A JSON value. An object keeps its members in order, including repeated names. Both order and repetition count for equality.
- `describe`: The line, column and explanation. A caller can put a file name in front.
- `float`: Write a finite `Float` using its shortest round-trip spelling, including the sign of zero. JSON has no infinities or `NaN`, so those give `None`. To write the exact stored fraction instead, use `Float.to_rational` and `Json.rational`.
- `int`: Make a JSON number from an `Int`. To keep a particular spelling use `parse`.
- `parse`: Read exactly one JSON value, with at most 256 nested arrays and objects. Only space, tab, CR and LF count as white space. A surrogate escape must be part of a pair representing one Unicode character.
- `pretty`: Multiline JSON. Indent by `indent` spaces per level, leaving empty containers on one line. Zero or negative widths add no spaces.
- `rational`: Make a JSON number if the fraction has a terminating decimal expansion. Whole numbers keep `.0`. A repeating decimal gives `None` rather than silently rounding. Choose a precision with `Rational.round` first if rounding is appropriate.
- `spelling`: The original number, including the sign, trailing zeros and exponent.
- `to_string`: Compact JSON. Both writers escape strings afresh and keep the original spelling of each number. Neither adds a final newline.

## `Decimal`

```midnite
type Decimal
implement Eq for Decimal
```

A valid JSON number, even if no `Float` can represent it exactly.
Two numbers are equal only if they have the same spelling.

```
Json.parse("1.0") /= Json.parse("1")
Json.parse("1E+400") |> Result.map(Json.to_string) == Ok("1E+400")
```

## `Error`

```midnite
type Error = Error(line : Int, column : Int, message : String)
# derives Eq
```

Where and why parsing failed. Lines and columns count from one.
A column counts source characters, not bytes. CR, LF and CRLF each
start one new line.

```
Json.parse("[\r\n  \"🌙\",]") ==
  Err(Json.Error(line = 2, column = 7, message = "expected a JSON value"))
```

## `Value`

```midnite
type Value =
  | Null
  | Boolean(Bool)
  | Number(Decimal)
  | Text(String)
  | Array(List<Value>)
  | Object(List<Pair<String, Value>>)
# derives Eq
```

A JSON value. An object keeps its members in order, including repeated
names. Both order and repetition count for equality.

```
Json.parse("{\"a\":true,\"a\":null}") ==
  Ok(Json.Object([Pair("a", Json.Boolean(True)), Pair("a", Json.Null)]))
```

## `describe`

```midnite
fun describe(error : Error) : String
```

The line, column and explanation. A caller can put a file name in front.

```
Json.parse("{}\n[]") |> Result.map_error(Json.describe) ==
  Err("2:1: unexpected input after the JSON value")
```

## `float`

```midnite
fun float(value : Float) : Option<Value>
```

Write a finite `Float` using its shortest round-trip spelling, including
the sign of zero. JSON has no infinities or `NaN`, so those give `None`.
To write the exact stored fraction instead, use `Float.to_rational` and
`Json.rational`.

```
Json.float(0.1) |> Option.map(Json.to_string) == Some("0.1")
Json.float(-0.0) |> Option.map(Json.to_string) == Some("-0.0")
Json.float(Float.infinity) == None
```

## `int`

```midnite
fun int(n : Int) : Value
```

Make a JSON number from an `Int`. To keep a particular spelling use `parse`.

```
Json.parse("-42") == Ok(Json.int(-42))
Json.to_string(Json.int(9007199254740993)) == "9007199254740993"
```

## `parse`

```midnite
fun parse(text : String) : Result<Value, Error>
```

Read exactly one JSON value, with at most 256 nested arrays and objects.
Only space, tab, CR and LF count as white space. A surrogate escape must
be part of a pair representing one Unicode character.

```
Json.parse(" [true, null] ") == Ok(Json.Array([Json.Boolean(True), Json.Null]))
Json.parse("\"\\uD83D\\uDE00\"") == Ok(Json.Text("😀"))
Json.parse("01") |> Result.map_error(Json.describe) ==
  Err("1:2: a number cannot have a leading zero")
```

## `pretty`

```midnite
fun pretty(value : Value, ~indent : Int) : String
```

Multiline JSON. Indent by `indent` spaces per level, leaving empty
containers on one line. Zero or negative widths add no spaces.

```
Json.pretty(Json.Array([Json.int(42), Json.Object([])]), ~indent = 2) == "[\n  42,\n  {}\n]"
```

## `rational`

```midnite
fun rational(value : Rational) : Option<Value>
```

Make a JSON number if the fraction has a terminating decimal expansion.
Whole numbers keep `.0`. A repeating decimal gives `None` rather than
silently rounding. Choose a precision with `Rational.round` first if
rounding is appropriate.

```
Json.rational(1 / 8) |> Option.map(Json.to_string) == Some("0.125")
Json.rational(9007199254740993.01) |> Option.map(Json.to_string) ==
  Some("9007199254740993.01")
Json.rational(1 / 3) == None
```

## `spelling`

```midnite
fun spelling(decimal : Decimal) : String
```

The original number, including the sign, trailing zeros and exponent.

```
(match Json.parse("-0.50e+2") with
 | Ok(Json.Number(n)) -> Some(Json.spelling(n))
 | _ -> None
 end) == Some("-0.50e+2")
```

## `to_string`

```midnite
fun to_string(value : Value) : String
```

Compact JSON. Both writers escape strings afresh and keep the original
spelling of each number. Neither adds a final newline.

```
Json.parse("{\"a\": -0, \"a\": [1.00, 1E+400]}") |> Result.map(Json.to_string) ==
  Ok("{\"a\":-0,\"a\":[1.00,1E+400]}")
Json.to_string(Json.Text("a\nb")) == "\"a\\nb\""
```
