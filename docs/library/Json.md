# Json

Read and write JSON without rounding numbers or merging object members.

Write `import Json`. Use `Json.parse` to inspect a document,
`Json.to_string` to write compact JSON and `Json.pretty` to indent it.
To read a known shape into a type of your own, use `Json.Decode`.

Limit the size of untrusted inputs. The parser builds a list of all
the characters and a tree of the whole document.

**11 experimental** · Since 0.1.0

- `Error`: The location and cause of a JSON syntax error.
- `Numeral`: The exact spelling of a valid JSON number.
- `Value`: A JSON null, boolean, number, string, array or object.
- `dec`: Make a JSON number with the exact value of `n`.
- `describe`: Format a syntax error as `line:column: message`.
- `float`: Make a JSON number from a finite `Float`, or return `None`.
- `int`: Make a JSON number from an `Int` without losing precision.
- `parse`: Read exactly one JSON value, allowing surrounding white space.
- `pretty`: Write multiline JSON with `indent` spaces per level.
- `spelling`: The number as written, including its sign, trailing zeros and exponent.
- `to_string`: Write compact JSON without a final newline.

## `Error`

```midnite
type Error = Error(line : Int, column : Int, message : String)
# derives Eq
```

The location and cause of a JSON syntax error.

Lines and columns start at 1. Columns count source characters, not
bytes. CR, LF and CRLF each start one new line.

**Example**

```midnite
Json.parse("[\r\n  \"🌙\",]") ==
  Err(Json.Error(line = 2, column = 7, message = "expected a JSON value"))
```

**Experimental** · Since 0.1.0

## `Numeral`

```midnite
type Numeral
implement Eq for Numeral
```

The exact spelling of a valid JSON number.

The number need not fit in an `Int`, `Dec` or `Float`. Equality compares
spellings, not numeric values.

**Example**

```midnite
Json.parse("1.0") /= Json.parse("1")
Json.parse("1E+400") |> Result.map(Json.to_string) == Ok("1E+400")
```

**Experimental** · Since 0.1.0

## `Value`

```midnite
type Value =
  | Null
  | Boolean(Bool)
  | Number(Numeral)
  | Text(String)
  | Array(List<Value>)
  | Object(List<Pair<String, Value>>)
# derives Eq
```

A JSON null, boolean, number, string, array or object.

An object keeps its members in order, including repeated names.
Both order and repetition count for equality. Numbers compare by
spelling, so `1` and `1.0` are distinct.

**Example**

```midnite
Json.parse("{\"a\":true,\"a\":null}") ==
  Ok(Json.Object([Pair("a", Json.Boolean(True)), Pair("a", Json.Null)]))
```

**Experimental** · Since 0.1.0

## `dec`

```midnite
fun dec(n : Dec) : Value
```

Make a JSON number with the exact value of `n`.

`Dec.to_string` determines the spelling. If the original spelling
matters, keep the number returned by `Json.parse` instead.

**Example**

```midnite
Json.to_string(Json.dec(Int.to_dec(42))) == "42.0"
```

**Experimental** · Since 0.1.0

## `describe`

```midnite
fun describe(error : Error) : String
```

Format a syntax error as `line:column: message`.

**Example**

```midnite
Json.parse("{}\n[]") |> Result.map_error(Json.describe) ==
  Err("2:1: unexpected input after the JSON value")
```

**Experimental** · Since 0.1.0

## `float`

```midnite
fun float(n : Float) : Option<Value>
```

Make a JSON number from a finite `Float`, or return `None`.

`Float.to_string` gives the shortest round-trip spelling, including
the sign of zero. JSON has no infinities or `NaN`.

**Example**

```midnite
Json.float(0.1f64) |> Option.map(Json.to_string) == Some("0.1")
Json.float(-0f64) |> Option.map(Json.to_string) == Some("-0.0")
Json.float(Float.infinity) == None
```

**Experimental** · Since 0.1.0

## `int`

```midnite
fun int(n : Int) : Value
```

Make a JSON number from an `Int` without losing precision.

**Example**

```midnite
Json.parse("-42") == Ok(Json.int(-42))
Json.to_string(Json.int(9007199254740993)) == "9007199254740993"
```

**Experimental** · Since 0.1.0

## `parse`

```midnite
fun parse(text : String) : Result<Value, Error>
```

Read exactly one JSON value, allowing surrounding white space.

Only space, tab, CR and LF count as white space. A surrogate escape
must be part of a pair representing one Unicode character. Arrays and
objects can nest up to 256 levels deep in total.

**Example**

```midnite
Json.parse(" [true, null] ") == Ok(Json.Array([Json.Boolean(True), Json.Null]))
Json.parse("\"\\uD83D\\uDE00\"") == Ok(Json.Text("😀"))
Json.parse("01") |> Result.map_error(Json.describe) ==
  Err("1:2: a number cannot have a leading zero")
```

**Experimental** · Since 0.1.0

## `pretty`

```midnite
fun pretty(value : Value, ~indent : Int) : String
```

Write multiline JSON with `indent` spaces per level.

Empty arrays and objects stay on one line. A zero or negative `indent`
keeps the line breaks but adds no indentation. There's no final newline.

**Example**

```midnite
Json.pretty(Json.Array([Json.int(42), Json.Object([])]), ~indent = 2) == "[\n  42,\n  {}\n]"
```

**Experimental** · Since 0.1.0

## `spelling`

```midnite
fun spelling(numeral : Numeral) : String
```

The number as written, including its sign, trailing zeros and exponent.

**Example**

```midnite
(match Json.parse("-0.50e+2") with
 | Ok(Json.Number(n)) -> Some(Json.spelling(n))
 | _ -> None
 end) == Some("-0.50e+2")
```

**Experimental** · Since 0.1.0

## `to_string`

```midnite
fun to_string(value : Value) : String
```

Write compact JSON without a final newline.

Like `Json.pretty`, this escapes strings afresh but preserves the
original spelling of numbers, object member order and repeated names.

**Example**

```midnite
Json.parse("{\"a\": -0, \"a\": [1.00, 1E+400]}") |> Result.map(Json.to_string) ==
  Ok("{\"a\":-0,\"a\":[1.00,1E+400]}")
Json.to_string(Json.Text("a\nb")) == "\"a\\nb\""
```

**Experimental** · Since 0.1.0
