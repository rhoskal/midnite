# Json.Decode

Read JSON into application types with ordinary functions.

Write `import Json.Decode as Decode`. A reader is a pure function from
`Json.Value` to `Result<a, Decode.Error>`. Pass it to `Decode.parse` for
text or call it directly on a value you already have.

`Decode.parse` builds the whole tree before calling any reader. Readers
can check fields in any order and stop at the first failure with `<-`.

**16 experimental** · Since 0.1.0

- `Error`: A JSON syntax error or a value that didn't match the reader's expectations.
- `Fields`: The members of one JSON object, ready for field lookups.
- `array`: Read an array in order, stopping at the first failing element.
- `bool`: Read only `true` or `false`, not strings or numeric flags.
- `dec`: Read a JSON number that fits exactly in a `Dec`.
- `defaulted`: Read `key` if present, using `fallback` only when the key is absent.
- `describe`: Show where decoding failed and why.
- `expected`: Report what a custom reader expected to find.
- `fields`: Check once that a value is an object before reading its fields.
- `float`: Read a JSON number as the nearest `Float`.
- `int`: Read a JSON integer in the signed 64-bit range.
- `nullable`: Read `null` as `None` and pass any other value to `read`.
- `optional`: Read `key` if present, or return `Ok(None)` if absent.
- `parse`: Parse the document and apply `read` to the top-level value.
- `required`: Require exactly one occurrence of `key` and read its value.
- `text`: Read a string without trimming it or interpreting its contents.

## `Error`

```midnite
type Error =
  | Syntax(Json.Error)
  | Missing
  | Repeated
  | Expected(String)
  | Field(String, Error)
  | Element(Int, Error)
# derives Eq
```

A JSON syntax error or a value that didn't match the reader's expectations.

`Syntax` carries a source location. A reader error says what was
missing, repeated or expected. Each enclosing field or array adds
its key or zero-based index as the error comes back up.

**Example**

```midnite
Json.Decode.parse("null", Json.Decode.text) == Err(Json.Decode.Expected("a string"))
Json.Decode.parse("[", Json.Decode.text) ==
  Err(Json.Decode.Syntax(Json.Error(line = 1, column = 2, message = "expected a JSON value")))
```

**Experimental** · Since 0.1.0

## `Fields`

```midnite
type Fields
implement Eq for Fields
```

The members of one JSON object, ready for field lookups.

Only requested keys are checked for duplicates. Each lookup can walk
all the members. As with `Json.Object`, both order and repetition count
for equality.

**Example**

```midnite
(let
   Ok(user) <- Json.Decode.fields(Json.Object([Pair("name", Json.Text("Sam"))]))
   Ok(name) <- Json.Decode.required(user, Json.Decode.text, ~key = "name")
   Ok(age) <- Json.Decode.optional(user, Json.Decode.int, ~key = "age")
 in Ok(Pair(name, age))) == Ok(Pair("Sam", None))
```

**Experimental** · Since 0.1.0

## `array`

```midnite
fun array(value : Json.Value, read : (Json.Value) -> Result<a, Error>) : Result<List<a>, Error>
```

Read an array in order, stopping at the first failing element.

`Element` records the zero-based index and the error from `read`.

**Example**

```midnite
(let fun names(value) = Json.Decode.array(value, Json.Decode.text) in
   Json.Decode.parse("[\"Sam\",0]", names) |> Result.map_error(Json.Decode.describe)) ==
  Err("$[1]: expected a string")
```

**Experimental** · Since 0.1.0

## `bool`

```midnite
fun bool(value : Json.Value) : Result<Bool, Error>
```

Read only `true` or `false`, not strings or numeric flags.

**Example**

```midnite
Json.Decode.parse("false", Json.Decode.bool) == Ok(False)
Json.Decode.parse("1", Json.Decode.bool) == Json.Decode.expected("a boolean")
```

**Experimental** · Since 0.1.0

## `dec`

```midnite
fun dec(value : Json.Value) : Result<Dec, Error>
```

Read a JSON number that fits exactly in a `Dec`.

Exponents are allowed. Strings, out-of-range numbers and values that
would require rounding all fail.

**Example**

```midnite
Json.Decode.parse("75e2", Json.Decode.dec) == Ok(Int.to_dec(7500))
Json.Decode.parse("1e-19", Json.Decode.dec) == Json.Decode.expected("an exact Dec")
```

**Experimental** · Since 0.1.0

## `defaulted`

```midnite
fun defaulted(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String, ~fallback : a) : Result<a, Error>
```

Read `key` if present, using `fallback` only when the key is absent.

A present `null` goes to `read`. Repeated keys and invalid values
are errors, not reasons to use the fallback.

**Example**

```midnite
(let Ok(settings) <- Json.Decode.fields(Json.Object([])) in
   Json.Decode.defaulted(settings, Json.Decode.int, ~key = "port", ~fallback = 8080)) ==
  Ok(8080)
```

**Experimental** · Since 0.1.0

## `describe`

```midnite
fun describe(problem : Error) : String
```

Show where decoding failed and why.

Syntax errors give a line and column. Reader errors give a path from
`$`, quoting keys that could look like paths.

**Example**

```midnite
Json.Decode.describe(Json.Decode.Field("a.b", Json.Decode.Missing)) ==
  "$[\"a.b\"]: missing required field"
```

**Experimental** · Since 0.1.0

## `expected`

```midnite
fun expected(what : String) : Result<a, Error>
```

Report what a custom reader expected to find.

Give the words after "expected". The enclosing readers supply the path.

**Example**

```midnite
(let
   fun port(value) =
     let Ok(n) <- Json.Decode.int(value) in
     if 1 <= n and n <= 65535 then Ok(n) else Json.Decode.expected("a port number")
 in Json.Decode.parse("0", port)) == Err(Json.Decode.Expected("a port number"))
```

**Experimental** · Since 0.1.0

## `fields`

```midnite
fun fields(value : Json.Value) : Result<Fields, Error>
```

Check once that a value is an object before reading its fields.

On success, pass the `Fields` to `Json.Decode.required`,
`Json.Decode.optional` or `Json.Decode.defaulted`.

**Example**

```midnite
Json.Decode.fields(Json.Array([])) == Json.Decode.expected("an object")
```

**Experimental** · Since 0.1.0

## `float`

```midnite
fun float(value : Json.Value) : Result<Float, Error>
```

Read a JSON number as the nearest `Float`.

A tiny magnitude can round to signed zero. Overflow is an error.
To require an exact decimal value, use `Json.Decode.dec` instead.

**Example**

```midnite
Json.Decode.parse("0.1", Json.Decode.float) == Ok(0.1f64)
Json.Decode.parse("1e400", Json.Decode.float) == Json.Decode.expected("a finite Float")
```

**Experimental** · Since 0.1.0

## `int`

```midnite
fun int(value : Json.Value) : Result<Int, Error>
```

Read a JSON integer in the signed 64-bit range.

A decimal point, exponent or surrounding quotes cause an error,
even when the value is a whole number.

**Example**

```midnite
Json.Decode.parse("-9223372036854775808", Json.Decode.int) == Ok(-9223372036854775808)
Json.Decode.parse("9223372036854775807", Json.Decode.int) == Ok(9223372036854775807)
Json.Decode.parse("9223372036854775808", Json.Decode.int) == Json.Decode.expected("a signed 64-bit integer")
Json.Decode.parse("1.0", Json.Decode.int) == Json.Decode.expected("a signed 64-bit integer")
Json.Decode.parse("1e0", Json.Decode.int) == Json.Decode.expected("a signed 64-bit integer")
```

**Experimental** · Since 0.1.0

## `nullable`

```midnite
fun nullable(value : Json.Value, read : (Json.Value) -> Result<a, Error>) : Result<Option<a>, Error>
```

Read `null` as `None` and pass any other value to `read`.

If `read` returns `Ok(x)`, the result is `Ok(Some(x))`. To accept
a missing key as well, use this reader with `Json.Decode.optional`.

**Example**

```midnite
Json.Decode.nullable(Json.Null, Json.Decode.text) == Ok(None)
Json.Decode.nullable(Json.Text("Sam"), Json.Decode.text) == Ok(Some("Sam"))
```

**Experimental** · Since 0.1.0

## `optional`

```midnite
fun optional(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String) : Result<Option<a>, Error>
```

Read `key` if present, or return `Ok(None)` if absent.

A present `null` goes to `read`. Use `Json.Decode.nullable` to accept
it as `Some(None)`, distinct from an absent key. Repeated keys and
invalid values are errors.

**Example**

```midnite
(let Ok(user) <- Json.Decode.fields(Json.Object([Pair("name", Json.Null)])) in
   Json.Decode.optional(user, Json.Decode.text, ~key = "name")) ==
  Err(Json.Decode.Field("name", Json.Decode.Expected("a string")))
```

**Experimental** · Since 0.1.0

## `parse`

```midnite
fun parse(source : String, read : (Json.Value) -> Result<a, Error>) : Result<a, Error>
```

Parse the document and apply `read` to the top-level value.

`Json.parse` checks the whole document first. A syntax error anywhere
prevents `read` from running.

**Example**

```midnite
Json.Decode.parse("42", Json.Decode.int) == Ok(42)
Json.Decode.parse("\"42\"", Json.Decode.int) == Json.Decode.expected("a signed 64-bit integer")
```

**Experimental** · Since 0.1.0

## `required`

```midnite
fun required(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String) : Result<a, Error>
```

Require exactly one occurrence of `key` and read its value.

An absent key gives `Missing`. All three field readers reject a
repeated key before calling `read`, even if the first value is bad.
`Field` wraps the error with the key.

**Example**

```midnite
(let
   fun name(value) =
     let Ok(user) <- Json.Decode.fields(value) in
     Json.Decode.required(user, Json.Decode.text, ~key = "name")
 in Json.Decode.parse("{}", name)) == Err(Json.Decode.Field("name", Json.Decode.Missing))
```

**Experimental** · Since 0.1.0

## `text`

```midnite
fun text(value : Json.Value) : Result<String, Error>
```

Read a string without trimming it or interpreting its contents.

**Example**

```midnite
Json.Decode.text(Json.Text(" 42 ")) == Ok(" 42 ")
Json.Decode.text(Json.int(42)) == Json.Decode.expected("a string")
```

**Experimental** · Since 0.1.0
