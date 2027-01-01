# Json.Decode

Read JSON into application types with ordinary functions (experimental).

Write `import Json.Decode as Decode`. A reader is a pure function from
`Json.Value` to `Result<a, Decode.Error>`. Pass it to `Decode.parse` for
text or call it directly on a value you already have.

This API may change. It builds the whole `Json` tree before calling any
reader. Readers can check fields in any order and stop at the first
failure with `<-`.

- `Error`: A syntax failure carries a source location. A reader failure says what was missing, repeated or expected. Each enclosing field or array adds its key or zero-based index as the error comes back up.
- `Fields`: The members of one object. Only requested keys are checked for duplicates. Each lookup can walk all the members. As with `Json.Object`, both order and repetition count for equality.
- `array`: Read an array in order. Stop at the first failing element.
- `bool`: Read only `true` or `false`, not strings or numeric flags.
- `defaulted`: Use `fallback` only when the key is absent, never when reading failed.
- `describe`: Show a source position for a syntax error or a path from `$` for a reader error. Quote keys that could look like paths.
- `expected`: Fail a custom reader. Give the words after "expected". The enclosing readers supply the path.
- `fields`: Check once that a value is an object before reading its fields.
- `float`: Read a JSON number as the nearest `Float`, with ties to even. A very small magnitude may round to signed zero. Overflow is an error.
- `int`: Read an integer exactly. Don't round or accept fractions, exponents or strings, even when they denote whole numbers.
- `nullable`: Read `null` as `None` and pass any other value to `read`.
- `optional`: Only an absent key gives `None`. A present `null` goes to `read`. Pass a reader that uses `nullable` to accept both absence and `null`.
- `parse`: Check the whole document with `Json.parse`. Only then call `read` on the top-level value. A syntax error anywhere takes precedence.
- `rational`: Read a JSON number exactly, including its fraction and exponent. As in `String.to_rational`, a nonzero number's exponent must be in the range -10,000 through 10,000. Strings aren't numbers.
- `required`: Read exactly one occurrence of `key`. All three field readers reject a repeated key before calling `read`, even if the first value is bad.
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

A syntax failure carries a source location. A reader failure says what
was missing, repeated or expected. Each enclosing field or array adds
its key or zero-based index as the error comes back up.

```
Json.Decode.parse("null", Json.Decode.text) == Err(Json.Decode.Expected("a string"))
Json.Decode.parse("[", Json.Decode.text) ==
  Err(Json.Decode.Syntax(Json.Error(line = 1, column = 2, message = "expected a JSON value")))
```

## `Fields`

```midnite
type Fields
implement Eq for Fields
```

The members of one object. Only requested keys are checked for
duplicates. Each lookup can walk all the members. As with `Json.Object`,
both order and repetition count for equality.

```
(let
   Ok(user) <- Json.Decode.fields(Json.Object([Pair("name", Json.Text("Sam"))]))
   Ok(name) <- Json.Decode.required(user, Json.Decode.text, ~key = "name")
   Ok(age) <- Json.Decode.optional(user, Json.Decode.int, ~key = "age")
 in Ok(Pair(name, age))) == Ok(Pair("Sam", None))
```

## `array`

```midnite
fun array(value : Json.Value, read : (Json.Value) -> Result<a, Error>) : Result<List<a>, Error>
```

Read an array in order. Stop at the first failing element.

```
(let fun names(value) = Json.Decode.array(value, Json.Decode.text) in
   Json.Decode.parse("[\"Sam\",0]", names) |> Result.map_error(Json.Decode.describe)) ==
  Err("$[1]: expected a string")
```

## `bool`

```midnite
fun bool(value : Json.Value) : Result<Bool, Error>
```

Read only `true` or `false`, not strings or numeric flags.

```
Json.Decode.parse("false", Json.Decode.bool) == Ok(False)
Json.Decode.parse("1", Json.Decode.bool) == Json.Decode.expected("a boolean")
```

## `defaulted`

```midnite
fun defaulted(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String, ~fallback : a) : Result<a, Error>
```

Use `fallback` only when the key is absent, never when reading failed.

```
(let Ok(settings) <- Json.Decode.fields(Json.Object([])) in
   Json.Decode.defaulted(settings, Json.Decode.int, ~key = "port", ~fallback = 8080)) ==
  Ok(8080)
```

## `describe`

```midnite
fun describe(problem : Error) : String
```

Show a source position for a syntax error or a path from `$` for a
reader error. Quote keys that could look like paths.

```
Json.Decode.describe(Json.Decode.Field("a.b", Json.Decode.Missing)) ==
  "$[\"a.b\"]: missing required field"
```

## `expected`

```midnite
fun expected(what : String) : Result<a, Error>
```

Fail a custom reader. Give the words after "expected". The enclosing
readers supply the path.

```
(let
   fun port(value) =
     let Ok(n) <- Json.Decode.int(value) in
     if 1 <= n and n <= 65535 then Ok(n) else Json.Decode.expected("a port number")
 in Json.Decode.parse("0", port)) == Err(Json.Decode.Expected("a port number"))
```

## `fields`

```midnite
fun fields(value : Json.Value) : Result<Fields, Error>
```

Check once that a value is an object before reading its fields.

```
Json.Decode.fields(Json.Array([])) == Json.Decode.expected("an object")
```

## `float`

```midnite
fun float(value : Json.Value) : Result<Float, Error>
```

Read a JSON number as the nearest `Float`, with ties to even. A very
small magnitude may round to signed zero. Overflow is an error.

```
Json.Decode.parse("0.1", Json.Decode.float) == Ok(0.1)
Json.Decode.parse("1e400", Json.Decode.float) ==
  Json.Decode.expected("a number in the range of a Float")
```

## `int`

```midnite
fun int(value : Json.Value) : Result<Int, Error>
```

Read an integer exactly. Don't round or accept fractions,
exponents or strings, even when they denote whole numbers.

```
Json.Decode.parse("-9223372036854775809", Json.Decode.int) == Ok(-9223372036854775809)
Json.Decode.parse("18446744073709551616", Json.Decode.int) == Ok(2 ^ 64)
Json.Decode.parse("1.0", Json.Decode.int) == Json.Decode.expected("an integer")
Json.Decode.parse("1e0", Json.Decode.int) == Json.Decode.expected("an integer")
```

## `nullable`

```midnite
fun nullable(value : Json.Value, read : (Json.Value) -> Result<a, Error>) : Result<Option<a>, Error>
```

Read `null` as `None` and pass any other value to `read`.

```
Json.Decode.nullable(Json.Null, Json.Decode.text) == Ok(None)
Json.Decode.nullable(Json.Text("Sam"), Json.Decode.text) == Ok(Some("Sam"))
```

## `optional`

```midnite
fun optional(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String) : Result<Option<a>, Error>
```

Only an absent key gives `None`. A present `null` goes to `read`.
Pass a reader that uses `nullable` to accept both absence and `null`.

```
(let Ok(user) <- Json.Decode.fields(Json.Object([Pair("name", Json.Null)])) in
   Json.Decode.optional(user, Json.Decode.text, ~key = "name")) ==
  Err(Json.Decode.Field("name", Json.Decode.Expected("a string")))
```

## `parse`

```midnite
fun parse(source : String, read : (Json.Value) -> Result<a, Error>) : Result<a, Error>
```

Check the whole document with `Json.parse`. Only then call `read` on
the top-level value. A syntax error anywhere takes precedence.

```
Json.Decode.parse("42", Json.Decode.int) == Ok(42)
Json.Decode.parse("\"42\"", Json.Decode.int) == Json.Decode.expected("an integer")
```

## `rational`

```midnite
fun rational(value : Json.Value) : Result<Rational, Error>
```

Read a JSON number exactly, including its fraction and exponent.
As in `String.to_rational`, a nonzero number's exponent must be in
the range -10,000 through 10,000. Strings aren't numbers.

```
Json.Decode.parse("9007199254740993.01", Json.Decode.rational) == Ok(9007199254740993.01)
Json.Decode.parse("1.25e-1", Json.Decode.rational) == Ok(1 / 8)
Json.Decode.parse("\"0.5\"", Json.Decode.rational) == Json.Decode.expected("a number")
```

## `required`

```midnite
fun required(object : Fields, read : (Json.Value) -> Result<a, Error>, ~key : String) : Result<a, Error>
```

Read exactly one occurrence of `key`. All three field readers reject
a repeated key before calling `read`, even if the first value is bad.

```
(let
   fun name(value) =
     let Ok(user) <- Json.Decode.fields(value) in
     Json.Decode.required(user, Json.Decode.text, ~key = "name")
 in Json.Decode.parse("{}", name)) == Err(Json.Decode.Field("name", Json.Decode.Missing))
```

## `text`

```midnite
fun text(value : Json.Value) : Result<String, Error>
```

Read a string without trimming it or interpreting its contents.

```
Json.Decode.text(Json.Text(" 42 ")) == Ok(" 42 ")
Json.Decode.text(Json.int(42)) == Json.Decode.expected("a string")
```
