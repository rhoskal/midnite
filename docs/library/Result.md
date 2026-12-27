# Result

What an operation that can fail gives back.

An `Ok` holds the value, and an `Err` holds why there is none. Every file
has `Result`, `Ok` and `Err` without an import.

- `Result`: What an operation that can fail gives back: `Ok` with its value, or `Err` with why there is none.
- `and_then`: What `f` makes of the value of an `Ok`, which is a `Result` already: a next step that can fail too. An `Err` stays as it is.
- `map`: What `f` makes of the value of an `Ok`. An `Err` stays as it is.
- `map_error`: What `f` makes of the error of an `Err`. An `Ok` stays as it is.
- `with_default`: The value of an `Ok`, or `fallback` for an `Err`.

## `Result`

```midnite
type Result<value, error> =
  | Ok(value)
  | Err(error)
# derives Eq where value : Eq, error : Eq
```

What an operation that can fail gives back: `Ok` with its value, or `Err`
with why there is none.

```
Ok(1) /= Err("lost")
```

## `and_then`

```midnite
fun and_then(result : Result<a, error>, f : (a) uses e -> Result<b, error>) uses e : Result<b, error>
```

What `f` makes of the value of an `Ok`, which is a `Result` already: a
next step that can fail too. An `Err` stays as it is.

```
Result.and_then(Ok(4), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Ok(4)
Result.and_then(Ok(0), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Err("low")
Result.and_then(Err("no"), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Err("no")
```

## `map`

```midnite
fun map(result : Result<a, error>, f : (a) uses e -> b) uses e : Result<b, error>
```

What `f` makes of the value of an `Ok`. An `Err` stays as it is.

```
List.map([Ok(1), Err("lost")], fn (it) -> Result.map(it, Int.to_string))
  == [Ok("1"), Err("lost")]
```

## `map_error`

```midnite
fun map_error(result : Result<value, a>, f : (a) uses e -> b) uses e : Result<value, b>
```

What `f` makes of the error of an `Err`. An `Ok` stays as it is.

```
List.map([Ok(1), Err(404)], fn (it) -> Result.map_error(it, Int.to_string))
  == [Ok(1), Err("404")]
```

## `with_default`

```midnite
fun with_default(result : Result<a, error>, ~fallback : a) : a
```

The value of an `Ok`, or `fallback` for an `Err`.

```
Result.with_default(Ok(1), ~fallback = 0) == 1
Result.with_default(Err("lost"), ~fallback = 0) == 0
```
