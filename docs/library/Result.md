# Result

The outcome of an operation that can fail.

Use `Result` when callers need to know why an operation failed.
If absence alone is enough, use `Option`. Every file has `Result`,
`Ok` and `Err` without an import.

**5 stable** · Since 0.1.0

- `Result`: `Ok(value)` on success, or `Err(error)` on failure.
- `and_then`: Chain a step that can itself fail.
- `map`: Apply `f` to the value inside `Ok`, leaving `Err` unchanged.
- `map_error`: Apply `f` to the error inside `Err`, leaving `Ok` unchanged.
- `with_default`: The value inside `Ok`, or `fallback` for `Err`.

## `Result`

```midnite
type Result<value, error> =
  | Ok(value)
  | Err(error)
# derives Eq where value : Eq, error : Eq
```

`Ok(value)` on success, or `Err(error)` on failure.

**Example**

```midnite
Ok(1) /= Err("lost")
```

**Stable** · Since 0.1.0

## `and_then`

```midnite
fun and_then(result : Result<a, error>, f : (a) uses e -> Result<b, error>) uses e : Result<b, error>
```

Chain a step that can itself fail.

For `Ok(value)`, return `f(value)` directly. For `Err`, skip `f` and
return the original error.

**Example**

```midnite
Result.and_then(Ok(4), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Ok(4)
Result.and_then(Ok(0), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Err("low")
Result.and_then(Err("no"), fn (n) -> if n > 0 then Ok(n) else Err("low"))
  == Err("no")
```

**Stable** · Since 0.1.0

## `map`

```midnite
fun map(result : Result<a, error>, f : (a) uses e -> b) uses e : Result<b, error>
```

Apply `f` to the value inside `Ok`, leaving `Err` unchanged.

**Example**

```midnite
List.map([Ok(1), Err("lost")], fn (it) -> Result.map(it, Int.to_string))
  == [Ok("1"), Err("lost")]
```

**Stable** · Since 0.1.0

## `map_error`

```midnite
fun map_error(result : Result<value, a>, f : (a) uses e -> b) uses e : Result<value, b>
```

Apply `f` to the error inside `Err`, leaving `Ok` unchanged.

**Example**

```midnite
List.map([Ok(1), Err(404)], fn (it) -> Result.map_error(it, Int.to_string))
  == [Ok(1), Err("404")]
```

**Stable** · Since 0.1.0

## `with_default`

```midnite
fun with_default(result : Result<a, error>, ~fallback : a) : a
```

The value inside `Ok`, or `fallback` for `Err`.

`fallback` is evaluated even for `Ok`. Use `match` to compute a
default only on failure or to inspect the error.

**Example**

```midnite
Result.with_default(Ok(1), ~fallback = 0) == 1
Result.with_default(Err("lost"), ~fallback = 0) == 0
```

**Stable** · Since 0.1.0
