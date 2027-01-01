# Option

A value that may be absent.

Use `Option` when absence needs no explanation, as with `List.first`
on an empty list. Use `Result` when callers need to know why.
Every file has `Option`, `Some` and `None` without an import.

**4 stable** · Since 0.1.0

- `Option`: `Some(value)` when a value is present, or `None` when it is absent.
- `and_then`: Chain a step that can itself return `None`.
- `map`: Apply `f` to the value inside `Some`, leaving `None` unchanged.
- `with_default`: The value inside `Some`, or `fallback` for `None`.

## `Option`

```midnite
type Option<a> =
  | Some(a)
  | None
# derives Eq where a : Eq
```

`Some(value)` when a value is present, or `None` when it is absent.

**Example**

```midnite
List.first([1, 2]) == Some(1)
List.at([1, 2], ~index = 5) == None
```

**Stable** · Since 0.1.0

## `and_then`

```midnite
fun and_then(option : Option<a>, f : (a) uses e -> Option<b>) uses e : Option<b>
```

Chain a step that can itself return `None`.

For `Some(value)`, return `f(value)` directly. For `None`, skip `f`.

**Example**

```midnite
Option.and_then(Some("42"), String.to_int) == Some(42)
Option.and_then(Some("x"), String.to_int) == None
Option.and_then(None, String.to_int) == None
```

**Stable** · Since 0.1.0

## `map`

```midnite
fun map(option : Option<a>, f : (a) uses e -> b) uses e : Option<b>
```

Apply `f` to the value inside `Some`, leaving `None` unchanged.

**Example**

```midnite
Option.map(Some(3), fn (n) -> n + 1) == Some(4)
Option.map(None, fn (n) -> n + 1) == None
```

**Stable** · Since 0.1.0

## `with_default`

```midnite
fun with_default(option : Option<a>, ~fallback : a) : a
```

The value inside `Some`, or `fallback` for `None`.

`fallback` is evaluated even for `Some`. Use `match` to compute a
default only when needed.

**Example**

```midnite
Option.with_default(Some(3), ~fallback = 0) == 3
Option.with_default(None, ~fallback = 0) == 0
```

**Stable** · Since 0.1.0
