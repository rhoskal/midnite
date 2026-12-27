# Option

A value that may not be there.

A function that has one way to have no answer gives back an `Option`, as
`List.first` does for a list that is empty. Every file has `Option`,
`Some` and `None` without an import.

- `Option`: A value that may not be there: `Some` with the value, or `None`.
- `and_then`: What `f` makes of the value that is there, which is an `Option` already: a next step that may have no answer either. `None` stays `None`.
- `map`: What `f` makes of the value that is there. `None` stays `None`.
- `with_default`: The value that is there, or `fallback` when there is none.

## `Option`

```midnite
type Option<a> =
  | Some(a)
  | None
# derives Eq where a : Eq
```

A value that may not be there: `Some` with the value, or `None`.

```
List.first([1, 2]) == Some(1)
List.at([1, 2], ~index = 5) == None
```

## `and_then`

```midnite
fun and_then(option : Option<a>, f : (a) uses e -> Option<b>) uses e : Option<b>
```

What `f` makes of the value that is there, which is an `Option` already: a
next step that may have no answer either. `None` stays `None`.

```
Option.and_then(Some("42"), String.to_int) == Some(42)
Option.and_then(Some("x"), String.to_int) == None
Option.and_then(None, String.to_int) == None
```

## `map`

```midnite
fun map(option : Option<a>, f : (a) uses e -> b) uses e : Option<b>
```

What `f` makes of the value that is there. `None` stays `None`.

```
Option.map(Some(3), fn (n) -> n + 1) == Some(4)
Option.map(None, fn (n) -> n + 1) == None
```

## `with_default`

```midnite
fun with_default(option : Option<a>, ~fallback : a) : a
```

The value that is there, or `fallback` when there is none.

```
Option.with_default(Some(3), ~fallback = 0) == 3
Option.with_default(None, ~fallback = 0) == 0
```
