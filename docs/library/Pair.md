# Pair

Two values together.

Use a `Pair` to return two values from a function, as `List.partition`
does. For more values, prefer a type with named fields. Every file has
`Pair` without an import.

**3 stable** · Since 0.1.0

- `Pair`: An ordered pair of values, which may have different types.
- `first`: The first value in `pair`.
- `second`: The second value in `pair`.

## `Pair`

```midnite
type Pair<a, b> = Pair(a, b)
# derives Eq where a : Eq, b : Eq
```

An ordered pair of values, which may have different types.

**Example**

```midnite
Pair(1, "one") /= Pair(2, "two")
List.partition([1, 2, 3], fn (n) -> n > 1) == Pair([2, 3], [1])
```

**Stable** · Since 0.1.0

## `first`

```midnite
fun first(pair : Pair<a, b>) : a
```

The first value in `pair`.

**Example**

```midnite
Pair.first(Pair(1, "one")) == 1
```

**Stable** · Since 0.1.0

## `second`

```midnite
fun second(pair : Pair<a, b>) : b
```

The second value in `pair`.

**Example**

```midnite
Pair.second(Pair(1, "one")) == "one"
```

**Stable** · Since 0.1.0
