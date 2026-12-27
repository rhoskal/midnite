# Pair

Two values together.

A `Pair` is for a function that has two things to give back, as
`List.partition` has. More than two belong in a type that names each of
them. Every file has `Pair` without an import.

- `Pair`: Two values, side by side.
- `first`: The first of the two.
- `second`: The second of the two.

## `Pair`

```midnite
type Pair<a, b> = Pair(a, b)
# derives Eq where a : Eq, b : Eq
```

Two values, side by side.

```
Pair(1, "one") /= Pair(2, "two")
List.partition([1, 2, 3], fn (n) -> n > 1) == Pair([2, 3], [1])
```

## `first`

```midnite
fun first(pair : Pair<a, b>) : a
```

The first of the two.

```
Pair.first(Pair(1, "one")) == 1
```

## `second`

```midnite
fun second(pair : Pair<a, b>) : b
```

The second of the two.

```
Pair.second(Pair(1, "one")) == "one"
```
