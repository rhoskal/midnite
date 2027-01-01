# Order

Compare two values in the order used by `List.sort`, `Set` and `Map`.

Write `import Order` or `import Order exposing (Order(..))`. For
`Float`s this order puts all `NaN`s last, even though `<=` and `==`
are both false for two `NaN`s.

**6 stable** · Since 0.1.0

- `Comparable`: A type with a single ordering for comparisons, sorting and keys.
- `compare`: Compare `left` with `right` in their type's order.
- `Order`: The result of a comparison: `Less`, `Equal` or `Greater`.
- `clamp`: Keep `x` between `low` and `high`, inclusive.
- `max`: The larger value, keeping `left` on a tie.
- `min`: The smaller value, keeping `left` on a tie.

## `Comparable`

```midnite
constraint Comparable<a> =
  fun compare(left : a, right : a) : Order
end
```

A type with a single ordering for comparisons, sorting and keys.

`Int`, `Dec`, `Float`, `Char` and `String` have built-in orders. For a type
`T`, write `implement Comparable for T = compare` in its own module
and give `compare` the type `(T, T) -> Order.Order`.

`Comparable` includes `Eq` and needs no import in a `where` clause.
For an opaque type, also write `implement Eq for T` to compare all
fields, or `implement Eq for T = equal?` to choose what counts. A tie
doesn't supply equality: two `NaN`s tie but aren't equal.

**Example**

```midnite
(let
   fun earlier(left : a, right : a) : a where a : Comparable =
     if left < right then
       left
     else
       right
 in earlier('z', 'a')) == 'a'
```

**Stable** · Since 0.1.0

## `compare`

```midnite
fun compare(left : a, right : a) : Order where a : Comparable
```

Compare `left` with `right` in their type's order.

An `Equal` result means they count as one key in a map or one
element in a set, even when `==` is false.

**Example**

```midnite
Order.compare("ab", "a") == Order.Greater
Order.compare(0.0f64 / 0, 0.0f64 / 0) == Order.Equal
Order.compare(1.0f64, 0.0f64 / 0) == Order.Less
```

**Stable** · Since 0.1.0

## `Order`

```midnite
type Order =
  | Less
  | Equal
  | Greater
# derives Eq
```

The result of a comparison: `Less`, `Equal` or `Greater`.

**Example**

```midnite
Order.compare(1, 2) == Order.Less
```

**Stable** · Since 0.1.0

## `clamp`

```midnite
fun clamp(x : a, ~low : a, ~high : a) : Option<a> where a : Comparable
```

Keep `x` between `low` and `high`, inclusive.

Return `None` if `low` comes after `high`. A `NaN` sorts after every
number, so a finite upper bound replaces it.

**Example**

```midnite
Order.clamp(12, ~low = 0, ~high = 10) == Some(10)
Order.clamp(0.5, ~low = 0, ~high = 1) == Some(0.5)
Order.clamp(5, ~low = 10, ~high = 0) == None
```

**Stable** · Since 0.1.0

## `max`

```midnite
fun max(left : a, right : a) : a where a : Comparable
```

The larger value, keeping `left` on a tie.

`Order.compare` puts `NaN` after every number.

**Example**

```midnite
Order.max("a", "b") == "b"
Order.max(-0.5, -0.3) == -0.3
```

**Stable** · Since 0.1.0

## `min`

```midnite
fun min(left : a, right : a) : a where a : Comparable
```

The smaller value, keeping `left` on a tie.

`Order.compare` puts every number before `NaN`.

**Example**

```midnite
Order.min(3, 5) == 3
Order.min(Float.nan, 1f64) == 1f64
```

**Stable** · Since 0.1.0
