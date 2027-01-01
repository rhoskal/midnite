# Order

Compare two values in the order used by `List.sort`, `Set` and `Map`.

Write `import Order` or `import Order exposing (Order(..))`. For
`Float`s this order puts all `NaN`s last, even though `<=` and `==`
are both false for two `NaN`s.

- `Comparable`: A type with one order.
- `compare`: Compare two values of the same type. An `Equal` result means they count as one key in a map or one element in a set.
- `Order`: The left value comes first, the two tie, or the right value comes first.
- `clamp`: Keep `x` between the inclusive bounds in `Order.compare` order. Return `None` if `low` comes after `high`. A `NaN` sorts after every number, so a finite upper bound replaces it.
- `max`: The later value in `Order.compare` order, keeping the left on a tie.
- `min`: The earlier value in `Order.compare` order, keeping the left on a tie. A number comes before `NaN`.

## `Comparable`

```midnite
constraint Comparable<a> =
  fun compare(left : a, right : a) : Order
end
```

A type with one order.

`Int`, `Dec`, `Float`, `Char` and `String` have built-in orders. For a type
`T`, write `implement Comparable for T = compare` in its own module
and give `compare` the type `(T, T) -> Order.Order`.

`Comparable` includes `Eq` and needs no import in a `where` clause.
For an opaque type, also write `implement Eq for T` to compare all
fields, or `implement Eq for T = equal?` to choose what counts. A tie
doesn't supply equality: two `NaN`s tie but aren't equal.

```
(let
   fun earlier(left : a, right : a) : a where a : Comparable =
     if left < right then
       left
     else
       right
 in earlier('z', 'a')) == 'a'
```

## `compare`

```midnite
fun compare(left : a, right : a) : Order where a : Comparable
```

Compare two values of the same type. An `Equal` result means they
count as one key in a map or one element in a set.

```
Order.compare("ab", "a") == Order.Greater
Order.compare(0.0f64 / 0, 0.0f64 / 0) == Order.Equal
Order.compare(1.0f64, 0.0f64 / 0) == Order.Less
```

## `Order`

```midnite
type Order =
  | Less
  | Equal
  | Greater
# derives Eq
```

The left value comes first, the two tie, or the right value comes first.

```
Order.compare(1, 2) == Order.Less
```

## `clamp`

```midnite
fun clamp(x : a, ~low : a, ~high : a) : Option<a> where a : Comparable
```

Keep `x` between the inclusive bounds in `Order.compare` order.
Return `None` if `low` comes after `high`. A `NaN` sorts after every
number, so a finite upper bound replaces it.

```
Order.clamp(12, ~low = 0, ~high = 10) == Some(10)
Order.clamp(0.5, ~low = 0, ~high = 1) == Some(0.5)
Order.clamp(5, ~low = 10, ~high = 0) == None
```

## `max`

```midnite
fun max(left : a, right : a) : a where a : Comparable
```

The later value in `Order.compare` order, keeping the left on a tie.

```
Order.max("a", "b") == "b"
Order.max(-0.5, -0.3) == -0.3
```

## `min`

```midnite
fun min(left : a, right : a) : a where a : Comparable
```

The earlier value in `Order.compare` order, keeping the left on a tie.
A number comes before `NaN`.

```
Order.min(3, 5) == 3
Order.min(Float.nan, 1f64) == 1f64
```
