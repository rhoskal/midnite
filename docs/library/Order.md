# Order

Compare two values in the order used by `List.sort`, `Set` and `Map`.

Write `import Order` or `import Order exposing (Order(..))`. For
`Float`s this order puts all `NaN`s last, even though `<=` and `==`
are both false for two `NaN`s.

- `Order`: The left value comes first, the two tie, or the right value comes first.
- `Comparable`: A type with one order.
- `compare`: Compare two values of the same type. An `Equal` result means they count as one key in a map or one element in a set.

## `Order`

```midnite
type Order =
  | Less
  | Equal
  | Greater
```

The left value comes first, the two tie, or the right value comes first.

```
Order.compare(1, ~other = 2) == Order.Less
```

## `Comparable`

```midnite
constraint Comparable<a> =
  fun compare(value : a, ~other : a) : Order
end
```

A type with one order.

`Int`, `Float`, `Char` and `String` have built-in orders. For a type
`T`, write `implement Comparable for T = compare` in its own module
and give `compare` the type `(T, T) -> Order.Order`.

`Comparable` includes `Eq` and needs no import in a `where` clause.

```
(let
   fun earlier(x : a, ~other : a) : a where a : Comparable =
     if x < other then
       x
     else
       other
 in earlier('z', ~other = 'a')) == 'a'
```

## `compare`

```midnite
fun compare(value : a, ~other : a) : Order where a : Comparable
```

Compare two values of the same type. An `Equal` result means they
count as one key in a map or one element in a set.

```
Order.compare("ab", ~other = "a") == Order.Greater
Order.compare(0.0 /. 0.0, ~other = 0.0 /. 0.0) == Order.Equal
Order.compare(1.0, ~other = 0.0 /. 0.0) == Order.Less
```
