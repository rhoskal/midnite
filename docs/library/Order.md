# Order

Compare two values in the order used by `List.sort`, `Set` and `Map`.

Write `import Order` or `import Order exposing (Order(..))`.

- `Comparable`: A type with one order.
- `compare`: Compare two values of the same type. An `Equal` result means they count as one key in a map or one element in a set.
- `Order`: The left value comes first, the two tie, or the right value comes first.

## `Comparable`

```midnite
constraint Comparable<a> =
  fun compare(left : a, right : a) : Order
end
```

A type with one order.

`Int`, `Char` and `String` have built-in orders. For a type
`T`, write `implement Comparable for T = compare` in its own module
and give `compare` the type `(T, T) -> Order.Order`.

`Comparable` includes `Eq` and needs no import in a `where` clause.
For an opaque type, also write `implement Eq for T` to compare all
fields, or `implement Eq for T = equal?` to choose what counts. The
comparison should give `Equal` exactly when `==` gives `True`.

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
Order.compare('a', 'a') == Order.Equal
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
