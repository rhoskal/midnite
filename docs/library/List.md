# List

Build, search, transform and combine lists.

Pass the list first, as in `List.map(numbers, double)` or
`List.take(numbers, ~count = 3)`. To build a list from a range, name
both ends: `List.range(~from = 1, ~through = 5)`. Traversing a longer
list doesn't require a deeper call stack.

A function applied to the elements is called once per visited element,
from first to last. `List.find` and `List.any?` stop at the first `True`,
`List.all?` at the first `False`, and `List.try_map` and `List.try_fold`
at the first `Err`.

**33 stable** · Since 0.1.0

- `Multiplicative`: A type whose values can be multiplied together.
- `product`: The product of the elements.
- `Summable`: A type whose values can be totalled.
- `sum`: The total of the elements.
- `all?`: Whether `f` returns `True` for every element.
- `any?`: Whether `f` returns `True` for at least one element.
- `at`: The element at zero-based `index`, or `None` if out of bounds.
- `contains?`: Whether the list contains `element`, using `==`.
- `drop`: Skip the first `count` elements and return the rest.
- `empty?`: Whether the list has no elements.
- `filter`: Keep the elements for which `f` returns `True`, in their original order.
- `filter_map`: Apply `f` and collect the values inside `Some`, skipping `None`.
- `find`: The first element for which `f` returns `True`, or `None` if none match.
- `first`: The first element, or `None` when the list is empty.
- `flatten`: Concatenate the lists in order.
- `fold`: Combine the elements from left to right, starting with `initial`.
- `join`: Join the strings with `separator` between adjacent elements.
- `last`: The last element, or `None` when the list is empty.
- `length`: The number of elements.
- `map`: Apply `f` to each element from first to last, keeping the results in order.
- `maximum`: The greatest element in `List.sort` order, or `None` for an empty list.
- `minimum`: The least element in `List.sort` order, or `None` for an empty list.
- `partition`: Split the list into elements that satisfy `f` and those that don't.
- `range`: Consecutive integers from `from` to `through`, inclusive.
- `reverse`: The same elements, from the last to the first.
- `sort`: Sort the elements in ascending order.
- `sort_by`: Sort the elements by the keys returned by `f`, in ascending order.
- `take`: Take up to `count` elements from the start of the list.
- `to_string`: Build a string from the characters in order.
- `try_fold`: Like `List.fold`, but stop at the first `Err` and return it unchanged.
- `try_map`: Apply `f` from first to last, stopping at the first `Err`.
- `unzip`: Split a list of pairs into two lists, preserving the order of each side.
- `zip`: Pair corresponding elements, stopping at the end of the shorter list.

## `Multiplicative`

```midnite
constraint Multiplicative<a> =
  fun product(list : List<a>) : a
end
implement Multiplicative for Int
implement Multiplicative for Dec
implement Multiplicative for Float
```

A type whose values can be multiplied together.

Implement this when a product has the same type as the elements and
there's a natural result for `[]`. It gives you `List.product`, not the
`*` operator, and doesn't require `List.Summable`.

A gain of 5%, a loss of 10% and a gain of 10% compound to a gain of 3.95%.

**Example**

```midnite
List.product([1.05, 0.90, 1.10]) == 1.0395
```

**Stable** · Since 0.1.0

## `product`

```midnite
fun product(list : List<a>) : a where a : Multiplicative
```

The product of the elements.

`Int`, `Dec` and `Float` start at one and multiply from left to right.
Each `Dec` multiplication rounds to 18 places. Every intermediate
`Int` or `Dec` must fit, even if a later element is zero.

**Example**

```midnite
List.product([2, 3, 4]) == 24
List.product([1.0 / 3, 3]) == 0.999999999999999999
List.product([]) == 1f64
```

**Stable** · Since 0.1.0

## `Summable`

```midnite
constraint Summable<a> =
  fun sum(list : List<a>) : a
end
implement Summable for Int
implement Summable for Dec
implement Summable for Float
```

A type whose values can be totalled.

Implement this for your own type when there's a natural total, including
a zero for `[]`. It gives you `List.sum`, not the `+` operator. If the
starting value depends on the caller, use `List.fold` instead.

**Example**

```midnite
(let
   fun totals(groups : List<List<a>>) : List<a> where a : List.Summable =
       List.map(groups, List.sum)
 in totals([[1.25, 2], [], [3.75]])) == [3.25, 0, 3.75]
```

**Stable** · Since 0.1.0

## `sum`

```midnite
fun sum(list : List<a>) : a where a : Summable
```

The total of the elements.

`Int`, `Dec` and `Float` start at zero and add from left to right.
Every intermediate `Int` or `Dec` must fit, even if the final total
would be in range. For overflow as a value, use `Checked.sum_int`
or `Checked.sum_dec`.

**Example**

```midnite
List.sum([2 ^ 53, 1]) > 2 ^ 53
List.sum([0.1, 0.2]) == 0.3
List.sum([]) == 0.0f64
```

**Stable** · Since 0.1.0

## `all?`

```midnite
fun all?(list : List<a>, f : (a) uses e -> Bool) uses e : Bool
```

Whether `f` returns `True` for every element.

Stop at the first `False`. An empty list gives `True`.

**Example**

```midnite
List.all?([1, 2, 3], fn (n) -> n > 0)
List.all?([], fn (n) -> n > 0)
```

**Stable** · Since 0.1.0

## `any?`

```midnite
fun any?(list : List<a>, f : (a) uses e -> Bool) uses e : Bool
```

Whether `f` returns `True` for at least one element.

Stop at the first match. An empty list gives `False`.

**Example**

```midnite
List.any?([1, 2, 3], fn (n) -> n > 2)
not List.any?([], fn (n) -> n > 2)
```

**Stable** · Since 0.1.0

## `at`

```midnite
fun at(list : List<a>, ~index : Int) : Option<a>
```

The element at zero-based `index`, or `None` if out of bounds.

**Example**

```midnite
List.at(["a", "b"], ~index = 1) == Some("b")
List.at(["a", "b"], ~index = 2) == None
List.at(["a", "b"], ~index = -1) == None
```

**Stable** · Since 0.1.0

## `contains?`

```midnite
fun contains?(list : List<a>, ~element : a) : Bool where a : Eq
```

Whether the list contains `element`, using `==`.

**Example**

```midnite
List.contains?([1, 2, 3], ~element = 2)
not List.contains?([1, 2, 3], ~element = 4)
```

**Stable** · Since 0.1.0

## `drop`

```midnite
fun drop(list : List<a>, ~count : Int) : List<a>
```

Skip the first `count` elements and return the rest.

A zero or negative `count` leaves the list unchanged. Skipping past
the end gives `[]`.

**Example**

```midnite
List.drop([1, 2, 3], ~count = 2) == [3]
List.drop([1, 2, 3], ~count = 5) == []
List.drop([1, 2, 3], ~count = 0) == [1, 2, 3]
```

**Stable** · Since 0.1.0

## `empty?`

```midnite
fun empty?(list : List<a>) : Bool
```

Whether the list has no elements.

**Example**

```midnite
List.empty?([])
not List.empty?([1])
```

**Stable** · Since 0.1.0

## `filter`

```midnite
fun filter(list : List<a>, f : (a) uses e -> Bool) uses e : List<a>
```

Keep the elements for which `f` returns `True`, in their original order.

**Example**

```midnite
List.filter([1, 2, 3, 4], fn (n) -> n mod 2 == 0) == [2, 4]
```

**Stable** · Since 0.1.0

## `filter_map`

```midnite
fun filter_map(list : List<a>, f : (a) uses e -> Option<b>) uses e : List<b>
```

Apply `f` and collect the values inside `Some`, skipping `None`.

**Example**

```midnite
List.filter_map(["3", "?", "-2"], String.to_int) == [3, -2]
List.filter_map(["?"], String.to_int) == []
```

**Stable** · Since 0.1.0

## `find`

```midnite
fun find(list : List<a>, f : (a) uses e -> Bool) uses e : Option<a>
```

The first element for which `f` returns `True`, or `None` if none match.

**Example**

```midnite
List.find([1, 2, 3], fn (n) -> n > 1) == Some(2)
List.find([1, 2, 3], fn (n) -> n > 3) == None
```

**Stable** · Since 0.1.0

## `first`

```midnite
fun first(list : List<a>) : Option<a>
```

The first element, or `None` when the list is empty.

**Example**

```midnite
List.first([1, 2, 3]) == Some(1)
Option.with_default(List.first([]), ~fallback = 0) == 0
```

**Stable** · Since 0.1.0

## `flatten`

```midnite
fun flatten(lists : List<List<a>>) : List<a>
```

Concatenate the lists in order.

**Example**

```midnite
List.flatten([[1, 2], [], [3]]) == [1, 2, 3]
```

**Stable** · Since 0.1.0

## `fold`

```midnite
fun fold(list : List<a>, f : (b, a) uses e -> b, ~initial : b) uses e : b
```

Combine the elements from left to right, starting with `initial`.

Call `f` with the accumulated value first and the next element second.
An empty list gives `initial` without calling `f`.

**Example**

```midnite
List.fold([1, 2, 3], fn (sum, n) -> sum + n, ~initial = 0) == 6
List.fold(["a", "b"], fn (all, s) -> all <> s, ~initial = ">") == ">ab"
List.fold([], fn (sum, n) -> sum + n, ~initial = 0) == 0
```

**Stable** · Since 0.1.0

## `join`

```midnite
fun join(list : List<String>, ~separator : String) : String
```

Join the strings with `separator` between adjacent elements.

**Example**

```midnite
List.join(["a", "b", "c"], ~separator = ", ") == "a, b, c"
List.join([], ~separator = ", ") == ""
```

**Stable** · Since 0.1.0

## `last`

```midnite
fun last(list : List<a>) : Option<a>
```

The last element, or `None` when the list is empty.

**Example**

```midnite
List.last([1, 2, 3]) == Some(3)
Option.with_default(List.last([]), ~fallback = 0) == 0
```

**Stable** · Since 0.1.0

## `length`

```midnite
fun length(list : List<a>) : Int
```

The number of elements.

**Example**

```midnite
List.length([1, 2, 3]) == 3
List.length([]) == 0
```

**Stable** · Since 0.1.0

## `map`

```midnite
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
```

Apply `f` to each element from first to last, keeping the results in order.

**Example**

```midnite
List.map([1, 2, 3], fn (n) -> n * 2) == [2, 4, 6]
List.map([1, 2], Int.to_string) == ["1", "2"]
```

**Stable** · Since 0.1.0

## `maximum`

```midnite
fun maximum(list : List<a>) : Option<a> where a : Comparable
```

The greatest element in `List.sort` order, or `None` for an empty list.

Keep the first element on a tie. `NaN` comes after every other `Float`.

**Example**

```midnite
List.maximum([3, 7, 5]) == Some(7)
List.maximum(List.range(~from = 1, ~through = 0)) == None
```

**Stable** · Since 0.1.0

## `minimum`

```midnite
fun minimum(list : List<a>) : Option<a> where a : Comparable
```

The least element in `List.sort` order, or `None` for an empty list.

Make one pass without sorting. Keep the first element on a tie.

**Example**

```midnite
List.minimum([0.5, -1.25, 2]) == Some(-1.25)
List.minimum(["red", "blue"]) == Some("blue")
```

**Stable** · Since 0.1.0

## `partition`

```midnite
fun partition(list : List<a>, f : (a) uses e -> Bool) uses e : Pair<List<a>, List<a>>
```

Split the list into elements that satisfy `f` and those that don't.

The first list holds the matches. Both lists preserve input order.

**Example**

```midnite
List.partition([1, 2, 3, 4], fn (n) -> n mod 2 == 0) == Pair([2, 4], [1, 3])
```

**Stable** · Since 0.1.0

## `range`

```midnite
fun range(~from : Int, ~through : Int) : List<Int>
```

Consecutive integers from `from` to `through`, inclusive.

If `from` is greater than `through`, the list is empty.

**Example**

```midnite
List.range(~from = 1, ~through = 4) == [1, 2, 3, 4]
List.range(~from = 4, ~through = 1) == []
```

**Stable** · Since 0.1.0

## `reverse`

```midnite
fun reverse(list : List<a>) : List<a>
```

The same elements, from the last to the first.

**Example**

```midnite
List.reverse([1, 2, 3]) == [3, 2, 1]
```

**Stable** · Since 0.1.0

## `sort`

```midnite
fun sort(list : List<a>) : List<a> where a : Comparable
```

Sort the elements in ascending order.

Elements that tie under `Order.compare` keep their original order.
For `Float`s, any `NaN`s come last.

**Example**

```midnite
List.sort([3, 1, 2, 1]) == [1, 1, 2, 3]
List.sort(["😀", "a", "\u{FFFF}"]) == ["a", "\u{FFFF}", "😀"]
```

**Stable** · Since 0.1.0

## `sort_by`

```midnite
fun sort_by(list : List<a>, f : (a) uses e -> key) uses e : List<a> where key : Comparable
```

Sort the elements by the keys returned by `f`, in ascending order.

Call `f` once per element, from first to last. Keep the original order
among keys that tie, and put any `NaN` keys last.

**Example**

```midnite
List.sort_by(["bee", "a", "ant"], String.length) == ["a", "bee", "ant"]
```

**Stable** · Since 0.1.0

## `take`

```midnite
fun take(list : List<a>, ~count : Int) : List<a>
```

Take up to `count` elements from the start of the list.

A zero or negative `count` gives `[]`.

**Example**

```midnite
List.take([1, 2, 3], ~count = 2) == [1, 2]
List.take([1, 2, 3], ~count = 5) == [1, 2, 3]
List.take([1, 2, 3], ~count = 0) == []
List.take([1, 2, 3], ~count = -1) == []
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(chars : List<Char>) : String
```

Build a string from the characters in order.

**Example**

```midnite
List.to_string(['h', 'i']) == "hi"
List.to_string([]) == ""
```

**Stable** · Since 0.1.0

## `try_fold`

```midnite
fun try_fold(list : List<a>, f : (b, a) uses e -> Result<b, error>, ~initial : b) uses e : Result<b, error>
```

Like `List.fold`, but stop at the first `Err` and return it unchanged.

Call `f` with the accumulated value first and the next element second.
Each `Ok` supplies the new value. Return `Ok` with the final value,
or `Ok(initial)` for an empty list.

**Example**

```midnite
List.try_fold([2, 3, 4], Checked.multiply_int, ~initial = 1) == Ok(24)
List.try_fold([9223372036854775807, 2, 0], Checked.multiply_int, ~initial = 1)
  == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `try_map`

```midnite
fun try_map(list : List<a>, f : (a) uses e -> Result<b, error>) uses e : Result<List<b>, error>
```

Apply `f` from first to last, stopping at the first `Err`.

Return that error unchanged, or `Ok` with the values in input order.
An empty list gives `Ok([])`. To keep a `Result` for every element,
use `List.map`.

**Example**

```midnite
List.try_map([4, 3], fn (n) -> Checked.divide_int(12, n)) == Ok([3, 4])
List.try_map([4, 0, 3], fn (n) -> Checked.divide_int(12, n))
  == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `unzip`

```midnite
fun unzip(pairs : List<Pair<a, b>>) : Pair<List<a>, List<b>>
```

Split a list of pairs into two lists, preserving the order of each side.

**Example**

```midnite
List.unzip([Pair(1, "a"), Pair(2, "b")]) == Pair([1, 2], ["a", "b"])
```

**Stable** · Since 0.1.0

## `zip`

```midnite
fun zip(left : List<a>, right : List<b>) : List<Pair<a, b>>
```

Pair corresponding elements, stopping at the end of the shorter list.

**Example**

```midnite
List.zip([1, 2, 3], ["a", "b"]) == [Pair(1, "a"), Pair(2, "b")]
```

**Stable** · Since 0.1.0
