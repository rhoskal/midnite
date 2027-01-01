# List

Lists: what is in one, and the lists that are made of one.

Pass the list first, as in `List.map(numbers, double)` or
`List.take(numbers, ~count = 3)`. To build a list from a range, name
both ends: `List.range(~from = 1, ~through = 5)`. No function here is
bounded by the stack, so each can work on a list of any length.

A function applied to the elements is called once per visited element,
from first to last. `List.find` and `List.any?` stop at the first `True`,
`List.all?` at the first `False`, and `List.try_map` at the first `Err`.

- `Multiplicative`: A type whose values can be multiplied together. `Int`, `Dec` and `Float` each start with their own one and multiply from left to right.
- `product`: The product of the elements. Every intermediate `Int` or `Dec` must fit, even if a later element is zero. Round each `Dec` multiplication.
- `Summable`: A type whose values can be totalled. `Int`, `Dec` and `Float` each start with their own zero and add from left to right.
- `sum`: The total of the elements. Every intermediate `Int` or `Dec` must fit, even if the final total would be in range. For overflow as a value, use `Checked.sum_int` or `Checked.sum_dec`.
- `all?`: Whether `f` is `True` for every element of the list.
- `any?`: Whether `f` is `True` for an element of the list.
- `at`: The element at a position, counted from 0, or `None` when the list has no such position.
- `contains?`: Whether an element of the list is equal to `element`.
- `drop`: The list without its first `count` elements, or the empty list when it has no more.
- `empty?`: Whether the list has no elements.
- `filter`: The elements that `f` is `True` for, in the same order.
- `filter_map`: The values inside the `Some`s that `f` gives back, in order. Skip each `None`.
- `find`: The first element that `f` is `True` for, or `None` when there is none.
- `first`: The first element, or `None` when the list is empty.
- `flatten`: The elements of every list, as one list.
- `fold`: One value made of the whole list. `f` takes the value so far and an element, and gives the next value: it starts with `initial` and the first element, and goes on to the last.
- `join`: The `String`s of a list as one `String`, with `separator` between each two.
- `last`: The last element, or `None` when the list is empty.
- `length`: The number of elements.
- `map`: What `f` makes of each element, in the same order.
- `maximum`: The greatest element in `List.sort` order, or `None` for an empty list. Keep the first of any ties. `NaN` comes after every other `Float`.
- `minimum`: The least element in `List.sort` order, or `None` for an empty list. Keep the first of any ties. A single pass, without sorting.
- `partition`: The elements that `f` is `True` for and the others, as a pair of lists, each in the same order.
- `range`: Consecutive integers, including both endpoints. If `from` is greater than `through`, the list is empty.
- `reverse`: The same elements, from the last to the first.
- `sort`: The elements in ascending order. Elements that tie keep their order. For `Float`s, any `NaN`s come last.
- `sort_by`: The elements in ascending order of the keys that `f` gives them. Call `f` once per element, from first to last. Keep the original order among keys that tie, and put any `NaN` keys last.
- `take`: The first `count` elements, or the whole list when it has no more.
- `to_string`: The `String` of the characters of a list, in order.
- `try_map`: Apply `f` from first to last. Return `Ok` with the values in input order, or stop at the first `Err` and return it unchanged. An empty list gives `Ok([])`. To keep a `Result` for every element, use `List.map`.
- `unzip`: The first parts of the pairs and their second parts, as a pair of lists, each in the same order.
- `zip`: The first elements of the two lists as a pair, then the second ones, and so on to the end of the shorter list.

## `Multiplicative`

```midnite
constraint Multiplicative<a> =
  fun product(list : List<a>) : a
end
implement Multiplicative for Int
implement Multiplicative for Dec
implement Multiplicative for Float
```

A type whose values can be multiplied together. `Int`, `Dec` and
`Float` each start with their own one and multiply from left to right.

Implement this when a product has the same type as the elements and
there's a natural result for `[]`. It gives you `List.product`, not the
`*` operator, and doesn't require `List.Summable`.

A gain of 5%, a loss of 10% and a gain of 10% compound to a gain of 3.95%.

```
List.product([1.05, 0.90, 1.10]) == 1.0395
```

## `product`

```midnite
fun product(list : List<a>) : a where a : Multiplicative
```

The product of the elements. Every intermediate `Int` or `Dec` must
fit, even if a later element is zero. Round each `Dec` multiplication.

```
List.product([2, 3, 4]) == 24
List.product([1.0 / 3, 3]) == 0.999999999999999999
List.product([]) == 1f64
```

## `Summable`

```midnite
constraint Summable<a> =
  fun sum(list : List<a>) : a
end
implement Summable for Int
implement Summable for Dec
implement Summable for Float
```

A type whose values can be totalled. `Int`, `Dec` and `Float` each
start with their own zero and add from left to right.

Implement this for your own type when there's a natural total, including
a zero for `[]`. It gives you `List.sum`, not the `+` operator. If the
starting value depends on the caller, use `List.fold` instead.

```
(let
   fun totals(groups : List<List<a>>) : List<a> where a : List.Summable =
       List.map(groups, List.sum)
 in totals([[1.25, 2], [], [3.75]])) == [3.25, 0, 3.75]
```

## `sum`

```midnite
fun sum(list : List<a>) : a where a : Summable
```

The total of the elements. Every intermediate `Int` or `Dec` must
fit, even if the final total would be in range. For overflow as a
value, use `Checked.sum_int` or `Checked.sum_dec`.

```
List.sum([2 ^ 53, 1]) > 2 ^ 53
List.sum([0.1, 0.2]) == 0.3
List.sum([]) == 0.0f64
```

## `all?`

```midnite
fun all?(list : List<a>, f : (a) uses e -> Bool) uses e : Bool
```

Whether `f` is `True` for every element of the list.

```
List.all?([1, 2, 3], fn (n) -> n > 0)
List.all?([], fn (n) -> n > 0)
```

## `any?`

```midnite
fun any?(list : List<a>, f : (a) uses e -> Bool) uses e : Bool
```

Whether `f` is `True` for an element of the list.

```
List.any?([1, 2, 3], fn (n) -> n > 2)
not List.any?([], fn (n) -> n > 2)
```

## `at`

```midnite
fun at(list : List<a>, ~index : Int) : Option<a>
```

The element at a position, counted from 0, or `None` when the list has no
such position.

```
List.at(["a", "b"], ~index = 1) == Some("b")
List.at(["a", "b"], ~index = 2) == None
List.at(["a", "b"], ~index = -1) == None
```

## `contains?`

```midnite
fun contains?(list : List<a>, ~element : a) : Bool where a : Eq
```

Whether an element of the list is equal to `element`.

```
List.contains?([1, 2, 3], ~element = 2)
not List.contains?([1, 2, 3], ~element = 4)
```

## `drop`

```midnite
fun drop(list : List<a>, ~count : Int) : List<a>
```

The list without its first `count` elements, or the empty list when it has
no more.

```
List.drop([1, 2, 3], ~count = 2) == [3]
List.drop([1, 2, 3], ~count = 5) == []
List.drop([1, 2, 3], ~count = 0) == [1, 2, 3]
```

## `empty?`

```midnite
fun empty?(list : List<a>) : Bool
```

Whether the list has no elements.

```
List.empty?([])
not List.empty?([1])
```

## `filter`

```midnite
fun filter(list : List<a>, f : (a) uses e -> Bool) uses e : List<a>
```

The elements that `f` is `True` for, in the same order.

```
List.filter([1, 2, 3, 4], fn (n) -> n mod 2 == 0) == [2, 4]
```

## `filter_map`

```midnite
fun filter_map(list : List<a>, f : (a) uses e -> Option<b>) uses e : List<b>
```

The values inside the `Some`s that `f` gives back, in order. Skip
each `None`.

```
List.filter_map(["3", "?", "-2"], String.to_int) == [3, -2]
List.filter_map(["?"], String.to_int) == []
```

## `find`

```midnite
fun find(list : List<a>, f : (a) uses e -> Bool) uses e : Option<a>
```

The first element that `f` is `True` for, or `None` when there is none.

```
List.find([1, 2, 3], fn (n) -> n > 1) == Some(2)
List.find([1, 2, 3], fn (n) -> n > 3) == None
```

## `first`

```midnite
fun first(list : List<a>) : Option<a>
```

The first element, or `None` when the list is empty.

```
List.first([1, 2, 3]) == Some(1)
Option.with_default(List.first([]), ~fallback = 0) == 0
```

## `flatten`

```midnite
fun flatten(lists : List<List<a>>) : List<a>
```

The elements of every list, as one list.

```
List.flatten([[1, 2], [], [3]]) == [1, 2, 3]
```

## `fold`

```midnite
fun fold(list : List<a>, f : (b, a) uses e -> b, ~initial : b) uses e : b
```

One value made of the whole list. `f` takes the value so far and an
element, and gives the next value: it starts with `initial` and the first
element, and goes on to the last.

```
List.fold([1, 2, 3], fn (sum, n) -> sum + n, ~initial = 0) == 6
List.fold(["a", "b"], fn (all, s) -> all <> s, ~initial = ">") == ">ab"
List.fold([], fn (sum, n) -> sum + n, ~initial = 0) == 0
```

## `join`

```midnite
fun join(list : List<String>, ~separator : String) : String
```

The `String`s of a list as one `String`, with `separator` between each
two.

```
List.join(["a", "b", "c"], ~separator = ", ") == "a, b, c"
List.join([], ~separator = ", ") == ""
```

## `last`

```midnite
fun last(list : List<a>) : Option<a>
```

The last element, or `None` when the list is empty.

```
List.last([1, 2, 3]) == Some(3)
Option.with_default(List.last([]), ~fallback = 0) == 0
```

## `length`

```midnite
fun length(list : List<a>) : Int
```

The number of elements.

```
List.length([1, 2, 3]) == 3
List.length([]) == 0
```

## `map`

```midnite
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
```

What `f` makes of each element, in the same order.

```
List.map([1, 2, 3], fn (n) -> n * 2) == [2, 4, 6]
List.map([1, 2], Int.to_string) == ["1", "2"]
```

## `maximum`

```midnite
fun maximum(list : List<a>) : Option<a> where a : Comparable
```

The greatest element in `List.sort` order, or `None` for an empty list.
Keep the first of any ties. `NaN` comes after every other `Float`.

```
List.maximum([3, 7, 5]) == Some(7)
List.maximum(List.range(~from = 1, ~through = 0)) == None
```

## `minimum`

```midnite
fun minimum(list : List<a>) : Option<a> where a : Comparable
```

The least element in `List.sort` order, or `None` for an empty list.
Keep the first of any ties. A single pass, without sorting.

```
List.minimum([0.5, -1.25, 2]) == Some(-1.25)
List.minimum(["red", "blue"]) == Some("blue")
```

## `partition`

```midnite
fun partition(list : List<a>, f : (a) uses e -> Bool) uses e : Pair<List<a>, List<a>>
```

The elements that `f` is `True` for and the others, as a pair of lists,
each in the same order.

```
List.partition([1, 2, 3, 4], fn (n) -> n mod 2 == 0) == Pair([2, 4], [1, 3])
```

## `range`

```midnite
fun range(~from : Int, ~through : Int) : List<Int>
```

Consecutive integers, including both endpoints. If `from` is greater
than `through`, the list is empty.

```
List.range(~from = 1, ~through = 4) == [1, 2, 3, 4]
List.range(~from = 4, ~through = 1) == []
```

## `reverse`

```midnite
fun reverse(list : List<a>) : List<a>
```

The same elements, from the last to the first.

```
List.reverse([1, 2, 3]) == [3, 2, 1]
```

## `sort`

```midnite
fun sort(list : List<a>) : List<a> where a : Comparable
```

The elements in ascending order. Elements that tie keep their order.
For `Float`s, any `NaN`s come last.

```
List.sort([3, 1, 2, 1]) == [1, 1, 2, 3]
List.sort(["😀", "a", "\u{FFFF}"]) == ["a", "\u{FFFF}", "😀"]
```

## `sort_by`

```midnite
fun sort_by(list : List<a>, f : (a) uses e -> key) uses e : List<a> where key : Comparable
```

The elements in ascending order of the keys that `f` gives them.
Call `f` once per element, from first to last. Keep the original order
among keys that tie, and put any `NaN` keys last.

```
List.sort_by(["bee", "a", "ant"], String.length) == ["a", "bee", "ant"]
```

## `take`

```midnite
fun take(list : List<a>, ~count : Int) : List<a>
```

The first `count` elements, or the whole list when it has no more.

```
List.take([1, 2, 3], ~count = 2) == [1, 2]
List.take([1, 2, 3], ~count = 5) == [1, 2, 3]
List.take([1, 2, 3], ~count = 0) == []
List.take([1, 2, 3], ~count = -1) == []
```

## `to_string`

```midnite
fun to_string(chars : List<Char>) : String
```

The `String` of the characters of a list, in order.

```
List.to_string(['h', 'i']) == "hi"
List.to_string([]) == ""
```

## `try_map`

```midnite
fun try_map(list : List<a>, f : (a) uses e -> Result<b, error>) uses e : Result<List<b>, error>
```

Apply `f` from first to last. Return `Ok` with the values in input
order, or stop at the first `Err` and return it unchanged. An empty
list gives `Ok([])`. To keep a `Result` for every element, use `List.map`.

```
List.try_map([4, 3], fn (n) -> Checked.divide_int(12, n)) == Ok([3, 4])
List.try_map([4, 0, 3], fn (n) -> Checked.divide_int(12, n))
  == Err(Checked.DivisionByZero)
```

## `unzip`

```midnite
fun unzip(pairs : List<Pair<a, b>>) : Pair<List<a>, List<b>>
```

The first parts of the pairs and their second parts, as a pair of lists,
each in the same order.

```
List.unzip([Pair(1, "a"), Pair(2, "b")]) == Pair([1, 2], ["a", "b"])
```

## `zip`

```midnite
fun zip(left : List<a>, right : List<b>) : List<Pair<a, b>>
```

The first elements of the two lists as a pair, then the second ones, and so
on to the end of the shorter list.

```
List.zip([1, 2, 3], ["a", "b"]) == [Pair(1, "a"), Pair(2, "b")]
```
