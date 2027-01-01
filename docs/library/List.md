# List

Lists: what is in one, and the lists that are made of one.

Pass the list first, as in `List.map(numbers, double)` or
`List.take(numbers, ~count = 3)`. To build a list from a range, name
both ends: `List.range(~from = 1, ~through = 5)`. No function here is
bounded by the stack, so each can work on a list of any length.

A function applied to the elements is called once per element, from
first to last. `List.find` and `List.any?` stop at the first `True`,
and `List.all?` at the first `False`.

- `all?`: Whether `f` is `True` for every element of the list.
- `any?`: Whether `f` is `True` for an element of the list.
- `at`: The element at a position, counted from 0, or `None` when the list has no such position.
- `average`: The exact average of `Int`s or `Rational`s, or `None` for an empty list. For a `Float` result or `Float` inputs, use `Float.average`.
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
- `product`: Multiply from left to right, starting at one.
- `range`: Consecutive integers, including both endpoints. If `from` is greater than `through`, the list is empty.
- `reverse`: The same elements, from the last to the first.
- `sort`: The elements in ascending order. Elements that tie keep their order. For `Float`s, any `NaN`s come last.
- `sort_by`: The elements in ascending order of the keys that `f` gives them. Call `f` once per element, from first to last. Keep the original order among keys that tie, and put any `NaN` keys last.
- `sum`: Add from left to right, starting at zero. The result has the type of the elements, including when they are `Float`s.
- `take`: The first `count` elements, or the whole list when it has no more.
- `to_string`: The `String` of the characters of a list, in order.
- `unzip`: The first parts of the pairs and their second parts, as a pair of lists, each in the same order.
- `zip`: The first elements of the two lists as a pair, then the second ones, and so on to the end of the shorter list.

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

## `average`

```midnite
fun average(list : List<a>) : Option<Rational> where a : Exact
```

The exact average of `Int`s or `Rational`s, or `None` for an empty list.
For a `Float` result or `Float` inputs, use `Float.average`.

```
List.average([1, 2, 2]) == Some(5 / 3)
List.average([0.1, 0.2]) == Some(0.15)
List.average([]) == None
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
List.minimum([0.5, -1 / 3, 2]) == Some(-1 / 3)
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

## `product`

```midnite
fun product(list : List<a>) : a where a : Numeric
```

Multiply from left to right, starting at one.

```
List.product([2, 3, 4]) == 24
List.product([1 / 3, 3]) == 1
List.product([]) == 1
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

## `sum`

```midnite
fun sum(list : List<a>) : a where a : Numeric
```

Add from left to right, starting at zero. The result has the type of
the elements, including when they are `Float`s.

```
List.sum([1, 2, 3]) == 6
List.sum([0.1, 0.2]) == 0.3
List.sum([]) == 0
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
