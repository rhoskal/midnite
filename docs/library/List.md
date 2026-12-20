# List

Lists: what is in one, and the lists that are made of one.

The list comes first, and a function that is applied to its elements
after it. Every other value is given by name. No function here is bounded
by the stack, so each of them takes a list of any length.

A function applied to the elements is called once per element, from
first to last. `List.find` and `List.any?` stop at the first `True`,
and `List.all?` at the first `False`.

- `empty?`: Whether the list has no elements.
- `length`: The number of elements.
- `first`: The first element, or `None` when the list is empty.
- `last`: The last element, or `None` when the list is empty.
- `at`: The element at a position, counted from 0, or `None` when the list has no such position.
- `contains?`: Whether an element of the list is equal to `element`.
- `find`: The first element that `f` is `True` for, or `None` when there is none.
- `any?`: Whether `f` is `True` for an element of the list.
- `all?`: Whether `f` is `True` for every element of the list.
- `map`: What `f` makes of each element, in the same order.
- `filter`: The elements that `f` is `True` for, in the same order.
- `filter_map`: The values inside the `Some`s that `f` gives back, in order. Skip each `None`.
- `partition`: The elements that `f` is `True` for and the others, as a pair of lists, each in the same order.
- `fold`: One value made of the whole list. `f` takes the value so far and an element, and gives the next value: it starts with `initial` and the first element, and goes on to the last.
- `sort`: The elements in ascending order. Elements that tie keep their order. For `Float`s, any `NaN`s come last.
- `sort_by`: The elements in ascending order of the keys that `f` gives them. Call `f` once per element, from first to last. Keep the original order among keys that tie, and put any `NaN` keys last.
- `reverse`: The same elements, from the last to the first.
- `take`: The first `count` elements, or the whole list when it has no more.
- `drop`: The list without its first `count` elements, or the empty list when it has no more.
- `flatten`: The elements of every list, as one list.
- `zip`: The first elements of the two lists as a pair, then the second ones, and so on to the end of the shorter list.
- `unzip`: The first parts of the pairs and their second parts, as a pair of lists, each in the same order.
- `range`: The whole numbers from `from` through `through`, both of them included, and the empty list when `from` is above `through`.
- `join`: The `String`s of a list as one `String`, with `separator` between each two.
- `to_string`: The `String` of the characters of a list, in order.

## `empty?`

```midnite
fun empty?(list : List<a>) : Bool
```

Whether the list has no elements.

```
List.empty?([])
not List.empty?([1])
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

## `first`

```midnite
fun first(list : List<a>) : Option<a>
```

The first element, or `None` when the list is empty.

```
List.first([1, 2, 3]) == Some(1)
Option.with_default(List.first([]), ~fallback = 0) == 0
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

## `find`

```midnite
fun find(list : List<a>, f : (a) uses e -> Bool) uses e : Option<a>
```

The first element that `f` is `True` for, or `None` when there is none.

```
List.find([1, 2, 3], fn (n) -> n > 1) == Some(2)
List.find([1, 2, 3], fn (n) -> n > 3) == None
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

## `all?`

```midnite
fun all?(list : List<a>, f : (a) uses e -> Bool) uses e : Bool
```

Whether `f` is `True` for every element of the list.

```
List.all?([1, 2, 3], fn (n) -> n > 0)
List.all?([], fn (n) -> n > 0)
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

## `partition`

```midnite
fun partition(list : List<a>, f : (a) uses e -> Bool) uses e : Pair<List<a>, List<a>>
```

The elements that `f` is `True` for and the others, as a pair of lists,
each in the same order.

```
List.partition([1, 2, 3, 4], fn (n) -> n mod 2 == 0) == Pair([2, 4], [1, 3])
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

## `reverse`

```midnite
fun reverse(list : List<a>) : List<a>
```

The same elements, from the last to the first.

```
List.reverse([1, 2, 3]) == [3, 2, 1]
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

## `flatten`

```midnite
fun flatten(lists : List<List<a>>) : List<a>
```

The elements of every list, as one list.

```
List.flatten([[1, 2], [], [3]]) == [1, 2, 3]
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

## `unzip`

```midnite
fun unzip(pairs : List<Pair<a, b>>) : Pair<List<a>, List<b>>
```

The first parts of the pairs and their second parts, as a pair of lists,
each in the same order.

```
List.unzip([Pair(1, "a"), Pair(2, "b")]) == Pair([1, 2], ["a", "b"])
```

## `range`

```midnite
fun range(from : Int, ~through : Int) : List<Int>
```

The whole numbers from `from` through `through`, both of them included, and
the empty list when `from` is above `through`.

```
List.range(1, ~through = 4) == [1, 2, 3, 4]
List.range(4, ~through = 1) == []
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

## `to_string`

```midnite
fun to_string(chars : List<Char>) : String
```

The `String` of the characters of a list, in order.

```
List.to_string(['h', 'i']) == "hi"
List.to_string([]) == ""
```
