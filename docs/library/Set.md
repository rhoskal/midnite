# Set

Distinct elements, in ascending order.

Write `import Set` or `import Set exposing (Set)`. Elements must be
`Comparable`. Looking up or changing one element can walk the whole
set. Prefer `from_list` to a series of `insert`s.

- `Set`: A set has at most one of each element.
- `contains?`: Whether `element` is in the set.
- `difference`: The elements in the left set but not in the right one.
- `empty`: A set with no elements.
- `empty?`: Whether the set has no elements.
- `from_list`: Make a set from a list, dropping duplicates.
- `insert`: Add `element` if it isn't there already.
- `intersection`: The elements in both sets.
- `remove`: Remove `element` if it is there.
- `size`: The number of distinct elements.
- `to_list`: The elements in ascending order, with any `NaN` last.
- `union`: The elements in either set or both.

## `Set`

```midnite
type Set<a>
implement Eq for Set<a> where a : Eq
```

A set has at most one of each element.

Two values that tie under `Order.compare` count as one element. `==`
compares the elements in ascending order using their own equality.
All `NaN`s count as one element, but a set containing one isn't equal
to itself.

```
Set.from_list([2, 1, 2]) == Set.from_list([1, 2])
```

## `contains?`

```midnite
fun contains?(set : Set<a>, ~element : a) : Bool where a : Comparable
```

Whether `element` is in the set.

```
Set.contains?(Set.from_list([1, 2]), ~element = 2)
not Set.contains?(Set.empty(), ~element = 3)
```

## `difference`

```midnite
fun difference(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in the left set but not in the right one.

```
Set.difference(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [1]
```

## `empty`

```midnite
fun empty() : Set<a>
```

A set with no elements.

```
Set.insert(Set.empty(), ~element = 'a') == Set.from_list(['a'])
```

## `empty?`

```midnite
fun empty?(set : Set<a>) : Bool
```

Whether the set has no elements.

```
Set.empty?(Set.empty())
not Set.empty?(Set.from_list([1]))
```

## `from_list`

```midnite
fun from_list(list : List<a>) : Set<a> where a : Comparable
```

Make a set from a list, dropping duplicates.

```
Set.from_list(["red", "blue", "red"]) |> Set.to_list() == ["blue", "red"]
```

## `insert`

```midnite
fun insert(set : Set<a>, ~element : a) : Set<a> where a : Comparable
```

Add `element` if it isn't there already.

```
Set.insert(Set.from_list([3, 1]), ~element = 2) |> Set.to_list() == [1, 2, 3]
Set.insert(Set.from_list([1]), ~element = 1) |> Set.size() == 1
```

## `intersection`

```midnite
fun intersection(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in both sets.

```
Set.intersection(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [3]
```

## `remove`

```midnite
fun remove(set : Set<a>, ~element : a) : Set<a> where a : Comparable
```

Remove `element` if it is there.

```
Set.remove(Set.from_list([1, 2]), ~element = 1) == Set.from_list([2])
Set.remove(Set.empty(), ~element = 1) == Set.empty()
```

## `size`

```midnite
fun size(set : Set<a>) : Int
```

The number of distinct elements.

```
Set.size(Set.from_list(["a", "b", "a"])) == 2
```

## `to_list`

```midnite
fun to_list(set : Set<a>) : List<a>
```

The elements in ascending order, with any `NaN` last.

```
Set.to_list(Set.from_list([3, 1, 2])) == [1, 2, 3]
```

## `union`

```midnite
fun union(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in either set or both.

```
Set.union(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [1, 2, 3]
```
