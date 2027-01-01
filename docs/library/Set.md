# Set

Distinct elements, in ascending order.

Write `import Set` or `import Set exposing (Set)`. Elements must be
`Comparable`. Looking up or changing one element can walk the whole
set. Prefer `from_list` to repeated calls to `insert`.

**12 stable** · Since 0.1.0

- `Set`: A set has at most one of each element.
- `contains?`: Whether the set contains `element` according to `Order.compare`.
- `difference`: The elements in `left` but not in `right`.
- `empty`: A set with no elements.
- `empty?`: Whether the set has no elements.
- `from_list`: Make a set from a list, keeping the last of any tied elements.
- `insert`: Add `element`, replacing any value that ties with it under `Order.compare`.
- `intersection`: The elements in both sets, keeping the value from `left` on a tie.
- `remove`: Remove `element` if it is there.
- `size`: The number of distinct elements.
- `to_list`: The elements in ascending order, with any `NaN` last.
- `union`: The elements in either set or both, keeping the value from `left` on a tie.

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

**Example**

```midnite
Set.from_list([2, 1, 2]) == Set.from_list([1, 2])
```

**Stable** · Since 0.1.0

## `contains?`

```midnite
fun contains?(set : Set<a>, ~element : a) : Bool where a : Comparable
```

Whether the set contains `element` according to `Order.compare`.

**Example**

```midnite
Set.contains?(Set.from_list([1, 2]), ~element = 2)
not Set.contains?(Set.empty(), ~element = 3)
```

**Stable** · Since 0.1.0

## `difference`

```midnite
fun difference(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in `left` but not in `right`.

**Example**

```midnite
Set.difference(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [1]
```

**Stable** · Since 0.1.0

## `empty`

```midnite
fun empty() : Set<a>
```

A set with no elements.

**Example**

```midnite
Set.insert(Set.empty(), ~element = 'a') == Set.from_list(['a'])
```

**Stable** · Since 0.1.0

## `empty?`

```midnite
fun empty?(set : Set<a>) : Bool
```

Whether the set has no elements.

**Example**

```midnite
Set.empty?(Set.empty())
not Set.empty?(Set.from_list([1]))
```

**Stable** · Since 0.1.0

## `from_list`

```midnite
fun from_list(list : List<a>) : Set<a> where a : Comparable
```

Make a set from a list, keeping the last of any tied elements.

**Example**

```midnite
Set.from_list(["red", "blue", "red"]) |> Set.to_list() == ["blue", "red"]
```

**Stable** · Since 0.1.0

## `insert`

```midnite
fun insert(set : Set<a>, ~element : a) : Set<a> where a : Comparable
```

Add `element`, replacing any value that ties with it under `Order.compare`.

**Example**

```midnite
Set.insert(Set.from_list([3, 1]), ~element = 2) |> Set.to_list() == [1, 2, 3]
Set.insert(Set.from_list([1]), ~element = 1) |> Set.size() == 1
```

**Stable** · Since 0.1.0

## `intersection`

```midnite
fun intersection(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in both sets, keeping the value from `left` on a tie.

**Example**

```midnite
Set.intersection(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [3]
```

**Stable** · Since 0.1.0

## `remove`

```midnite
fun remove(set : Set<a>, ~element : a) : Set<a> where a : Comparable
```

Remove `element` if it is there.

**Example**

```midnite
Set.remove(Set.from_list([1, 2]), ~element = 1) == Set.from_list([2])
Set.remove(Set.empty(), ~element = 1) == Set.empty()
```

**Stable** · Since 0.1.0

## `size`

```midnite
fun size(set : Set<a>) : Int
```

The number of distinct elements.

**Example**

```midnite
Set.size(Set.from_list(["a", "b", "a"])) == 2
```

**Stable** · Since 0.1.0

## `to_list`

```midnite
fun to_list(set : Set<a>) : List<a>
```

The elements in ascending order, with any `NaN` last.

**Example**

```midnite
Set.to_list(Set.from_list([3, 1, 2])) == [1, 2, 3]
```

**Stable** · Since 0.1.0

## `union`

```midnite
fun union(left : Set<a>, right : Set<a>) : Set<a> where a : Comparable
```

The elements in either set or both, keeping the value from `left` on a tie.

**Example**

```midnite
Set.union(Set.from_list([1, 3]), Set.from_list([2, 3])) |> Set.to_list() == [1, 2, 3]
```

**Stable** · Since 0.1.0
