# Map

Look up values by key.

Write `import Map` or `import Map exposing (Map)`. Keys must be
`Comparable`. The values can be of any one type.

This implementation keeps a sorted list. A lookup or change can walk
the whole list. To build a map all at once, prefer `from_list` to
repeated `insert`s.

- `Map`: A map with one value per key.
- `contains?`: Whether there is a value at `key`, even if that value is `None`.
- `difference`: The entries of the left map whose keys aren't in the right one.
- `empty`: A map with no entries.
- `empty?`: Whether the map has no entries.
- `from_list`: Build a map from key-value pairs. When a key occurs more than once, the last pair wins.
- `get`: The value at `key`, or `None` if the key is absent.
- `insert`: Set the value at `key`, replacing any previous value.
- `intersection`: The entries of the left map whose keys are also in the right one.
- `keys`: The keys in ascending order.
- `remove`: Remove the entry at `key` if there is one.
- `size`: The number of distinct keys.
- `to_list`: The key-value pairs in ascending key order, with any `NaN` key last.
- `union`: The entries of both maps. On a shared key, keep the left value.
- `update`: Call `f` once with the answer of `get`. A `Some` sets the new value, a `None` removes the entry.
- `values`: The values in the same order as their keys.

## `Map`

```midnite
type Map<k, v>
implement Eq for Map<k, v> where k : Eq, v : Eq
```

A map with one value per key.

Two keys that tie under `Order.compare` share an entry. `==` compares
the entries in ascending key order, using equality on keys and values.
All `NaN`s share one key for lookup, but a map with a `NaN` key isn't
equal to itself.

```
Map.from_list([Pair("b", 2), Pair("a", 1)])
  == Map.from_list([Pair("a", 1), Pair("b", 2)])
```

## `contains?`

```midnite
fun contains?(map : Map<k, v>, ~key : k) : Bool where k : Comparable
```

Whether there is a value at `key`, even if that value is `None`.

```
Map.contains?(Map.from_list([Pair("Ada", None)]), ~key = "Ada")
```

## `difference`

```midnite
fun difference(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

The entries of the left map whose keys aren't in the right one.

```
Map.difference(Map.from_list([Pair(1, "a"), Pair(2, "b")]), Map.from_list([Pair(2, "c")]))
  |> Map.keys() == [1]
```

## `empty`

```midnite
fun empty() : Map<k, v>
```

A map with no entries.

```
Map.empty() |> Map.insert(~key = "Ada", ~value = 3) |> Map.get(~key = "Ada") == Some(3)
```

## `empty?`

```midnite
fun empty?(map : Map<k, v>) : Bool
```

Whether the map has no entries.

```
Map.empty?(Map.empty())
```

## `from_list`

```midnite
fun from_list(entries : List<Pair<k, v>>) : Map<k, v> where k : Comparable
```

Build a map from key-value pairs. When a key occurs more than once,
the last pair wins.

```
Map.from_list([Pair(1, "a"), Pair(2, "b"), Pair(1, "c")])
  |> Map.to_list() == [Pair(1, "c"), Pair(2, "b")]
```

## `get`

```midnite
fun get(map : Map<k, v>, ~key : k) : Option<v> where k : Comparable
```

The value at `key`, or `None` if the key is absent.

```
Map.get(Map.from_list([Pair("Ada", 3)]), ~key = "Ada") == Some(3)
Map.get(Map.from_list([Pair("Ada", 3)]), ~key = "Lin") == None
```

## `insert`

```midnite
fun insert(map : Map<k, v>, ~key : k, ~value : v) : Map<k, v> where k : Comparable
```

Set the value at `key`, replacing any previous value.

```
Map.from_list([Pair("Ada", 3)])
  |> Map.insert(~key = "Ada", ~value = 4)
  |> Map.to_list() == [Pair("Ada", 4)]
```

## `intersection`

```midnite
fun intersection(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

The entries of the left map whose keys are also in the right one.

```
Map.intersection(Map.from_list([Pair(1, "a")]), Map.from_list([Pair(1, "b")]))
  |> Map.values() == ["a"]
```

## `keys`

```midnite
fun keys(map : Map<k, v>) : List<k>
```

The keys in ascending order.

```
Map.keys(Map.from_list([Pair("b", 2), Pair("a", 1)])) == ["a", "b"]
```

## `remove`

```midnite
fun remove(map : Map<k, v>, ~key : k) : Map<k, v> where k : Comparable
```

Remove the entry at `key` if there is one.

```
Map.remove(Map.from_list([Pair(1, "one")]), ~key = 1) == Map.empty()
```

## `size`

```midnite
fun size(map : Map<k, v>) : Int
```

The number of distinct keys.

```
Map.size(Map.from_list([Pair('a', 1), Pair('a', 2)])) == 1
```

## `to_list`

```midnite
fun to_list(map : Map<k, v>) : List<Pair<k, v>>
```

The key-value pairs in ascending key order, with any `NaN` key last.

```
Map.to_list(Map.from_list([Pair(2, "b"), Pair(1, "a")])) == [Pair(1, "a"), Pair(2, "b")]
```

## `union`

```midnite
fun union(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

The entries of both maps. On a shared key, keep the left value.

```
Map.union(Map.from_list([Pair(1, "a")]), Map.from_list([Pair(1, "b"), Pair(2, "c")]))
  |> Map.values() == ["a", "c"]
```

## `update`

```midnite
fun update(map : Map<k, v>, f : (Option<v>) uses e -> Option<v>, ~key : k) uses e : Map<k, v> where k : Comparable
```

Call `f` once with the answer of `get`. A `Some` sets the new value,
a `None` removes the entry.

```
let fun count(old) = Some(Option.with_default(old, ~fallback = 0) + 1) in
  Map.empty() |> Map.update(count, ~key = "a") |> Map.update(count, ~key = "a")
  |> Map.get(~key = "a") == Some(2)
```

## `values`

```midnite
fun values(map : Map<k, v>) : List<v>
```

The values in the same order as their keys.

```
Map.values(Map.from_list([Pair("b", 1), Pair("a", 2)])) == [2, 1]
```
