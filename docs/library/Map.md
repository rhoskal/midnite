# Map

Look up values by key.

Write `import Map` or `import Map exposing (Map)`. Keys must be
`Comparable`. The values can be of any one type.

Looking up or changing one key can visit every entry. To build a map
all at once, prefer `from_list` to repeated calls to `insert`.

**16 stable** · Since 0.1.0

- `Map`: A map with one value per key.
- `contains?`: Whether there is a value at `key`, even if that value is `None`.
- `difference`: Keep the entries from `left` whose keys are absent from `right`.
- `empty`: A map with no entries.
- `empty?`: Whether the map has no entries.
- `from_list`: Build a map from key-value pairs, keeping the last pair for each key.
- `get`: The value at `key`, or `None` if the key is absent.
- `insert`: Set the value at `key`, replacing any previous entry.
- `intersection`: Keep the entries from `left` whose keys also occur in `right`.
- `keys`: The keys in ascending order.
- `remove`: Remove the entry at `key` if there is one.
- `size`: The number of distinct keys.
- `to_list`: The key-value pairs in ascending key order, with any `NaN` key last.
- `union`: Combine both maps, keeping the entry from `left` for each shared key.
- `update`: Insert, change or remove the entry at `key` using `f`.
- `values`: The values in ascending key order, including repeated values.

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

**Example**

```midnite
Map.from_list([Pair("b", 2), Pair("a", 1)])
  == Map.from_list([Pair("a", 1), Pair("b", 2)])
```

**Stable** · Since 0.1.0

## `contains?`

```midnite
fun contains?(map : Map<k, v>, ~key : k) : Bool where k : Comparable
```

Whether there is a value at `key`, even if that value is `None`.

**Example**

```midnite
Map.contains?(Map.from_list([Pair("Ada", None)]), ~key = "Ada")
```

**Stable** · Since 0.1.0

## `difference`

```midnite
fun difference(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

Keep the entries from `left` whose keys are absent from `right`.

**Example**

```midnite
Map.difference(Map.from_list([Pair(1, "a"), Pair(2, "b")]), Map.from_list([Pair(2, "c")]))
  |> Map.keys() == [1]
```

**Stable** · Since 0.1.0

## `empty`

```midnite
fun empty() : Map<k, v>
```

A map with no entries.

**Example**

```midnite
Map.empty() |> Map.insert(~key = "Ada", ~value = 3) |> Map.get(~key = "Ada") == Some(3)
```

**Stable** · Since 0.1.0

## `empty?`

```midnite
fun empty?(map : Map<k, v>) : Bool
```

Whether the map has no entries.

**Example**

```midnite
Map.empty?(Map.empty())
```

**Stable** · Since 0.1.0

## `from_list`

```midnite
fun from_list(entries : List<Pair<k, v>>) : Map<k, v> where k : Comparable
```

Build a map from key-value pairs, keeping the last pair for each key.

**Example**

```midnite
Map.from_list([Pair(1, "a"), Pair(2, "b"), Pair(1, "c")])
  |> Map.to_list() == [Pair(1, "c"), Pair(2, "b")]
```

**Stable** · Since 0.1.0

## `get`

```midnite
fun get(map : Map<k, v>, ~key : k) : Option<v> where k : Comparable
```

The value at `key`, or `None` if the key is absent.

**Example**

```midnite
Map.get(Map.from_list([Pair("Ada", 3)]), ~key = "Ada") == Some(3)
Map.get(Map.from_list([Pair("Ada", 3)]), ~key = "Lin") == None
```

**Stable** · Since 0.1.0

## `insert`

```midnite
fun insert(map : Map<k, v>, ~key : k, ~value : v) : Map<k, v> where k : Comparable
```

Set the value at `key`, replacing any previous entry.

If `key` ties with an existing key under `Order.compare`, the new key
and value replace the old pair.

**Example**

```midnite
Map.from_list([Pair("Ada", 3)])
  |> Map.insert(~key = "Ada", ~value = 4)
  |> Map.to_list() == [Pair("Ada", 4)]
```

**Stable** · Since 0.1.0

## `intersection`

```midnite
fun intersection(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

Keep the entries from `left` whose keys also occur in `right`.

**Example**

```midnite
Map.intersection(Map.from_list([Pair(1, "a")]), Map.from_list([Pair(1, "b")]))
  |> Map.values() == ["a"]
```

**Stable** · Since 0.1.0

## `keys`

```midnite
fun keys(map : Map<k, v>) : List<k>
```

The keys in ascending order.

**Example**

```midnite
Map.keys(Map.from_list([Pair("b", 2), Pair("a", 1)])) == ["a", "b"]
```

**Stable** · Since 0.1.0

## `remove`

```midnite
fun remove(map : Map<k, v>, ~key : k) : Map<k, v> where k : Comparable
```

Remove the entry at `key` if there is one.

**Example**

```midnite
Map.remove(Map.from_list([Pair(1, "one")]), ~key = 1) == Map.empty()
```

**Stable** · Since 0.1.0

## `size`

```midnite
fun size(map : Map<k, v>) : Int
```

The number of distinct keys.

**Example**

```midnite
Map.size(Map.from_list([Pair('a', 1), Pair('a', 2)])) == 1
```

**Stable** · Since 0.1.0

## `to_list`

```midnite
fun to_list(map : Map<k, v>) : List<Pair<k, v>>
```

The key-value pairs in ascending key order, with any `NaN` key last.

**Example**

```midnite
Map.to_list(Map.from_list([Pair(2, "b"), Pair(1, "a")])) == [Pair(1, "a"), Pair(2, "b")]
```

**Stable** · Since 0.1.0

## `union`

```midnite
fun union(left : Map<k, v>, right : Map<k, v>) : Map<k, v> where k : Comparable
```

Combine both maps, keeping the entry from `left` for each shared key.

**Example**

```midnite
Map.union(Map.from_list([Pair(1, "a")]), Map.from_list([Pair(1, "b"), Pair(2, "c")]))
  |> Map.values() == ["a", "c"]
```

**Stable** · Since 0.1.0

## `update`

```midnite
fun update(map : Map<k, v>, f : (Option<v>) uses e -> Option<v>, ~key : k) uses e : Map<k, v> where k : Comparable
```

Insert, change or remove the entry at `key` using `f`.

Call `f` once with the result of `Map.get`, even for an absent key.
Returning `Some(value)` sets the value. Returning `None` removes the entry.

**Example**

```midnite
let fun count(old) = Some(Option.with_default(old, ~fallback = 0) + 1) in
  Map.empty() |> Map.update(count, ~key = "a") |> Map.update(count, ~key = "a")
  |> Map.get(~key = "a") == Some(2)
```

**Stable** · Since 0.1.0

## `values`

```midnite
fun values(map : Map<k, v>) : List<v>
```

The values in ascending key order, including repeated values.

**Example**

```midnite
Map.values(Map.from_list([Pair("b", 1), Pair("a", 2)])) == [2, 1]
```

**Stable** · Since 0.1.0
