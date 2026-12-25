# Bytes

Immutable binary data. Each byte is an `Int` from 0 through 255.

Lengths and positions count bytes, not characters. Two sequences are
equal when they have the same bytes in the same order. `Bytes` has no
ordering. Use `from_string` and `to_string` for UTF-8 text.

- `at`: The byte at a position counted from 0, or `None` if there is no such byte.
- `concat`: Join the parts in order. Pass all the parts at once rather than repeatedly joining a growing sequence to the next part.
- `drop`: What follows the first `count` bytes. A count of 0 or less drops nothing, and a count larger than the length drops everything.
- `empty`: A sequence with no bytes.
- `from_list`: The bytes in order, or `None` if any number is outside 0 through 255.
- `from_string`: Encode the text as UTF-8, without adding a byte order mark or normalising the characters.
- `length`: The number of bytes.
- `take`: The first `count` bytes. A count of 0 or less takes nothing, and a count larger than the length takes everything.
- `to_list`: Each byte as an `Int`, in order.
- `to_string`: Decode UTF-8, keeping every character, including an initial U+FEFF and any NULs. Invalid or incomplete UTF-8 gives `None`.

## `at`

```midnite
fun at(bytes : Bytes, ~index : Int) : Option<Int>
```

The byte at a position counted from 0, or `None` if there is no such byte.

```
Bytes.from_string("é") |> Bytes.at(~index = 1) == Some(0xA9)
Bytes.from_string("é") |> Bytes.at(~index = 2) == None
Bytes.empty() |> Bytes.at(~index = 0) == None
```

## `concat`

```midnite
fun concat(parts : List<Bytes>) : Bytes
```

Join the parts in order. Pass all the parts at once rather than
repeatedly joining a growing sequence to the next part.

Even for a single slice, the result doesn't keep the rest of the
original sequence in memory.

```
Bytes.concat([]) == Bytes.empty()
Bytes.concat([Bytes.from_string("a"), Bytes.empty(), Bytes.from_string("b")])
  == Bytes.from_string("ab")
```

## `drop`

```midnite
fun drop(bytes : Bytes, ~count : Int) : Bytes
```

What follows the first `count` bytes. A count of 0 or less drops
nothing, and a count larger than the length drops everything.

A slice can keep the whole input in memory. Use `Bytes.concat([part])`
to keep just the slice.

```
Bytes.from_string("abc") |> Bytes.drop(~count = 2) == Bytes.from_string("c")
Bytes.from_string("abc") |> Bytes.drop(~count = 4) == Bytes.empty()
```

## `empty`

```midnite
fun empty() : Bytes
```

A sequence with no bytes.

```
Bytes.empty() |> Bytes.length() == 0
```

## `from_list`

```midnite
fun from_list(octets : List<Int>) : Option<Bytes>
```

The bytes in order, or `None` if any number is outside 0 through 255.

```
Bytes.from_list([0, 128, 255]) |> Option.map(Bytes.to_list) == Some([0, 128, 255])
Bytes.from_list([]) == Some(Bytes.empty())
Bytes.from_list([-1]) == None
Bytes.from_list([256]) == None
```

## `from_string`

```midnite
fun from_string(text : String) : Bytes
```

Encode the text as UTF-8, without adding a byte order mark or
normalising the characters.

```
Bytes.from_string("é") |> Bytes.to_list() == [0xC3, 0xA9]
Bytes.from_string("e\u{301}") |> Bytes.to_list() == [0x65, 0xCC, 0x81]
```

## `length`

```midnite
fun length(bytes : Bytes) : Int
```

The number of bytes.

```
Bytes.from_string("é") |> Bytes.length() == 2
```

## `take`

```midnite
fun take(bytes : Bytes, ~count : Int) : Bytes
```

The first `count` bytes. A count of 0 or less takes nothing, and a
count larger than the length takes everything.

A slice can keep the whole input in memory. Use `Bytes.concat([part])`
to keep just the slice.

```
Bytes.from_string("abc") |> Bytes.take(~count = 2) == Bytes.from_string("ab")
Bytes.from_string("abc") |> Bytes.take(~count = -1) == Bytes.empty()
```

## `to_list`

```midnite
fun to_list(bytes : Bytes) : List<Int>
```

Each byte as an `Int`, in order.

```
Bytes.from_string("Hi") |> Bytes.to_list() == [72, 105]
Bytes.empty() |> Bytes.to_list() == []
```

## `to_string`

```midnite
fun to_string(bytes : Bytes) : Option<String>
```

Decode UTF-8, keeping every character, including an initial U+FEFF
and any NULs. Invalid or incomplete UTF-8 gives `None`.

```
Bytes.from_string("\u{FEFF}a\u{0}b") |> Bytes.to_string() == Some("\u{FEFF}a\u{0}b")
Bytes.from_string("é") |> Bytes.take(~count = 1) |> Bytes.to_string() == None
```
