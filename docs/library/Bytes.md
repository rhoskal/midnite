# Bytes

Immutable byte sequences and UTF-8 conversions.

Each byte is an `Int` from `0` through `255`. Lengths and positions
count bytes, not characters. Two sequences are equal when they have
the same bytes in the same order. `Bytes` has no ordering.

**10 stable** · Since 0.1.0

- `at`: The byte at zero-based `index`, or `None` if out of bounds.
- `concat`: Join the byte sequences in order.
- `drop`: Skip the first `count` bytes and return the rest.
- `empty`: A sequence with no bytes.
- `from_list`: Pack the bytes in order, or return `None` if any value is out of range.
- `from_string`: Encode `text` as UTF-8.
- `length`: The number of bytes.
- `take`: Take up to `count` bytes from the start of the sequence.
- `to_list`: Each byte as an `Int`, in order.
- `to_string`: Decode UTF-8, or return `None` for invalid or incomplete input.

## `at`

```midnite
fun at(bytes : Bytes, ~index : Int) : Option<Int>
```

The byte at zero-based `index`, or `None` if out of bounds.

**Example**

```midnite
Bytes.from_string("é") |> Bytes.at(~index = 1) == Some(0xA9)
Bytes.from_string("é") |> Bytes.at(~index = 2) == None
Bytes.empty() |> Bytes.at(~index = 0) == None
```

**Stable** · Since 0.1.0

## `concat`

```midnite
fun concat(parts : List<Bytes>) : Bytes
```

Join the byte sequences in order.

Pass all the parts at once to avoid repeatedly copying a growing
sequence. Even for a single slice, the result doesn't keep the rest
of the original sequence in memory.

**Example**

```midnite
Bytes.concat([]) == Bytes.empty()
Bytes.concat([Bytes.from_string("a"), Bytes.empty(), Bytes.from_string("b")])
  == Bytes.from_string("ab")
```

**Stable** · Since 0.1.0

## `drop`

```midnite
fun drop(bytes : Bytes, ~count : Int) : Bytes
```

Skip the first `count` bytes and return the rest.

A zero or negative `count` leaves the sequence unchanged. Skipping
past the end gives an empty sequence.

A slice can keep the whole input in memory. Use `Bytes.concat([part])`
to keep just the slice.

**Example**

```midnite
Bytes.from_string("abc") |> Bytes.drop(~count = 2) == Bytes.from_string("c")
Bytes.from_string("abc") |> Bytes.drop(~count = 4) == Bytes.empty()
```

**Stable** · Since 0.1.0

## `empty`

```midnite
fun empty() : Bytes
```

A sequence with no bytes.

**Example**

```midnite
Bytes.empty() |> Bytes.length() == 0
```

**Stable** · Since 0.1.0

## `from_list`

```midnite
fun from_list(octets : List<Int>) : Option<Bytes>
```

Pack the bytes in order, or return `None` if any value is out of range.

Every value must be between `0` and `255`, inclusive.

**Example**

```midnite
Bytes.from_list([0, 128, 255]) |> Option.map(Bytes.to_list) == Some([0, 128, 255])
Bytes.from_list([]) == Some(Bytes.empty())
Bytes.from_list([-1]) == None
Bytes.from_list([256]) == None
```

**Stable** · Since 0.1.0

## `from_string`

```midnite
fun from_string(text : String) : Bytes
```

Encode `text` as UTF-8.

The conversion neither adds a byte order mark nor normalises the text.

**Example**

```midnite
Bytes.from_string("é") |> Bytes.to_list() == [0xC3, 0xA9]
Bytes.from_string("e\u{301}") |> Bytes.to_list() == [0x65, 0xCC, 0x81]
```

**Stable** · Since 0.1.0

## `length`

```midnite
fun length(bytes : Bytes) : Int
```

The number of bytes.

**Example**

```midnite
Bytes.from_string("é") |> Bytes.length() == 2
```

**Stable** · Since 0.1.0

## `take`

```midnite
fun take(bytes : Bytes, ~count : Int) : Bytes
```

Take up to `count` bytes from the start of the sequence.

A zero or negative `count` gives an empty sequence. Slicing UTF-8 text
can split a character and leave an incomplete encoding.

A slice can keep the whole input in memory. Use `Bytes.concat([part])`
to keep just the slice.

**Example**

```midnite
Bytes.from_string("abc") |> Bytes.take(~count = 2) == Bytes.from_string("ab")
Bytes.from_string("abc") |> Bytes.take(~count = -1) == Bytes.empty()
```

**Stable** · Since 0.1.0

## `to_list`

```midnite
fun to_list(bytes : Bytes) : List<Int>
```

Each byte as an `Int`, in order.

**Example**

```midnite
Bytes.from_string("Hi") |> Bytes.to_list() == [72, 105]
Bytes.empty() |> Bytes.to_list() == []
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(bytes : Bytes) : Option<String>
```

Decode UTF-8, or return `None` for invalid or incomplete input.

Keep every character, including an initial byte order mark (`U+FEFF`)
and any NULs. No replacement characters are inserted.

**Example**

```midnite
Bytes.from_string("\u{FEFF}a\u{0}b") |> Bytes.to_string() == Some("\u{FEFF}a\u{0}b")
Bytes.from_string("é") |> Bytes.take(~count = 1) |> Bytes.to_string() == None
```

**Stable** · Since 0.1.0
