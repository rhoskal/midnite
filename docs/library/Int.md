# Int

An `Int` as a `Dec`, a `Float`, a `String` or a `Char`.

The arithmetic of an `Int` is in the operators: `+`, `-`, `*`, `div`,
`mod` and `^`. An `Int` is a signed 64-bit integer. An operation whose
answer does not fit stops the program. For operations on the bits of
an `Int`, write `import Bitwise`.

- `to_char`: The character with that number, or `None` when no character has it: a negative number, one from 55296 through 57343, which UTF-16 sets aside, and one beyond 1114111, the last.
- `to_dec`: The same whole number as a `Dec`. Every `Int` fits exactly.
- `to_float`: The nearest `Float`. A large `Int` can lose some of its last digits.
- `to_string`: The decimal digits of the number, with a `-` in front of a negative one.

## `to_char`

```midnite
fun to_char(n : Int) : Option<Char>
```

The character with that number, or `None` when no character has it: a
negative number, one from 55296 through 57343, which UTF-16 sets aside, and
one beyond 1114111, the last.

```
Int.to_char(97) == Some('a')
Int.to_char(-1) == None
Int.to_char(55296) == None
```

## `to_dec`

```midnite
fun to_dec(n : Int) : Dec
```

The same whole number as a `Dec`. Every `Int` fits exactly.

```
Int.to_dec(9007199254740993) |> Dec.to_string() == "9007199254740993.0"
```

## `to_float`

```midnite
fun to_float(n : Int) : Float
```

The nearest `Float`. A large `Int` can lose some of its last digits.

```
Int.to_float(3) == 3.0f64
Int.to_float(7) / 2.0f64 == 3.5f64
```

## `to_string`

```midnite
fun to_string(n : Int) : String
```

The decimal digits of the number, with a `-` in front of a negative one.

```
Int.to_string(42) == "42"
Int.to_string(-7) == "-7"
```
