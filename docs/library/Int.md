# Int

Parity, common factors and conversions from `Int`.

The arithmetic of an `Int` is in the operators: `+`, `-`, `*`, `div`,
`mod` and `^`. An `Int` is a signed 64-bit integer. An operation whose
answer does not fit stops the program. For errors as values, write
`import Checked`. For operations on bits, write `import Bitwise`.

- `abs`: The magnitude. Only the smallest `Int` overflows. Use `Checked.abs_int` to handle that case without stopping the program.
- `even?`: Whether the number is divisible by two.
- `gcd`: The greatest common divisor, always nonnegative. Two zeros give zero. A result of `2 ^ 63` overflows. See `Checked.gcd_int`.
- `lcm`: The least common multiple, always nonnegative. A zero on either side gives zero. Divide out the common factor before multiplying. The result must fit in an `Int`. See `Checked.lcm_int`.
- `odd?`: Whether the number is not divisible by two.
- `to_char`: The character with that number, or `None` when no character has it: a negative number, one from 55296 through 57343, which UTF-16 sets aside, and one beyond 1114111, the last.
- `to_dec`: The same whole number as a `Dec`. Every `Int` fits exactly.
- `to_float`: The nearest `Float`. A large `Int` can lose some of its last digits.
- `to_string`: The decimal digits of the number, with a `-` in front of a negative one.

## `abs`

```midnite
fun abs(n : Int) : Int
```

The magnitude. Only the smallest `Int` overflows. Use `Checked.abs_int`
to handle that case without stopping the program.

```
Int.abs(-42) == 42
```

## `even?`

```midnite
fun even?(n : Int) : Bool
```

Whether the number is divisible by two.

```
Int.even?(-4)
Int.even?(0)
```

## `gcd`

```midnite
fun gcd(left : Int, right : Int) : Int
```

The greatest common divisor, always nonnegative. Two zeros give zero.
A result of `2 ^ 63` overflows. See `Checked.gcd_int`.

```
Int.gcd(-18, 24) == 6
Int.gcd(0, -5) == 5
Int.gcd(-9223372036854775808, 12) == 4
```

## `lcm`

```midnite
fun lcm(left : Int, right : Int) : Int
```

The least common multiple, always nonnegative. A zero on either side
gives zero. Divide out the common factor before multiplying. The result
must fit in an `Int`. See `Checked.lcm_int`.

```
Int.lcm(6, -8) == 24
Int.lcm(0, -9223372036854775808) == 0
```

## `odd?`

```midnite
fun odd?(n : Int) : Bool
```

Whether the number is not divisible by two.

```
Int.odd?(-3)
not Int.odd?(4)
```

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
