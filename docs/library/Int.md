# Int

Signed 64-bit integers, common factors and conversions.

Use `+`, `-`, `*`, `div`, `mod` and `^` for arithmetic. Every result
must fit between `-9223372036854775808` and `9223372036854775807`,
inclusive. Overflow is a runtime failure. For errors as values, write
`import Checked`. For operations on bits, write `import Bitwise`.

**10 stable** · Since 0.1.0

- `abs`: The magnitude of `n`.
- `even?`: Whether the number is divisible by two.
- `gcd`: The nonnegative greatest common divisor of `left` and `right`.
- `lcm`: The nonnegative least common multiple of `left` and `right`.
- `mul_div`: Multiply `n` by `times`, then divide by `over` and round once to an `Int`.
- `odd?`: Whether the number is not divisible by two.
- `to_char`: The character with Unicode scalar value `n`, or `None` if invalid.
- `to_dec`: Convert `n` to a `Dec` without losing precision.
- `to_float`: The nearest `Float` to `n`.
- `to_string`: Write `n` in base ten, with a leading `-` for negative numbers.

## `abs`

```midnite
fun abs(n : Int) : Int
```

The magnitude of `n`.

Only the smallest `Int` overflows. Use `Checked.abs_int` to handle
that case as a value.

**Example**

```midnite
Int.abs(-42) == 42
```

**Stable** · Since 0.1.0

## `even?`

```midnite
fun even?(n : Int) : Bool
```

Whether the number is divisible by two.

**Example**

```midnite
Int.even?(-4)
Int.even?(0)
```

**Stable** · Since 0.1.0

## `gcd`

```midnite
fun gcd(left : Int, right : Int) : Int
```

The nonnegative greatest common divisor of `left` and `right`.

Two zeros give zero. A result of `2 ^ 63` overflows. Use
`Checked.gcd_int` to handle that case as a value.

**Example**

```midnite
Int.gcd(-18, 24) == 6
Int.gcd(0, -5) == 5
Int.gcd(-9223372036854775808, 12) == 4
```

**Stable** · Since 0.1.0

## `lcm`

```midnite
fun lcm(left : Int, right : Int) : Int
```

The nonnegative least common multiple of `left` and `right`.

A zero on either side gives zero. The common factor is divided out
before multiplying. If the result might overflow, use `Checked.lcm_int`.

**Example**

```midnite
Int.lcm(6, -8) == 24
Int.lcm(0, -9223372036854775808) == 0
```

**Stable** · Since 0.1.0

## `mul_div`

```midnite
fun mul_div(n : Int, ~times : Int, ~over : Int, ~mode : Dec.Rounding) : Int
```

Multiply `n` by `times`, then divide by `over` and round once to an `Int`.

The product is exact even when it doesn't fit in an `Int`. The rounding
modes are the same as for `Dec.round`, but there's no conversion to `Dec`.
A zero divisor or a rounded quotient outside the `Int` range is a runtime
failure. Use `Checked.mul_div_int` to handle either error.

**Example**

```midnite
Int.mul_div(125, ~times = 10, ~over = 100, ~mode = Dec.TiesToEven) == 12
Int.mul_div(125, ~times = 10, ~over = 100, ~mode = Dec.TiesAwayFromZero) == 13
Int.mul_div(9223372036854775807, ~times = 2, ~over = 3, ~mode = Dec.Floor)
  == 6148914691236517204
```

**Stable** · Since 0.1.0

## `odd?`

```midnite
fun odd?(n : Int) : Bool
```

Whether the number is not divisible by two.

**Example**

```midnite
Int.odd?(-3)
not Int.odd?(4)
```

**Stable** · Since 0.1.0

## `to_char`

```midnite
fun to_char(n : Int) : Option<Char>
```

The character with Unicode scalar value `n`, or `None` if invalid.

Valid values run from `0` through `0x10FFFF`, excluding the surrogate
range `0xD800` through `0xDFFF`. `Char.to_int` converts back.

**Example**

```midnite
Int.to_char(97) == Some('a')
Int.to_char(-1) == None
Int.to_char(55296) == None
```

**Stable** · Since 0.1.0

## `to_dec`

```midnite
fun to_dec(n : Int) : Dec
```

Convert `n` to a `Dec` without losing precision.

**Example**

```midnite
Int.to_dec(9007199254740993) |> Dec.to_string() == "9007199254740993.0"
```

**Stable** · Since 0.1.0

## `to_float`

```midnite
fun to_float(n : Int) : Float
```

The nearest `Float` to `n`.

Integers with magnitude greater than `2 ^ 53` can lose precision.
For example, `9007199254740993` rounds to `9007199254740992f64`.

**Example**

```midnite
Int.to_float(3) == 3.0f64
Int.to_float(7) / 2.0f64 == 3.5f64
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(n : Int) : String
```

Write `n` in base ten, with a leading `-` for negative numbers.

**Example**

```midnite
Int.to_string(42) == "42"
Int.to_string(-7) == "-7"
```

**Stable** · Since 0.1.0
