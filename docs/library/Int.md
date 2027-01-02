# Int

Signed 64-bit integers, common factors and conversions.

Use `+`, `-`, `*`, `div`, `mod` and `^` for arithmetic. Every result
must fit between `-9223372036854775808` and `9223372036854775807`,
inclusive. Overflow is a runtime failure. For operations on bits,
write `import Bitwise`.

To handle errors as values, use the `try_` functions, such as
`Int.try_add` instead of `+`. They return a `Result` for that step,
not for the evaluation of its arguments. Write `import Arithmetic`
to match an `Arithmetic.Error` or choose a rounding mode for `Int.mul_div`.

**22 stable** · Since 0.1.0

- `abs`: The magnitude of `n`.
- `even?`: Whether the number is divisible by two.
- `gcd`: The nonnegative greatest common divisor of `left` and `right`.
- `lcm`: The nonnegative least common multiple of `left` and `right`.
- `mul_div`: Multiply `left` by `right`, then divide by `over` and round once to an `Int`.
- `odd?`: Whether the number is not divisible by two.
- `to_char`: The character with Unicode scalar value `n`, or `None` if invalid.
- `to_dec`: Convert `n` to a `Dec` without losing precision.
- `to_float`: The nearest `Float` to `n`.
- `to_string`: Write `n` in base ten, with a leading `-` for negative numbers.
- `try_abs`: The magnitude of `n`, or `Err(Arithmetic.Overflow)` for the smallest `Int`.
- `try_add`: The sum `left + right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.
- `try_divide`: Divide `left` by `right`, rounding down as with `div`.
- `try_gcd`: The nonnegative greatest common divisor, or `Err(Arithmetic.Overflow)`.
- `try_lcm`: The nonnegative least common multiple, or `Err(Arithmetic.Overflow)`.
- `try_mul_div`: Divide the exact product of `left` and `right` by `over`, as in `Int.mul_div`.
- `try_multiply`: The product `left * right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.
- `try_negate`: Negate `n`, or return `Err(Arithmetic.Overflow)` for the smallest `Int`.
- `try_power`: Raise `base` to a nonnegative integer power.
- `try_remainder`: The remainder of `left mod right`, or `Err(Arithmetic.DivisionByZero)`.
- `try_subtract`: The difference `left - right`, or `Err(Arithmetic.Overflow)`.
- `try_sum`: Add integers from left to right, starting at `0`.

## `abs`

```midnite
fun abs(n : Int) : Int
```

The magnitude of `n`.

Only the smallest `Int` overflows. Use `Int.try_abs` to handle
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
`Int.try_gcd` to handle that case as a value.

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
before multiplying. If the result might overflow, use `Int.try_lcm`.

**Example**

```midnite
Int.lcm(6, -8) == 24
Int.lcm(0, -9223372036854775808) == 0
```

**Stable** · Since 0.1.0

## `mul_div`

```midnite
fun mul_div(left : Int, right : Int, ~over : Int, ~mode : Arithmetic.Rounding) : Int
```

Multiply `left` by `right`, then divide by `over` and round once to an `Int`.

The product is exact even when it doesn't fit in an `Int`. Choose an
`Arithmetic.Rounding` mode for the quotient. There's no conversion to
`Dec` or `Float`. A zero divisor or a rounded quotient outside the `Int`
range is a runtime failure. Use `Int.try_mul_div` to handle either error.

**Example**

```midnite
Int.mul_div(125, 10, ~over = 100, ~mode = Arithmetic.TiesToEven) == 12
Int.mul_div(125, 10, ~over = 100, ~mode = Arithmetic.TiesAwayFromZero) == 13
Int.mul_div(9223372036854775807, 2, ~over = 3, ~mode = Arithmetic.Floor)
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

## `try_abs`

```midnite
fun try_abs(n : Int) : Result<Int, Arithmetic.Error>
```

The magnitude of `n`, or `Err(Arithmetic.Overflow)` for the smallest `Int`.

**Example**

```midnite
Int.try_abs(-9223372036854775808) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_add`

```midnite
fun try_add(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The sum `left + right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.

**Example**

```midnite
Int.try_add(9223372036854775807, 1) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_divide`

```midnite
fun try_divide(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

Divide `left` by `right`, rounding down as with `div`.

A zero divisor gives `Err(Arithmetic.DivisionByZero)`. Dividing the
smallest `Int` by `-1` gives `Err(Arithmetic.Overflow)`.

**Example**

```midnite
Int.try_divide(-7, 2) == Ok(-4)
Int.try_divide(1, 0) == Err(Arithmetic.DivisionByZero)
```

**Stable** · Since 0.1.0

## `try_gcd`

```midnite
fun try_gcd(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The nonnegative greatest common divisor, or `Err(Arithmetic.Overflow)`.

Two zeros give zero. Only a result of `2 ^ 63` overflows.

**Example**

```midnite
Int.try_gcd(-9223372036854775808, 0) == Err(Arithmetic.Overflow)
Int.try_gcd(-9223372036854775808, -1) == Ok(1)
```

**Stable** · Since 0.1.0

## `try_lcm`

```midnite
fun try_lcm(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The nonnegative least common multiple, or `Err(Arithmetic.Overflow)`.

A zero on either side gives zero.

**Example**

```midnite
Int.try_lcm(9223372036854775807, 2) == Err(Arithmetic.Overflow)
Int.try_lcm(-6, 8) == Ok(24)
```

**Stable** · Since 0.1.0

## `try_mul_div`

```midnite
fun try_mul_div(left : Int, right : Int, ~over : Int, ~mode : Arithmetic.Rounding) : Result<Int, Arithmetic.Error>
```

Divide the exact product of `left` and `right` by `over`, as in `Int.mul_div`.

A zero divisor gives `Err(Arithmetic.DivisionByZero)`. Only the quotient
rounded using `mode` needs to fit in an `Int`. Otherwise return
`Err(Arithmetic.Overflow)`.

**Example**

```midnite
Int.try_mul_div(9223372036854775807, 2, ~over = 2, ~mode = Arithmetic.Floor)
  == Ok(9223372036854775807)
Int.try_mul_div(10, 3, ~over = 0, ~mode = Arithmetic.Ceiling)
  == Err(Arithmetic.DivisionByZero)
```

**Stable** · Since 0.1.0

## `try_multiply`

```midnite
fun try_multiply(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The product `left * right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.

**Example**

```midnite
Int.try_multiply(-9223372036854775808, -1) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_negate`

```midnite
fun try_negate(n : Int) : Result<Int, Arithmetic.Error>
```

Negate `n`, or return `Err(Arithmetic.Overflow)` for the smallest `Int`.

**Example**

```midnite
Int.try_negate(-9223372036854775808) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_power`

```midnite
fun try_power(base : Int, ~exponent : Int) : Result<Int, Arithmetic.Error>
```

Raise `base` to a nonnegative integer power.

A zero exponent gives one. A negative exponent gives
`Err(Arithmetic.NegativeExponent)`. If the power doesn't fit,
the result is `Err(Arithmetic.Overflow)`.

**Example**

```midnite
Int.try_power(-2, ~exponent = 63) == Ok(-9223372036854775808)
Int.try_power(2, ~exponent = -1) == Err(Arithmetic.NegativeExponent)
```

**Stable** · Since 0.1.0

## `try_remainder`

```midnite
fun try_remainder(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The remainder of `left mod right`, or `Err(Arithmetic.DivisionByZero)`.

A nonzero remainder has the divisor's sign. The quotient need not fit.

**Example**

```midnite
Int.try_remainder(-7, 2) == Ok(1)
Int.try_remainder(-9223372036854775808, -1) == Ok(0)
```

**Stable** · Since 0.1.0

## `try_subtract`

```midnite
fun try_subtract(left : Int, right : Int) : Result<Int, Arithmetic.Error>
```

The difference `left - right`, or `Err(Arithmetic.Overflow)`.

Only the difference must fit, not `-right`.

**Example**

```midnite
Int.try_subtract(-1, -9223372036854775808) == Ok(9223372036854775807)
```

**Stable** · Since 0.1.0

## `try_sum`

```midnite
fun try_sum(list : List<Int>) : Result<Int, Arithmetic.Error>
```

Add integers from left to right, starting at `0`.

Return `Err(Arithmetic.Overflow)` at the first running total that
doesn't fit, even if the final sum would fit.

**Example**

```midnite
Int.try_sum([]) == Ok(0)
Int.try_sum([45, 30, 15]) == Ok(90)
Int.try_sum([9223372036854775807, 1, -1]) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0
