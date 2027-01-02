# Float

Binary64 arithmetic, mathematical functions and conversions.

Write `f64` on a literal, as in `1.34f64`. Use `Float.close?` when
comparing approximations. Angles are in radians. The last digits of
trigonometric functions, `exp` and logarithms can vary by platform.

`Float.to_int` and `Float.to_dec` require an exact conversion. To allow
rounding, use `Float.round_to_int` or `Float.round_to_dec` and write
`import Arithmetic` to choose a rounding mode. All four give `None` if
the result doesn't fit. With `round`, `floor`, `ceiling` and `truncate`
an out-of-range or non-finite result is a runtime failure.

**31 stable** · Since 0.1.0

- `abs`: The magnitude of `x`.
- `acos`: The inverse cosine, from zero to pi.
- `asin`: The inverse sine, from `-pi / 2` to `pi / 2`.
- `atan`: The inverse tangent, from `-pi / 2` to `pi / 2`.
- `atan2`: The angle from the positive x-axis to `(x, y)`, from `-pi` to `pi`.
- `ceiling`: The nearest `Int` at or above `x`.
- `close?`: Whether two values agree within an absolute tolerance.
- `cos`: The cosine of an angle in radians.
- `exp`: The exponential function, with base e.
- `finite?`: Whether `x` is neither infinite nor `NaN`.
- `floor`: The nearest `Int` at or below `x`.
- `hypot`: The length of the hypotenuse given the other two sides.
- `infinite?`: Whether the value is positive or negative infinity.
- `infinity`: Positive infinity.
- `log`: The natural logarithm.
- `log10`: The base-ten logarithm, with the same domain as `Float.log`.
- `log2`: The base-two logarithm, with the same domain as `Float.log`.
- `nan`: Not a number.
- `nan?`: Whether the value is `NaN`.
- `pi`: The nearest `Float` to the ratio of a circle's circumference to its diameter.
- `power`: Raise `base` to a `Float` exponent.
- `round`: Round to the nearest `Int`, with halves away from zero.
- `round_to_dec`: Round the stored binary value once to `places` decimal places.
- `round_to_int`: Round `x` to an `Int`, or return `None` if the result doesn't fit.
- `sin`: The sine of an angle in radians.
- `sqrt`: The square root, keeping the sign of zero.
- `tan`: The tangent of an angle in radians.
- `to_dec`: The stored value as a `Dec`, or `None` if it doesn't fit exactly.
- `to_int`: The same number as an `Int`, if it fits exactly.
- `to_string`: For a finite `Float`, the fewest digits that read back as the same number.
- `truncate`: Drop the fractional part of `x`, rounding towards zero.

## `abs`

```midnite
fun abs(x : Float) : Float
```

The magnitude of `x`.

Both zeros give positive zero. `NaN` stays `NaN`.

**Example**

```midnite
Float.abs(-2.5f64) == 2.5f64
Float.to_string(Float.abs(-0f64)) == "0.0"
```

**Stable** · Since 0.1.0

## `acos`

```midnite
fun acos(x : Float) : Float
```

The inverse cosine, from zero to pi.

Outside `[-1, 1]` the result is `NaN`.

**Example**

```midnite
Float.acos(1) == 0
```

**Stable** · Since 0.1.0

## `asin`

```midnite
fun asin(x : Float) : Float
```

The inverse sine, from `-pi / 2` to `pi / 2`.

Outside `[-1, 1]` the result is `NaN`.

**Example**

```midnite
Float.asin(0) == 0
```

**Stable** · Since 0.1.0

## `atan`

```midnite
fun atan(x : Float) : Float
```

The inverse tangent, from `-pi / 2` to `pi / 2`.

**Example**

```midnite
Float.atan(0) == 0
```

**Stable** · Since 0.1.0

## `atan2`

```midnite
fun atan2(~y : Float, ~x : Float) : Float
```

The angle from the positive x-axis to `(x, y)`, from `-pi` to `pi`.

Unlike `atan(y / x)`, this distinguishes opposite quadrants.

**Example**

```midnite
Float.close?(Float.atan2(~y = 1, ~x = -1), 3 * Float.pi / 4, ~within = 1.0e-15f64)
```

**Stable** · Since 0.1.0

## `ceiling`

```midnite
fun ceiling(x : Float) : Int
```

The nearest `Int` at or above `x`.

This fails at run time for `NaN`, an infinity or a result outside the `Int` range.

**Example**

```midnite
Float.ceiling(2.5f64) == 3
Float.ceiling(-2.5f64) == -2
```

**Stable** · Since 0.1.0

## `close?`

```midnite
fun close?(left : Float, right : Float, ~within : Float) : Bool
```

Whether two values agree within an absolute tolerance.

Give `within` in the same units as the inputs. A negative or non-finite
tolerance always gives `False`. Equal infinities agree. `NaN` never does.

**Example**

```midnite
Float.close?(0.1f64 + 0.2f64, 0.3f64, ~within = 1.0e-15f64)
not Float.close?(1, 1.5f64, ~within = 0.1f64)
```

**Stable** · Since 0.1.0

## `cos`

```midnite
fun cos(angle : Float) : Float
```

The cosine of an angle in radians.

**Example**

```midnite
Float.cos(0) == 1
```

**Stable** · Since 0.1.0

## `exp`

```midnite
fun exp(x : Float) : Float
```

The exponential function, with base e.

**Example**

```midnite
Float.exp(0) == 1
Float.close?(Float.exp(1), 2.71828f64, ~within = 0.00001f64)
```

**Stable** · Since 0.1.0

## `finite?`

```midnite
fun finite?(x : Float) : Bool
```

Whether `x` is neither infinite nor `NaN`.

Both zeros are finite.

**Example**

```midnite
Float.finite?(-0f64)
not Float.finite?(Float.infinity)
```

**Stable** · Since 0.1.0

## `floor`

```midnite
fun floor(x : Float) : Int
```

The nearest `Int` at or below `x`.

This fails at run time for `NaN`, an infinity or a result outside the `Int` range.

**Example**

```midnite
Float.floor(2.5f64) == 2
Float.floor(-2.5f64) == -3
```

**Stable** · Since 0.1.0

## `hypot`

```midnite
fun hypot(left : Float, right : Float) : Float
```

The length of the hypotenuse given the other two sides.

Unlike taking the square root of a sum of squares, this works even
when the squares are too large to fit in a `Float`.

**Example**

```midnite
Float.hypot(3, 4) == 5
Float.finite?(Float.hypot(3.0e200f64, 4.0e200f64))
```

**Stable** · Since 0.1.0

## `infinite?`

```midnite
fun infinite?(x : Float) : Bool
```

Whether the value is positive or negative infinity.

**Example**

```midnite
Float.infinite?(-1f64 / 0)
not Float.infinite?(Float.nan)
```

**Stable** · Since 0.1.0

## `infinity`

```midnite
infinity : Float
```

Positive infinity.

Negate it for negative infinity.

**Example**

```midnite
-Float.infinity == -1f64 / 0
```

**Stable** · Since 0.1.0

## `log`

```midnite
fun log(x : Float) : Float
```

The natural logarithm.

Zero gives negative infinity. A negative input gives `NaN`.

**Example**

```midnite
Float.log(1) == 0
Float.log(0) == -Float.infinity
```

**Stable** · Since 0.1.0

## `log10`

```midnite
fun log10(x : Float) : Float
```

The base-ten logarithm, with the same domain as `Float.log`.

**Example**

```midnite
Float.log10(1000) == 3
```

**Stable** · Since 0.1.0

## `log2`

```midnite
fun log2(x : Float) : Float
```

The base-two logarithm, with the same domain as `Float.log`.

**Example**

```midnite
Float.log2(1024) == 10
```

**Stable** · Since 0.1.0

## `nan`

```midnite
nan : Float
```

Not a number.

Use `Float.nan?` to test for it, not `==`.

**Example**

```midnite
Float.nan /= Float.nan
```

**Stable** · Since 0.1.0

## `nan?`

```midnite
fun nan?(x : Float) : Bool
```

Whether the value is `NaN`.

**Example**

```midnite
Float.nan?(0f64 / 0)
not Float.nan?(1f64 / 0)
```

**Stable** · Since 0.1.0

## `pi`

```midnite
pi : Float
```

The nearest `Float` to the ratio of a circle's circumference to its diameter.

**Example**

```midnite
Float.pi > 3.14f64
```

**Stable** · Since 0.1.0

## `power`

```midnite
fun power(base : Float, ~exponent : Float) : Float
```

Raise `base` to a `Float` exponent.

The power of the stored values rounds once to the nearest `Float`, ties
to even. For an `Int` exponent use `^` instead: converting a large count
to `Float` can change the answer.

A zero exponent or a base of one gives one, even if the other input is
`NaN`. A base of `-1` with either infinite exponent also gives one. A
finite base below zero with a fractional exponent gives `NaN`.

**Example**

```midnite
Float.power(4.0f64, ~exponent = 0.5f64) == 2.0f64
Float.power(1, ~exponent = Float.nan) == 1
```

**Stable** · Since 0.1.0

## `round`

```midnite
fun round(x : Float) : Int
```

Round to the nearest `Int`, with halves away from zero.

This fails at run time for `NaN`, an infinity or a result outside the
`Int` range. For an exact conversion without rounding, use `Float.to_int`.

**Example**

```midnite
Float.round(2.4f64) == 2
Float.round(2.5f64) == 3
Float.round(-2.5f64) == -3
```

**Stable** · Since 0.1.0

## `round_to_dec`

```midnite
fun round_to_dec(x : Float, ~places : Int, ~mode : Arithmetic.Rounding) : Option<Dec>
```

Round the stored binary value once to `places` decimal places.

`2.675f64` is just below `2.675`, even though `Float.to_string` writes
`"2.675"`. To round the original decimal digits instead, read them with
`String.to_dec` and use `Dec.round`.

A count outside `0` through `18`, a non-finite `x` or a rounded result
outside the `Dec` range gives `None`.

**Example**

```midnite
Float.round_to_dec(0.1f64, ~places = 2, ~mode = Arithmetic.TiesToEven)
  == Some(0.1)
Float.round_to_dec(2.675f64, ~places = 2, ~mode = Arithmetic.TiesToEven)
  == Some(2.67)
Dec.round(2.675, ~places = 2, ~mode = Arithmetic.TiesToEven) == 2.68
```

**Stable** · Since 0.1.0

## `round_to_int`

```midnite
fun round_to_int(x : Float, ~mode : Arithmetic.Rounding) : Option<Int>
```

Round `x` to an `Int`, or return `None` if the result doesn't fit.

Round the stored binary value using `mode`. `Arithmetic.TiesAwayFromZero`
gives the same answers as `Float.round`. An infinity or `NaN` gives
`None` in every mode.

**Example**

```midnite
Float.round_to_int(-2.5f64, ~mode = Arithmetic.TiesToEven) == Some(-2)
Float.round_to_int(-2.5f64, ~mode = Arithmetic.Floor) == Some(-3)
Float.round_to_int(Float.infinity, ~mode = Arithmetic.Truncate) == None
```

**Stable** · Since 0.1.0

## `sin`

```midnite
fun sin(angle : Float) : Float
```

The sine of an angle in radians.

**Example**

```midnite
Float.close?(Float.sin(Float.pi / 6), 0.5f64, ~within = 1.0e-15f64)
```

**Stable** · Since 0.1.0

## `sqrt`

```midnite
fun sqrt(x : Float) : Float
```

The square root, keeping the sign of zero.

A negative input gives `NaN`.

**Example**

```midnite
Float.sqrt(9) == 3
Float.nan?(Float.sqrt(-1))
```

**Stable** · Since 0.1.0

## `tan`

```midnite
fun tan(angle : Float) : Float
```

The tangent of an angle in radians.

**Example**

```midnite
Float.close?(Float.tan(Float.pi / 4), 1, ~within = 1.0e-15f64)
```

**Stable** · Since 0.1.0

## `to_dec`

```midnite
fun to_dec(x : Float) : Option<Dec>
```

The stored value as a `Dec`, or `None` if it doesn't fit exactly.

This converts the binary value, not its shortest spelling. For example,
`0.1f64` is slightly larger than a tenth and needs more than 18 places.
To allow rounding, use `Float.round_to_dec`. To read decimal input
exactly, use `String.to_dec` on the original digits.

**Example**

```midnite
Float.to_dec(0.125f64) == Some(0.125)
Float.to_dec(0.1f64) == None
Float.to_dec(Float.infinity) == None
```

**Stable** · Since 0.1.0

## `to_int`

```midnite
fun to_int(x : Float) : Option<Int>
```

The same number as an `Int`, if it fits exactly.

A fraction, an infinity, `NaN` or a number outside the `Int` range
gives `None`. Both zeros give `Some(0)`. To allow rounding, use
`Float.round_to_int`.

**Example**

```midnite
Float.to_int(3f64) == Some(3)
Float.to_int(2.5f64) == None
Float.to_int(Int.to_float(9223372036854775807)) == None
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(x : Float) : String
```

For a finite `Float`, the fewest digits that read back as the same number.

The result has a decimal point or an exponent and keeps the sign of zero.
Infinities and `NaN` use their names.

**Example**

```midnite
Float.to_string(2.0f64) == "2.0"
Float.to_string(-0f64) == "-0.0"
Float.to_string(-0.5f64) == "-0.5"
Float.to_string(0.1f64 + 0.2f64) == "0.30000000000000004"
```

**Stable** · Since 0.1.0

## `truncate`

```midnite
fun truncate(x : Float) : Int
```

Drop the fractional part of `x`, rounding towards zero.

This fails at run time for `NaN`, an infinity or a result outside the `Int` range.

**Example**

```midnite
Float.truncate(2.5f64) == 2
Float.truncate(-2.5f64) == -2
```

**Stable** · Since 0.1.0
