# Float

Binary64 arithmetic, mathematical functions and conversions.

Write `f64` on a literal, as in `1.34f64`. Use `Float.close?` when
comparing approximations. Angles are in radians. The last digits of
trigonometric functions, `exp` and logarithms can vary by platform.

`Float.to_int` and `Float.to_dec` return `None` if the value cannot be
preserved. `round`, `floor`, `ceiling` and `truncate` stop the program
if the result is not a finite number in the `Int` range.

- `abs`: The magnitude. Both zeros give positive zero. `NaN` stays `NaN`.
- `acos`: The inverse cosine, from zero to pi. Outside `[-1, 1]` the result is `NaN`.
- `asin`: The inverse sine, from `-pi / 2` to `pi / 2`. Outside `[-1, 1]` the result is `NaN`.
- `atan`: The inverse tangent, from `-pi / 2` to `pi / 2`.
- `atan2`: The angle from the positive x-axis to `(x, y)`, from `-pi` to `pi`. Unlike `atan(y / x)` this distinguishes opposite quadrants.
- `ceiling`: The nearest `Int` at or above the number.
- `close?`: Whether two values agree within an absolute tolerance, in the same units as the inputs. A negative or non-finite tolerance always gives `False`. Equal infinities agree. `NaN` never does.
- `cos`: The cosine of an angle in radians.
- `exp`: The exponential function, with base e.
- `finite?`: Whether the value is neither infinite nor `NaN`. Both zeros are finite.
- `floor`: The nearest `Int` at or below the number.
- `hypot`: The length of the hypotenuse given the other two sides. Unlike taking the square root of a sum of squares, the squares need not fit in a `Float`.
- `infinite?`: Whether the value is positive or negative infinity.
- `infinity`: Positive infinity. Negate it for negative infinity.
- `log`: The natural logarithm. Zero gives negative infinity, a negative input `NaN`.
- `log10`: The base-ten logarithm, with the same domain as `Float.log`.
- `log2`: The base-two logarithm, with the same domain as `Float.log`.
- `nan`: Not a number. Use `Float.nan?` to test for it, not `==`.
- `nan?`: Whether the value is `NaN`.
- `pi`: The nearest `Float` to the ratio of a circle's circumference to its diameter.
- `power`: Raise `base` to a `Float` exponent. The power of the stored values rounds once to the nearest `Float`, ties to even. For an `Int` exponent use `^` instead: converting a large count to `Float` can change the answer.
- `round`: The nearest `Int`. Halves go away from zero.
- `sin`: The sine of an angle in radians.
- `sqrt`: The square root, keeping the sign of zero. A negative input gives `NaN`.
- `tan`: The tangent of an angle in radians.
- `to_dec`: The exact stored value as a `Dec`, or `None` if it doesn't fit exactly. This converts the binary value, not its shortest spelling. For example, `0.1f64` is slightly larger than a tenth and needs more than 18 places. To read decimal input exactly, use `String.to_dec` on the original digits.
- `to_int`: The same number as an `Int`, or `None` for a fraction, an infinity, `NaN` or a number outside the `Int` range. Both zeros give `Some(0)`.
- `to_string`: For a finite `Float`, the fewest digits that read back as the same number, with a decimal point or an exponent. Keep the sign of zero. Infinities and `NaN` use their names.
- `truncate`: The number without its fraction.

## `abs`

```midnite
fun abs(x : Float) : Float
```

The magnitude. Both zeros give positive zero. `NaN` stays `NaN`.

```
Float.abs(-2.5f64) == 2.5f64
Float.to_string(Float.abs(-0f64)) == "0.0"
```

## `acos`

```midnite
fun acos(x : Float) : Float
```

The inverse cosine, from zero to pi. Outside `[-1, 1]` the result is `NaN`.

```
Float.acos(1) == 0
```

## `asin`

```midnite
fun asin(x : Float) : Float
```

The inverse sine, from `-pi / 2` to `pi / 2`. Outside `[-1, 1]` the result is `NaN`.

```
Float.asin(0) == 0
```

## `atan`

```midnite
fun atan(x : Float) : Float
```

The inverse tangent, from `-pi / 2` to `pi / 2`.

```
Float.atan(0) == 0
```

## `atan2`

```midnite
fun atan2(~y : Float, ~x : Float) : Float
```

The angle from the positive x-axis to `(x, y)`, from `-pi` to `pi`.
Unlike `atan(y / x)` this distinguishes opposite quadrants.

```
Float.close?(Float.atan2(~y = 1, ~x = -1), 3 * Float.pi / 4, ~within = 1.0e-15f64)
```

## `ceiling`

```midnite
fun ceiling(x : Float) : Int
```

The nearest `Int` at or above the number.

```
Float.ceiling(2.5f64) == 3
Float.ceiling(-2.5f64) == -2
```

## `close?`

```midnite
fun close?(left : Float, right : Float, ~within : Float) : Bool
```

Whether two values agree within an absolute tolerance, in the same units
as the inputs. A negative or non-finite tolerance always gives `False`.
Equal infinities agree. `NaN` never does.

```
Float.close?(0.1f64 + 0.2f64, 0.3f64, ~within = 1.0e-15f64)
not Float.close?(1, 1.5f64, ~within = 0.1f64)
```

## `cos`

```midnite
fun cos(angle : Float) : Float
```

The cosine of an angle in radians.

```
Float.cos(0) == 1
```

## `exp`

```midnite
fun exp(x : Float) : Float
```

The exponential function, with base e.

```
Float.exp(0) == 1
Float.close?(Float.exp(1), 2.71828f64, ~within = 0.00001f64)
```

## `finite?`

```midnite
fun finite?(x : Float) : Bool
```

Whether the value is neither infinite nor `NaN`. Both zeros are finite.

```
Float.finite?(-0f64)
not Float.finite?(Float.infinity)
```

## `floor`

```midnite
fun floor(x : Float) : Int
```

The nearest `Int` at or below the number.

```
Float.floor(2.5f64) == 2
Float.floor(-2.5f64) == -3
```

## `hypot`

```midnite
fun hypot(left : Float, right : Float) : Float
```

The length of the hypotenuse given the other two sides. Unlike taking
the square root of a sum of squares, the squares need not fit in a `Float`.

```
Float.hypot(3, 4) == 5
Float.finite?(Float.hypot(3.0e200f64, 4.0e200f64))
```

## `infinite?`

```midnite
fun infinite?(x : Float) : Bool
```

Whether the value is positive or negative infinity.

```
Float.infinite?(-1f64 / 0)
not Float.infinite?(Float.nan)
```

## `infinity`

```midnite
infinity : Float
```

Positive infinity. Negate it for negative infinity.

```
-Float.infinity == -1f64 / 0
```

## `log`

```midnite
fun log(x : Float) : Float
```

The natural logarithm. Zero gives negative infinity, a negative input `NaN`.

```
Float.log(1) == 0
Float.log(0) == -Float.infinity
```

## `log10`

```midnite
fun log10(x : Float) : Float
```

The base-ten logarithm, with the same domain as `Float.log`.

```
Float.log10(1000) == 3
```

## `log2`

```midnite
fun log2(x : Float) : Float
```

The base-two logarithm, with the same domain as `Float.log`.

```
Float.log2(1024) == 10
```

## `nan`

```midnite
nan : Float
```

Not a number. Use `Float.nan?` to test for it, not `==`.

```
Float.nan /= Float.nan
```

## `nan?`

```midnite
fun nan?(x : Float) : Bool
```

Whether the value is `NaN`.

```
Float.nan?(0f64 / 0)
not Float.nan?(1f64 / 0)
```

## `pi`

```midnite
pi : Float
```

The nearest `Float` to the ratio of a circle's circumference to its diameter.

```
Float.pi > 3.14f64
```

## `power`

```midnite
fun power(base : Float, ~exponent : Float) : Float
```

Raise `base` to a `Float` exponent. The power of the stored values rounds
once to the nearest `Float`, ties to even. For an `Int` exponent use `^`
instead: converting a large count to `Float` can change the answer.

A zero exponent or a base of one gives one, even if the other input is
`NaN`. A base of `-1` with either infinite exponent also gives one. A
finite base below zero with a fractional exponent gives `NaN`.

```
Float.power(4.0f64, ~exponent = 0.5f64) == 2.0f64
Float.power(1, ~exponent = Float.nan) == 1
```

## `round`

```midnite
fun round(x : Float) : Int
```

The nearest `Int`. Halves go away from zero.

```
Float.round(2.4f64) == 2
Float.round(2.5f64) == 3
Float.round(-2.5f64) == -3
```

## `sin`

```midnite
fun sin(angle : Float) : Float
```

The sine of an angle in radians.

```
Float.close?(Float.sin(Float.pi / 6), 0.5f64, ~within = 1.0e-15f64)
```

## `sqrt`

```midnite
fun sqrt(x : Float) : Float
```

The square root, keeping the sign of zero. A negative input gives `NaN`.

```
Float.sqrt(9) == 3
Float.nan?(Float.sqrt(-1))
```

## `tan`

```midnite
fun tan(angle : Float) : Float
```

The tangent of an angle in radians.

```
Float.close?(Float.tan(Float.pi / 4), 1, ~within = 1.0e-15f64)
```

## `to_dec`

```midnite
fun to_dec(x : Float) : Option<Dec>
```

The exact stored value as a `Dec`, or `None` if it doesn't fit exactly.
This converts the binary value, not its shortest spelling. For example,
`0.1f64` is slightly larger than a tenth and needs more than 18 places.
To read decimal input exactly, use `String.to_dec` on the original digits.

```
Float.to_dec(0.125f64) == Some(0.125)
Float.to_dec(0.1f64) == None
Float.to_dec(Float.infinity) == None
```

## `to_int`

```midnite
fun to_int(x : Float) : Option<Int>
```

The same number as an `Int`, or `None` for a fraction, an infinity,
`NaN` or a number outside the `Int` range. Both zeros give `Some(0)`.

```
Float.to_int(3f64) == Some(3)
Float.to_int(2.5f64) == None
Float.to_int(Int.to_float(9223372036854775807)) == None
```

## `to_string`

```midnite
fun to_string(x : Float) : String
```

For a finite `Float`, the fewest digits that read back as the same
number, with a decimal point or an exponent. Keep the sign of zero.
Infinities and `NaN` use their names.

```
Float.to_string(2.0f64) == "2.0"
Float.to_string(-0f64) == "-0.0"
Float.to_string(-0.5f64) == "-0.5"
Float.to_string(0.1f64 + 0.2f64) == "0.30000000000000004"
```

## `truncate`

```midnite
fun truncate(x : Float) : Int
```

The number without its fraction.

```
Float.truncate(2.5f64) == 2
Float.truncate(-2.5f64) == -2
```
