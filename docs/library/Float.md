# Float

Binary64 arithmetic, mathematical functions, rounding and conversions.

Use a `Float` annotation for floating-point arithmetic. A literal with a
decimal point then rounds to the nearest `Float`, with ties to even.
An integer literal must fit exactly. Use `/.` for a floating-point
quotient, even when both operands are `Float`s.

`Float.approximate` allows rounding. `Int.to_float` and `Rational.to_float`
convert only when the value can be preserved.

Angles are in radians. Transcendental functions are approximations:
their last digits can vary across platforms.

- `acos`: The inverse cosine, from zero to pi. Outside `[-1, 1]` the result is `NaN`.
- `approximate`: The nearest `Float`, with ties to even. This can round, overflow to infinity or underflow to zero. A `Float` is unchanged.
- `asin`: The inverse sine, from `-pi / 2` to `pi / 2`. Outside `[-1, 1]` the result is `NaN`.
- `atan`: The inverse tangent, from `-pi / 2` to `pi / 2`.
- `atan2`: The angle from the positive x-axis to the point `(x, y)`, from `-pi` to `pi`. Unlike `atan(y /. x)` this distinguishes opposite quadrants.
- `average`: An approximate average, or `None` for an empty list. Sum in the input type before dividing by the count. For `Int` and `Rational` inputs only the final quotient rounds. For an exact average use `List.average`.
- `close?`: Whether two values agree within an absolute tolerance, in the same units as the inputs. Give a finite, nonnegative tolerance; otherwise the answer is `False`. Equal infinities agree. `NaN` never does.
- `cos`: The cosine of an angle in radians.
- `exp`: The exponential function, with base e.
- `finite?`: Whether the value is neither infinite nor `NaN`. Both zeros are finite.
- `format`: Fixed-place text as in `Rational.format`, rounding the stored binary value, not its shortest decimal spelling. Keep the sign of a rounded zero. Infinities and `NaN` use their names.
- `infinite?`: Whether the value is positive or negative infinity.
- `infinity`: Positive infinity. Negate it for negative infinity.
- `log`: The natural logarithm. Zero gives negative infinity, a negative input `NaN`.
- `nan`: A value that is not a number. Use `Float.nan?` rather than `==` to test for it.
- `nan?`: Whether the value is `NaN`.
- `pi`: The nearest `Float` to the ratio of a circle's circumference to its diameter.
- `pow`: An approximate power with a `Float` exponent. For an `Int` exponent use `^`, which preserves the exponent even when it is too large for a `Float`. For finite operands, a negative base and a non-integer exponent give `NaN`.
- `round`: Round to a whole `Float`. Infinities and `NaN` pass through. A zero result keeps the sign of the input.
- `round_to_int`: Round to an `Int` according to `mode`. An infinity or `NaN` gives `None`.
- `sin`: The sine of an angle in radians.
- `sqrt`: The square root, keeping the sign of zero. A negative input gives `NaN`.
- `tan`: The tangent of an angle in radians.
- `to_int`: The same number as an `Int`, or `None` for a fraction, an infinity or `NaN`. To allow rounding, use `Float.round_to_int`.
- `to_rational`: The exact value stored in a finite `Float`, not its decimal spelling. Both signed zeros become zero. An infinity or `NaN` gives `None`.
- `to_string`: The fewest digits that read back as the same finite `Float`, with a decimal point or exponent. Zero keeps its sign. Infinities and `NaN` use their names.

## `acos`

```midnite
fun acos(x : Float) : Float
```

The inverse cosine, from zero to pi. Outside `[-1, 1]` the result is `NaN`.

```
Float.acos(1) == 0
```

## `approximate`

```midnite
fun approximate(x : a) : Float where a : Numeric
```

The nearest `Float`, with ties to even. This can round, overflow to
infinity or underflow to zero. A `Float` is unchanged.

```
Float.approximate(1 / 3) == 1 /. 3
Float.approximate(9007199254740993) == 9007199254740992
Float.approximate(10 ^ 400) == 1 /. 0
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

The angle from the positive x-axis to the point `(x, y)`, from `-pi`
to `pi`. Unlike `atan(y /. x)` this distinguishes opposite quadrants.

```
Float.close?(Float.atan2(~y = 1, ~x = -1), 3 * Float.pi /. 4, ~within = 1.0e-15)
```

## `average`

```midnite
fun average(list : List<a>) : Option<Float> where a : Numeric
```

An approximate average, or `None` for an empty list. Sum in the input
type before dividing by the count. For `Int` and `Rational` inputs only
the final quotient rounds. For an exact average use `List.average`.

```
Float.average([1, 2, 2]) == Some(5 /. 3)
Float.average([1 /. 4, 3 /. 4]) == Some(0.5)
Float.average([]) == None
```

## `close?`

```midnite
fun close?(left : Float, right : Float, ~within : Float) : Bool
```

Whether two values agree within an absolute tolerance, in the same
units as the inputs. Give a finite, nonnegative tolerance; otherwise
the answer is `False`. Equal infinities agree. `NaN` never does.

```
Float.close?(0.1 + 0.2, 0.3, ~within = 1.0e-15)
not Float.close?(1, 1.5, ~within = 0.1)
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
Float.close?(Float.exp(1), 2.71828, ~within = 0.00001)
```

## `finite?`

```midnite
fun finite?(x : Float) : Bool
```

Whether the value is neither infinite nor `NaN`. Both zeros are finite.

```
Float.finite?(-0.0)
not Float.finite?(Float.infinity)
```

## `format`

```midnite
fun format(x : Float, ~places : Int, ~mode : Rounding.Mode) : String
```

Fixed-place text as in `Rational.format`, rounding the stored binary
value, not its shortest decimal spelling. Keep the sign of a rounded
zero. Infinities and `NaN` use their names.

```
Float.format(2.675, ~places = 2, ~mode = Rounding.NearestEven) == "2.67"
Float.format(-0.0, ~places = 2, ~mode = Rounding.Floor) == "-0.00"
Float.format(1234, ~places = -2, ~mode = Rounding.Ceiling) == "1300"
```

## `infinite?`

```midnite
fun infinite?(x : Float) : Bool
```

Whether the value is positive or negative infinity.

```
Float.infinite?(-1 /. 0)
not Float.infinite?(Float.nan)
```

## `infinity`

```midnite
infinity : Float
```

Positive infinity. Negate it for negative infinity.

```
-Float.infinity == -1 /. 0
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

## `nan`

```midnite
nan : Float
```

A value that is not a number. Use `Float.nan?` rather than `==` to test for it.

```
Float.nan /= Float.nan
```

## `nan?`

```midnite
fun nan?(x : Float) : Bool
```

Whether the value is `NaN`.

```
Float.nan?(0 /. 0)
not Float.nan?(1 /. 0)
```

## `pi`

```midnite
pi : Float
```

The nearest `Float` to the ratio of a circle's circumference to its diameter.

```
Float.pi > 3.14
```

## `pow`

```midnite
fun pow(base : Float, ~exponent : Float) : Float
```

An approximate power with a `Float` exponent. For an `Int` exponent use
`^`, which preserves the exponent even when it is too large for a `Float`.
For finite operands, a negative base and a non-integer exponent give `NaN`.

```
Float.pow(4, ~exponent = 0.5) == 2
Float.pow(2, ~exponent = -3) == 0.125
```

## `round`

```midnite
fun round(x : Float, ~mode : Rounding.Mode) : Float
```

Round to a whole `Float`. Infinities and `NaN` pass through. A zero
result keeps the sign of the input.

```
Float.round(2.5, ~mode = Rounding.NearestEven) == 2.0
Float.round(-2.5, ~mode = Rounding.Floor) == -3.0
Float.round(-2.5, ~mode = Rounding.Ceiling) == -2.0
Float.round(1 /. 0, ~mode = Rounding.Floor) == 1 /. 0
```

## `round_to_int`

```midnite
fun round_to_int(x : Float, ~mode : Rounding.Mode) : Option<Int>
```

Round to an `Int` according to `mode`. An infinity or `NaN` gives `None`.

```
Float.round_to_int(2.5, ~mode = Rounding.NearestEven) == Some(2)
Float.round_to_int(-2.5, ~mode = Rounding.NearestAway) == Some(-3)
Float.round_to_int(1 /. 0, ~mode = Rounding.Truncate) == None
```

## `sin`

```midnite
fun sin(angle : Float) : Float
```

The sine of an angle in radians.

```
Float.close?(Float.sin(Float.pi /. 6), 0.5, ~within = 1.0e-15)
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
Float.close?(Float.tan(Float.pi /. 4), 1, ~within = 1.0e-15)
```

## `to_int`

```midnite
fun to_int(x : Float) : Option<Int>
```

The same number as an `Int`, or `None` for a fraction, an infinity or
`NaN`. To allow rounding, use `Float.round_to_int`.

```
Float.to_int(1.0e20) == Some(100000000000000000000)
Float.to_int(2.5) == None
Float.to_int(0 /. 0) == None
```

## `to_rational`

```midnite
fun to_rational(x : Float) : Option<Rational>
```

The exact value stored in a finite `Float`, not its decimal spelling.
Both signed zeros become zero. An infinity or `NaN` gives `None`.

```
Float.to_rational(0.1) == Some(3602879701896397 / 36028797018963968)
Float.to_rational(-0.0) == Some(0)
Float.to_rational(1 /. 0) == None
```

## `to_string`

```midnite
fun to_string(x : Float) : String
```

The fewest digits that read back as the same finite `Float`, with a
decimal point or exponent. Zero keeps its sign. Infinities and `NaN`
use their names.

```
Float.to_string(2.0) == "2.0"
Float.to_string(-0.0) == "-0.0"
Float.to_string(-0.5) == "-0.5"
Float.to_string(0.1 + 0.2) == "0.30000000000000004"
```
