# Float

Binary64 arithmetic, rounding and conversions.

Use a `Float` annotation for floating-point arithmetic. A literal with a
decimal point then rounds to the nearest `Float`, with ties to even.
An integer literal must fit exactly. Use `/.` for a floating-point
quotient, even when both operands are `Float`s.

`Float.approximate` allows rounding. `Int.to_float` and `Rational.to_float`
convert only when the value can be preserved.

- `approximate`: The nearest `Float`, with ties to even. This can round, overflow to infinity or underflow to zero. A `Float` is unchanged.
- `average`: An approximate average, or `None` for an empty list. Sum in the input type before dividing by the count. For `Int` and `Rational` inputs only the final quotient rounds. For an exact average use `List.average`.
- `pow`: An approximate power with a `Float` exponent. For an `Int` exponent use `^`, which preserves the exponent even when it is too large for a `Float`. For finite operands, a negative base and a non-integer exponent give `NaN`.
- `round`: Round to a whole `Float`. Infinities and `NaN` pass through. A zero result keeps the sign of the input.
- `round_to_int`: Round to an `Int` according to `mode`. An infinity or `NaN` gives `None`.
- `to_int`: The same number as an `Int`, or `None` for a fraction, an infinity or `NaN`. To allow rounding, use `Float.round_to_int`.
- `to_rational`: The exact value stored in a finite `Float`, not its decimal spelling. Both signed zeros become zero. An infinity or `NaN` gives `None`.
- `to_string`: The fewest digits that read back as the same finite `Float`, with a decimal point or exponent. Zero keeps its sign. Infinities and `NaN` use their names.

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
