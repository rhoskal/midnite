# Dec

Fixed-point decimal numbers with 18 places after the point.

A `Dec` is a signed 128-bit count of steps of 0.000000000000000001.
A point gives an exact decimal literal. Use `Int.to_dec` for an `Int`
and `String.to_dec` to read digits without passing through a `Float`.
`*` and `/` each round to the nearest step, ties to even. To round
`a * b / c` just once, use `Dec.mul_div`. Each result must fit.

To handle errors as values, use the `try_` functions, such as
`Dec.try_multiply` instead of `*`. They return a `Result` for that step,
not for the evaluation of its arguments. Write `import Arithmetic`
to match a particular `Arithmetic.Error`.

**Example**

```midnite
0.1 + 0.2 == 0.3
19.99 * 3 == 59.97
1.0 / 3 * 3 == 0.999999999999999999
```

**19 stable** · Since 0.1.0

- `Rounding`: How to choose between neighbouring values when rounding.
- `abs`: The magnitude of `n`.
- `format`: Write `n` with exactly `places` digits after the decimal point.
- `mul_div`: Round `left * right / over` once, directly to `places` decimal places.
- `round`: Round `n` to `places` digits after the decimal point using `mode`.
- `to_float`: The nearest `Float`, rounding once, with ties to even.
- `to_int`: The same value as an `Int`, if it fits exactly.
- `to_string`: The exact decimal digits of `n`.
- `try_abs`: The magnitude of `n`, or `Err(Arithmetic.Overflow)` for the smallest `Dec`.
- `try_add`: The exact sum `left + right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.
- `try_divide`: Divide, rounding once to 18 decimal places, nearest with ties to even.
- `try_format`: Write `n` with a fixed number of decimal places, as in `Dec.format`.
- `try_mul_div`: Round `left * right / over` once, as in `Dec.mul_div`.
- `try_multiply`: Multiply, rounding once to 18 decimal places, nearest with ties to even.
- `try_negate`: Negate `n`, or return `Err(Arithmetic.Overflow)` for the smallest `Dec`.
- `try_power`: Raise a decimal `base` to an integer power.
- `try_round`: Round `n` to `places` decimal places using `mode`, as in `Dec.round`.
- `try_subtract`: The exact difference `left - right`, or `Err(Arithmetic.Overflow)`.
- `try_sum`: Add decimals from left to right, starting at `0.0`.

## `Rounding`

```midnite
type Rounding =
  | TiesToEven
  | TiesAwayFromZero
  | Floor
  | Ceiling
  | Truncate
# derives Eq
```

How to choose between neighbouring values when rounding.

`Dec.round`, `Dec.format`, `Dec.mul_div`, `Int.mul_div`,
`Float.round_to_int` and `Float.round_to_dec` use the same rules.

`TiesToEven` and `TiesAwayFromZero` choose the nearest value. When
exactly halfway, choose the neighbour with an even last digit or the
one farther from zero, respectively.

`Floor` rounds towards negative infinity, `Ceiling` towards positive
infinity and `Truncate` towards zero. Exact values stay unchanged.

**Example**

```midnite
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == -3.0
Dec.round(-1.21, ~places = 1, ~mode = Dec.Floor) == -1.3
Dec.round(1.21, ~places = 1, ~mode = Dec.Ceiling) == 1.3
Dec.round(-1.29, ~places = 1, ~mode = Dec.Truncate) == -1.2
```

**Stable** · Since 0.1.0

## `abs`

```midnite
fun abs(n : Dec) : Dec
```

The magnitude of `n`.

Only the smallest `Dec` overflows. Use `Dec.try_abs` to handle
that case as a value.

**Example**

```midnite
Dec.abs(-1.25) == 1.25
Dec.abs(-1.0e-18) == 1.0e-18
```

**Stable** · Since 0.1.0

## `format`

```midnite
fun format(n : Dec, ~places : Int, ~mode : Rounding) : String
```

Write `n` with exactly `places` digits after the decimal point.

Round as in `Dec.round`, keeping trailing zeros. With zero places
there's no decimal point. A value rounded to zero has no minus sign.

A count outside `0` through `18` or a rounded value that doesn't fit
in a `Dec` is a runtime failure. Use `Dec.try_format` to handle
either error.

**Example**

```midnite
Dec.format(19.9, ~places = 2, ~mode = Dec.TiesToEven) == "19.90"
Dec.format(19.995, ~places = 2, ~mode = Dec.TiesToEven) == "20.00"
Dec.format(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == "-3"
```

**Stable** · Since 0.1.0

## `mul_div`

```midnite
fun mul_div(left : Dec, right : Dec, ~over : Dec, ~places : Int, ~mode : Rounding) : Dec
```

Round `left * right / over` once, directly to `places` decimal places.

Keep the exact product and quotient until rounding with `mode`. Only
the rounded result must fit in a `Dec`. Use `~over = 1` for a product
or pass `1` as the second factor for a quotient.

A count outside `0` through `18`, a zero divisor or a result that
overflows is a runtime failure. Use `Dec.try_mul_div` to handle
these errors as values.

In the first two examples the exact quotient is just below `0.015`.
The `/` operator rounds it to `0.015` before `Dec.round` sees it.

**Example**

```midnite
Dec.round(3.00000001 * 2.99999999 / 600, ~places = 2, ~mode = Dec.TiesToEven) == 0.02
Dec.mul_div(3.00000001, 2.99999999, ~over = 600,
            ~places = 2, ~mode = Dec.TiesToEven) == 0.01
Dec.mul_div(1.0e20, 3, ~over = 4, ~places = 18, ~mode = Dec.Floor) == 7.5e19
```

**Stable** · Since 0.1.0

## `round`

```midnite
fun round(n : Dec, ~places : Int, ~mode : Rounding) : Dec
```

Round `n` to `places` digits after the decimal point using `mode`.

This rounds the value you pass in, not the calculation that produced it.
Use `Dec.mul_div` to round a product or quotient directly to `places`.
A count outside `0` through `18` or a result that overflows is a
runtime failure. Use `Dec.try_round` to handle either error.

**Example**

```midnite
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesToEven) == -2.0
Dec.round(3.09 / 1.20, ~places = 2, ~mode = Dec.TiesToEven) == 2.58
```

**Stable** · Since 0.1.0

## `to_float`

```midnite
fun to_float(n : Dec) : Float
```

The nearest `Float`, rounding once, with ties to even.

This can lose precision even for small numbers such as `0.1`.

**Example**

```midnite
Dec.to_float(1.25) == 1.25f64
Dec.to_float(9007199254740993.0) == 9007199254740992f64
```

**Stable** · Since 0.1.0

## `to_int`

```midnite
fun to_int(n : Dec) : Option<Int>
```

The same value as an `Int`, if it fits exactly.

A fraction or a whole number outside the `Int` range gives `None`.
Use `Dec.round` first if you want to round.

**Example**

```midnite
Dec.to_int(19.90 * 100) == Some(1990)
Dec.to_int(1.5) == None
Dec.to_int(9223372036854775808.0) == None
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(n : Dec) : String
```

The exact decimal digits of `n`.

A whole number ends in `.0`. Other numbers have no trailing zeros
after the point. Use `Dec.format` for a fixed number of places.

**Example**

```midnite
Dec.to_string(42) == "42.0"
String.to_dec("19.90") |> Option.map(Dec.to_string) == Some("19.9")
```

**Stable** · Since 0.1.0

## `try_abs`

```midnite
fun try_abs(n : Dec) : Result<Dec, Arithmetic.Error>
```

The magnitude of `n`, or `Err(Arithmetic.Overflow)` for the smallest `Dec`.

**Example**

```midnite
Dec.try_abs(-170141183460469231731.687303715884105728) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_add`

```midnite
fun try_add(left : Dec, right : Dec) : Result<Dec, Arithmetic.Error>
```

The exact sum `left + right`, or `Err(Arithmetic.Overflow)` if it doesn't fit.

**Example**

```midnite
Dec.try_add(0.1, 0.2) == Ok(0.3)
```

**Stable** · Since 0.1.0

## `try_divide`

```midnite
fun try_divide(left : Dec, right : Dec) : Result<Dec, Arithmetic.Error>
```

Divide, rounding once to 18 decimal places, nearest with ties to even.

Return `Err(Arithmetic.DivisionByZero)` for a zero divisor, or
`Err(Arithmetic.Overflow)` if the rounded quotient doesn't fit.

**Example**

```midnite
Dec.try_divide(1.0, 3) == Ok(0.333333333333333333)
Dec.try_divide(1.0, 0) == Err(Arithmetic.DivisionByZero)
```

**Stable** · Since 0.1.0

## `try_format`

```midnite
fun try_format(n : Dec, ~places : Int, ~mode : Rounding) : Result<String, Arithmetic.Error>
```

Write `n` with a fixed number of decimal places, as in `Dec.format`.

As with `Dec.try_round`, return `Err(Arithmetic.InvalidPlaces)` for a
count outside `0` through `18`, or `Err(Arithmetic.Overflow)` if the
rounded value doesn't fit in a `Dec`.

**Example**

```midnite
Dec.try_format(7, ~places = 2, ~mode = Dec.TiesToEven) == Ok("7.00")
Dec.try_format(170141183460469231731.5, ~places = 0, ~mode = Dec.Ceiling)
  == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_mul_div`

```midnite
fun try_mul_div(left : Dec, right : Dec, ~over : Dec, ~places : Int, ~mode : Rounding) : Result<Dec, Arithmetic.Error>
```

Round `left * right / over` once, as in `Dec.mul_div`.

If `places` is outside `0` through `18`, return `Err(Arithmetic.InvalidPlaces)`.
Otherwise a zero divisor gives `Err(Arithmetic.DivisionByZero)` and a rounded
result outside the `Dec` range gives `Err(Arithmetic.Overflow)`. The product
itself need not fit.

**Example**

```midnite
Dec.try_mul_div(1.0e20, 3, ~over = 4, ~places = 2, ~mode = Dec.TiesToEven)
  == Ok(7.5e19)
Dec.try_mul_div(10, 3, ~over = 0, ~places = 2, ~mode = Dec.TiesToEven)
  == Err(Arithmetic.DivisionByZero)
```

**Stable** · Since 0.1.0

## `try_multiply`

```midnite
fun try_multiply(left : Dec, right : Dec) : Result<Dec, Arithmetic.Error>
```

Multiply, rounding once to 18 decimal places, nearest with ties to even.

Only the rounded product needs to fit. Otherwise return
`Err(Arithmetic.Overflow)`.

**Example**

```midnite
Dec.try_multiply(100.0, 2) == Ok(200.0)
Dec.try_multiply(4_000_000_000, 4_000_000_000) == Ok(16000000000000000000.0)
Int.try_multiply(4_000_000_000, 4_000_000_000) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_negate`

```midnite
fun try_negate(n : Dec) : Result<Dec, Arithmetic.Error>
```

Negate `n`, or return `Err(Arithmetic.Overflow)` for the smallest `Dec`.

**Example**

```midnite
Dec.try_negate(-7.0) == Ok(7.0)
```

**Stable** · Since 0.1.0

## `try_power`

```midnite
fun try_power(base : Dec, ~exponent : Int) : Result<Dec, Arithmetic.Error>
```

Raise a decimal `base` to an integer power.

A zero exponent gives one. A negative exponent first takes the rounded
reciprocal, returning `Err(Arithmetic.DivisionByZero)` if `base` is zero.
As with `^`, repeated squaring starts at the lowest bit of the exponent's
magnitude. Each multiplication rounds and can return `Err(Arithmetic.Overflow)`.

**Example**

```midnite
Dec.try_power(2.0, ~exponent = -3) == Ok(0.125)
Dec.try_power(10.0, ~exponent = 21) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0

## `try_round`

```midnite
fun try_round(n : Dec, ~places : Int, ~mode : Rounding) : Result<Dec, Arithmetic.Error>
```

Round `n` to `places` decimal places using `mode`, as in `Dec.round`.

Return `Err(Arithmetic.InvalidPlaces)` for a count outside `0` through
`18`, or `Err(Arithmetic.Overflow)` if the rounded result doesn't fit.

**Example**

```midnite
Dec.try_round(1.0, ~places = 19, ~mode = Dec.TiesToEven)
  == Err(Arithmetic.InvalidPlaces)
```

**Stable** · Since 0.1.0

## `try_subtract`

```midnite
fun try_subtract(left : Dec, right : Dec) : Result<Dec, Arithmetic.Error>
```

The exact difference `left - right`, or `Err(Arithmetic.Overflow)`.

**Example**

```midnite
Dec.try_subtract(2.0, 7.0) == Ok(-5.0)
```

**Stable** · Since 0.1.0

## `try_sum`

```midnite
fun try_sum(list : List<Dec>) : Result<Dec, Arithmetic.Error>
```

Add decimals from left to right, starting at `0.0`.

Return `Err(Arithmetic.Overflow)` at the first running total that
doesn't fit, even if a later amount would bring it back in range.

**Example**

```midnite
Dec.try_sum([]) == Ok(0.0)
Dec.try_sum([19.90, 2.50, -1]) == Ok(21.40)
Dec.try_sum([1.0e20, 1.0e20, -1.0e20]) == Err(Arithmetic.Overflow)
```

**Stable** · Since 0.1.0
