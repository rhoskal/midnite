# Float64.Convert

Convert between binary64 and exact numbers.

Write `import Float64.Convert`. Going to a `Decimal` or a
`Rational` preserves the **stored** finite number, not the digits
that were rounded to make it. Both signs of zero become one zero.
Going to `Float64` rounds once to nearest, breaking ties towards
the even last bit. A tiny number can round to signed zero.

For `Int`, use `Float64.from_int` and `Float64.to_int` directly.

- `from_decimal`: Round the decimal once, or give `None` on overflow. The sign of a tiny nonzero number survives even if it rounds to zero.
- `from_rational`: Round the fraction once, or give `None` on overflow. Rounding the numerator and denominator separately before dividing can give a different answer.
- `from_wide`: Round a wide integer once, or give `None` on overflow.
- `to_decimal`: The exact decimal, or `None` for an infinity or NaN. Every finite `Float64` fits: at most 309 digits before the point and 1,074 after. `Float64.to_string` instead gives a short spelling that reads back as the same `Float64`.
- `to_rational`: The exact fraction, or `None` for an infinity or NaN. Its denominator is always a power of two, including one for whole numbers.
- `to_wide`: Round to a wide integer. Only infinities and NaN give `None`, except that `Rounding.Exact` also refuses a fraction.

## `from_decimal`

```midnite
fun from_decimal(x : Decimal) : Option<Float64>
```

Round the decimal once, or give `None` on overflow. The sign of a tiny
nonzero number survives even if it rounds to zero.

```
(let Ok(x) <- Decimal.from_string("-1e-400")
 in Ok(Float64.Convert.from_decimal(x) |> Option.map(Float64.to_string)))
  == Ok(Some("-0.0"))
```

## `from_rational`

```midnite
fun from_rational(x : Rational) : Option<Float64>
```

Round the fraction once, or give `None` on overflow. Rounding the
numerator and denominator separately before dividing can give a
different answer.

```
(let Ok(q) <- Rational.fraction(9007199254740995, ~over = 3)
 in Ok(Float64.Convert.from_rational(q) |> Option.map(Float64.to_string)))
  == Ok(Some("3002399751580331.5"))
```

## `from_wide`

```midnite
fun from_wide(x : Wide) : Option<Float64>
```

Round a wide integer once, or give `None` on overflow.

```
Float64.Convert.from_wide(Int.Wide.from_int(9007199254740993))
  |> Option.map(Float64.to_string) == Some("9007199254740992.0")
```

## `to_decimal`

```midnite
fun to_decimal(x : Float64) : Option<Decimal>
```

The exact decimal, or `None` for an infinity or NaN. Every finite
`Float64` fits: at most 309 digits before the point and 1,074 after.
`Float64.to_string` instead gives a short spelling that reads back
as the same `Float64`.

```
Float64.Convert.to_decimal(0.1f64) |> Option.map(Decimal.to_string)
  == Some("0.1000000000000000055511151231257827021181583404541015625")
Float64.Convert.to_decimal(1.0f64 /. 0.0f64) == None
```

## `to_rational`

```midnite
fun to_rational(x : Float64) : Option<Rational>
```

The exact fraction, or `None` for an infinity or NaN. Its denominator
is always a power of two, including one for whole numbers.

```
Float64.Convert.to_rational(0.1f64) |> Option.map(Rational.to_string)
  == Some("3602879701896397/36028797018963968")
Float64.Convert.to_rational(-0.0f64) == Some(Rational.from_int(0))
```

## `to_wide`

```midnite
fun to_wide(x : Float64, ~rounding : Rounding.Mode) : Option<Wide>
```

Round to a wide integer. Only infinities and NaN give `None`, except
that `Rounding.Exact` also refuses a fraction.

```
Float64.Convert.to_wide(1.0e20f64, ~rounding = Rounding.Exact)
  |> Option.map(Int.Wide.to_string) == Some("100000000000000000000")
Float64.Convert.to_wide(-2.5f64, ~rounding = Rounding.Floor) == Some(Int.Wide.from_int(-3))
```
