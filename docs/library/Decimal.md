# Decimal

Exact decimal numbers with explicit rounding.

Write `import Decimal` and `import Rounding`. Write `1.025` for an exact
constant or use `Decimal.from_string` for text. A formula with addition,
subtraction, multiplication and integer powers gives the exact answer
or the first error. For division, choose how many places to keep and
what to do with the rest.

```
(let
   Ok(total) <- Decimal.(1.025 * 3.0)
 in Decimal.to_units(total, ~places = 2, ~rounding = Rounding.NearestEven))
  == Ok(308)
```

Use `Float64.Convert` to convert to or from `Float64`. Reading a finite
`Float64` this way gives its exact stored value, not its shortest spelling.

- `Decimal`: A finite number. Equality and order are numerical. Trailing fractional zeros don't count and there is just one zero. To keep a JSON number exactly as written, use `Json.Numeral` instead.
- `Error`: `InputTooLong` and `InvalidFormat` concern the input text. `TooPrecise` and `TooLarge` concern the number after removing redundant zeros. If both limits are exceeded, `TooPrecise` comes first.
- `abs`: The magnitude of a number. A formula doesn't extend into the arguments of a call. To take the magnitude of a difference, bind the difference first.
- `add`: Add exactly. Each sum must fit, even if a later subtraction would bring it back in range.
- `as_ratio`: The signed numerator and positive denominator in lowest terms. To calculate with the fraction, use `Rational.from_decimal`.
- `divide`: Divide by a signed number and round once to `places` digits after the point. Choose the final places directly: rounding twice can change the answer. A zero divisor gives `DivisionByZero` even for invalid places.
- `from_int`: Make a decimal from a whole number without losing any digits. Convert before adding: `from_int(n + 1)` still needs the sum to fit in an `Int`.
- `from_string`: Read the whole string exactly. Write an optional `-`, one or more digits `0` to `9`, optionally a point and more digits, then an optional exponent (`e` or `E`, optional `+` or `-`, and digits). Leading zeros are fine. No spaces, underscores or suffixes.
- `from_units`: Read a signed count of units. At two places, for example, each unit is one hundredth. The number doesn't retain the width for printing.
- `from_wide_units`: Like `from_units`, for counts that can outgrow an `Int`. The decimal limits still apply, even when the count fits in a `Wide`.
- `max_input_length`: The maximum length of the input to `from_string`, in characters. This counts everything, including the sign, point, exponent and all zeros.
- `max_places`: The maximum number of places after the point. Every `~places` argument must be between zero and this limit, inclusive.
- `max_whole_digits`: The maximum number of digits before the point. The magnitude must be strictly less than ten to this power.
- `multiply`: Multiply exactly. Only the product after cancelling fractional zeros needs to fit. No digits are rounded off to make it fit.
- `negate`: The opposite number. Both signs have the same limits.
- `power`: Raise `base` to an integer power without rounding. Power zero gives one, even for zero. A negative exponent takes the reciprocal, so a zero base gives `DivisionByZero`.
- `round`: Round to `places` digits after the point. This doesn't add zeros to the number. For a fixed width on the page, use `to_fixed`.
- `subtract`: Subtract `right` from `left` exactly.
- `to_fixed`: Round as with `round` and write exactly `places` digits after the point. Zero places omits the point. `Rounding.Exact` pads but never discards a nonzero digit. The result has at most 2,002 characters.
- `to_int`: Round to a signed 64-bit integer. Use `Rounding.Exact` to require a whole number.
- `to_string`: Write the number exactly without an exponent. Whole numbers have no point, and fractional parts have no trailing zeros. The result has at most 2,002 characters, including a possible sign and point.
- `to_units`: Count units at the requested places, rounding once. For example, use two places to convert dollars to cents. `Inexact` comes before `IntOverflow`.
- `to_wide_units`: Count units as a wide integer, rounding once. The count needn't fit in an `Int`. Use zero places for a whole number.

## `Decimal`

```midnite
type Decimal
implement Eq for Decimal
implement Comparable for Decimal
```

A finite number. Equality and order are numerical. Trailing fractional
zeros don't count and there is just one zero. To keep a JSON number
exactly as written, use `Json.Numeral` instead.

```
Decimal.from_string("1.00") == Decimal.from_string("1e0")
Decimal.from_string("-0.0") == Ok(Decimal.from_int(0))
Decimal.from_int(-10) < Decimal.from_int(-2)
```

## `Error`

```midnite
type Error =
  | InputTooLong
  | InvalidFormat
  | TooPrecise
  | TooLarge
  | InvalidPlaces
  | DivisionByZero
  | Inexact
  | IntOverflow
# derives Eq
```

`InputTooLong` and `InvalidFormat` concern the input text. `TooPrecise`
and `TooLarge` concern the number after removing redundant zeros. If
both limits are exceeded, `TooPrecise` comes first.

`InvalidPlaces` means a requested number of places is outside the
allowed range. `Inexact` means `Rounding.Exact` would have to discard
a nonzero fraction, or a power has no finite decimal expansion.
`IntOverflow` means the resulting count of units won't fit in an `Int`.

```
Decimal.divide(Decimal.from_int(1), Decimal.from_int(0), ~places = 2, ~rounding = Rounding.Exact)
  == Err(Decimal.DivisionByZero)
```

## `abs`

```midnite
fun abs(number : Decimal) : Decimal
```

The magnitude of a number. A formula doesn't extend into the arguments
of a call. To take the magnitude of a difference, bind the difference first.

```
Decimal.from_string("-0.75") |> Result.map(Decimal.abs) == Decimal.from_string("0.75")
(let
   Ok(gap) <- Decimal.(1.20 - 1.50)
 in Decimal.(1.00 + Decimal.abs(gap))) == Ok(1.30)
```

## `add`

```midnite
fun add(left : Decimal, right : Decimal) : Result<Decimal, Error>
```

Add exactly. Each sum must fit, even if a later subtraction would
bring it back in range.

```
(let
   Ok(a) <- Decimal.from_string("0.1")
   Ok(b) <- Decimal.from_string("0.2")
 in Decimal.add(a, b)) == Decimal.from_string("0.3")
```

## `as_ratio`

```midnite
fun as_ratio(number : Decimal) : Pair<Wide, Wide>
```

The signed numerator and positive denominator in lowest terms.
To calculate with the fraction, use `Rational.from_decimal`.

```
Decimal.from_string("-1.2500") |> Result.map(Decimal.as_ratio)
  == Ok(Pair(Int.Wide.from_int(-5), Int.Wide.from_int(4)))
```

## `divide`

```midnite
fun divide(left : Decimal, right : Decimal, ~places : Int, ~rounding : Rounding.Mode) : Result<Decimal, Error>
```

Divide by a signed number and round once to `places` digits after the
point. Choose the final places directly: rounding twice can change the
answer. A zero divisor gives `DivisionByZero` even for invalid places.

`Rounding.Exact` requires an exact answer at the requested places,
even if the fraction would terminate with more. `Inexact` comes before
`TooLarge`. Use `max_places` with `Exact` to accept any quotient that
fits exactly in a `Decimal`.

```
Decimal.divide(Decimal.from_int(1), Decimal.from_int(22), ~places = 2, ~rounding = Rounding.NearestEven)
  == Decimal.from_string("0.05")
Decimal.divide(Decimal.from_int(1), Decimal.from_int(8), ~places = 2, ~rounding = Rounding.Exact)
  == Err(Decimal.Inexact)
```

## `from_int`

```midnite
fun from_int(n : Int) : Decimal
```

Make a decimal from a whole number without losing any digits. Convert
before adding: `from_int(n + 1)` still needs the sum to fit in an `Int`.

```
Decimal.from_int(Int.min_value) |> Decimal.to_string() == "-9223372036854775808"
Decimal.(Decimal.from_int(Int.max_value) + 1.0) == Ok(9223372036854775808.0)
```

## `from_string`

```midnite
fun from_string(text : String) : Result<Decimal, Error>
```

Read the whole string exactly. Write an optional `-`, one or more digits
`0` to `9`, optionally a point and more digits, then an optional exponent
(`e` or `E`, optional `+` or `-`, and digits). Leading zeros are fine.
No spaces, underscores or suffixes.

Check `max_input_length` before syntax. Only the value after applying
the exponent and cancelling zeros needs to fit. There is no rounding.

```
Decimal.from_string("-001.2300E+2") == Ok(Decimal.from_int(-123))
Decimal.from_string("10e-1101") == Decimal.from_string("1e-1100")
Decimal.from_string(".5") == Err(Decimal.InvalidFormat)
```

## `from_units`

```midnite
fun from_units(units : Int, ~places : Int) : Result<Decimal, Error>
```

Read a signed count of units. At two places, for example, each unit is
one hundredth. The number doesn't retain the width for printing.

```
Decimal.from_units(1990, ~places = 2) == Decimal.from_string("19.9")
Decimal.from_units(0, ~places = -1) == Err(Decimal.InvalidPlaces)
```

## `from_wide_units`

```midnite
fun from_wide_units(units : Wide, ~places : Int) : Result<Decimal, Error>
```

Like `from_units`, for counts that can outgrow an `Int`. The decimal
limits still apply, even when the count fits in a `Wide`.

```
Int.Wide.negate(Int.Wide.from_int(Int.min_value))
  |> Decimal.from_wide_units(~places = 2)
  |> Result.map(Decimal.to_string) == Ok("92233720368547758.08")
```

## `max_input_length`

```midnite
max_input_length : Int
```

The maximum length of the input to `from_string`, in characters. This
counts everything, including the sign, point, exponent and all zeros.

```
Decimal.max_input_length == 8192
```

## `max_places`

```midnite
max_places : Int
```

The maximum number of places after the point. Every `~places` argument
must be between zero and this limit, inclusive.

```
Decimal.max_places == 1100
Decimal.from_string("1e-1101") == Err(Decimal.TooPrecise)
```

## `max_whole_digits`

```midnite
max_whole_digits : Int
```

The maximum number of digits before the point. The magnitude must be
strictly less than ten to this power.

```
Decimal.max_whole_digits == 900
Decimal.from_string("1e900") == Err(Decimal.TooLarge)
```

## `multiply`

```midnite
fun multiply(left : Decimal, right : Decimal) : Result<Decimal, Error>
```

Multiply exactly. Only the product after cancelling fractional zeros
needs to fit. No digits are rounded off to make it fit.

```
(let
   Ok(a) <- Decimal.from_string("2e-1100")
   Ok(b) <- Decimal.from_string("0.5")
 in Decimal.multiply(a, b)) == Decimal.from_string("1e-1100")
```

## `negate`

```midnite
fun negate(number : Decimal) : Decimal
```

The opposite number. Both signs have the same limits.

```
List.map([1.25, 0.0, -0.01], Decimal.negate) == [-1.25, 0.0, 0.01]
```

## `power`

```midnite
fun power(base : Decimal, ~exponent : Int) : Result<Decimal, Error>
```

Raise `base` to an integer power without rounding. Power zero gives one,
even for zero. A negative exponent takes the reciprocal, so a zero base
gives `DivisionByZero`.

Three to the power -1 gives `Inexact`: no number of decimal places
can hold a third. A finite expansion that needs more than `max_places`
gives `TooPrecise` instead. In either case, try `Rational.from_decimal`
on the base, then `Rational.power`. If the fraction fits, you can round
once at the end with `Rational.to_decimal` or `Rational.to_units`.

```
Decimal.power(Decimal.from_int(2), ~exponent = -3) == Decimal.from_string("0.125")
Decimal.power(Decimal.from_int(3), ~exponent = -1) == Err(Decimal.Inexact)
Decimal.power(Decimal.from_int(2), ~exponent = -1101) == Err(Decimal.TooPrecise)
```

## `round`

```midnite
fun round(number : Decimal, ~places : Int, ~rounding : Rounding.Mode) : Result<Decimal, Error>
```

Round to `places` digits after the point. This doesn't add zeros to
the number. For a fixed width on the page, use `to_fixed`.

```
(let Ok(x) <- Decimal.from_string("-2.345") in
   Decimal.round(x, ~places = 2, ~rounding = Rounding.NearestEven))
  == Decimal.from_string("-2.34")
```

## `subtract`

```midnite
fun subtract(left : Decimal, right : Decimal) : Result<Decimal, Error>
```

Subtract `right` from `left` exactly.

```
Decimal.subtract(Decimal.from_int(3), Decimal.from_int(5)) == Ok(Decimal.from_int(-2))
```

## `to_fixed`

```midnite
fun to_fixed(number : Decimal, ~places : Int, ~rounding : Rounding.Mode) : Result<String, Error>
```

Round as with `round` and write exactly `places` digits after the point.
Zero places omits the point. `Rounding.Exact` pads but never discards
a nonzero digit. The result has at most 2,002 characters.

```
Decimal.to_fixed(Decimal.from_int(12), ~places = 2, ~rounding = Rounding.Exact) == Ok("12.00")
(let Ok(x) <- Decimal.from_string("-0.001") in
   Decimal.to_fixed(x, ~places = 2, ~rounding = Rounding.Truncate)) == Ok("0.00")
```

## `to_int`

```midnite
fun to_int(number : Decimal, ~rounding : Rounding.Mode) : Result<Int, Error>
```

Round to a signed 64-bit integer. Use `Rounding.Exact` to require a
whole number.

```
(let Ok(x) <- Decimal.from_string("-2.5") in
   Decimal.to_int(x, ~rounding = Rounding.Floor)) == Ok(-3)
```

## `to_string`

```midnite
fun to_string(number : Decimal) : String
```

Write the number exactly without an exponent. Whole numbers have no
point, and fractional parts have no trailing zeros. The result has at
most 2,002 characters, including a possible sign and point.

```
Decimal.from_string("-50.00e-3") |> Result.map(Decimal.to_string) == Ok("-0.05")
```

## `to_units`

```midnite
fun to_units(number : Decimal, ~places : Int, ~rounding : Rounding.Mode) : Result<Int, Error>
```

Count units at the requested places, rounding once. For example, use
two places to convert dollars to cents. `Inexact` comes before `IntOverflow`.

```
(let Ok(x) <- Decimal.from_string("19.995") in
   Decimal.to_units(x, ~places = 2, ~rounding = Rounding.NearestEven)) == Ok(2000)
```

## `to_wide_units`

```midnite
fun to_wide_units(number : Decimal, ~places : Int, ~rounding : Rounding.Mode) : Result<Wide, Error>
```

Count units as a wide integer, rounding once. The count needn't fit
in an `Int`. Use zero places for a whole number.

```
(let Ok(x) <- Decimal.from_string("92233720368547758.08")
 in Decimal.to_wide_units(x, ~places = 2, ~rounding = Rounding.Exact))
  == Ok(Int.Wide.negate(Int.Wide.from_int(Int.min_value)))
```
