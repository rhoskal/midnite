# Rational

Exact fractions for calculations that continue after division.

Write `import Rational` and `import Rounding`. Keep the fraction
through the calculation, then choose how to round the result. Three
charges of a sixth of a cent make exactly half a cent. Rounding each
sixth to 0.17 cents first would change the posting.

```
(let
   Ok(sixth) <- Rational.fraction(1, ~over = 6)
   Ok(total) <- Rational.multiply(sixth, Rational.from_int(3))
 in Rational.to_int(total, ~rounding = Rounding.NearestEven)) == Ok(0)
```

`Float64.Convert.to_rational` gives the exact fraction stored in a finite
`Float64`. `Float64.Convert.from_rational` rounds the fraction once.

- `Error`: `InputTooLong` means the whole text or either integer is too long. `InvalidFormat` means the text isn't an integer or a fraction. `TooManyDigits` means a reduced numerator or denominator exceeds `max_digits`. `DivisionByZero` also covers a zero denominator.
- `Rational`: A fraction in lowest terms, with a positive denominator. Equality and order are numerical. Zero is always zero over one.
- `abs`: The magnitude of the fraction.
- `add`: Add exactly. The denominators needn't match.
- `denominator`: The positive denominator in lowest terms. One for a whole number.
- `divide`: Divide by a nonzero fraction. The quotient is exact even if its decimal expansion would never end. There is no rounding rule here.
- `fraction`: Divide two `Int`s exactly. Either can be negative. Only a zero denominator fails, even when the quotient wouldn't fit in an `Int`.
- `from_decimal`: Convert a decimal exactly. Every `Decimal` fits: its count of units has at most 2,000 digits and its divisor at most 1,101.
- `from_int`: Make a whole number without losing digits.
- `from_string`: Read a whole number or two integers separated by `/`. Each integer is an optional minus followed by digits `0` to `9`. No spaces or underscores. For decimal text, use `Decimal.from_string` followed by `from_decimal` instead.
- `from_wide`: Make a whole number from a wide integer of at most `max_digits` digits.
- `max_digits`: The most decimal digits in either part, not counting the sign. The limit applies to each result **after** reducing it. A later operation can't rescue a result that doesn't fit.
- `max_input_length`: The longest input to `from_string`, in characters. Each integer can have up to `Int.Wide.max_digits` digits, counting leading zeros. Allow a minus on each and a slash between them.
- `multiply`: Multiply exactly, cancelling common factors before checking the limit.
- `negate`: The opposite fraction. Both signs have the same limits.
- `numerator`: The signed numerator in lowest terms.
- `power`: Raise `base` to an integer power exactly. Power zero gives one, even for zero. A negative exponent takes the reciprocal, so a zero base gives `DivisionByZero`. Both parts must still fit in `max_digits`.
- `subtract`: Subtract `right` from `left` exactly.
- `to_decimal`: Round once to `places` decimal places. `Exact` refuses a nonzero remainder at those places, even if more places would suffice. Use `Decimal.max_places` with `Exact` to accept any exactly representable decimal. `Inexact` comes before `DecimalOverflow`.
- `to_int`: Round to a signed 64-bit integer. Use `Exact` to refuse fractions.
- `to_string`: Write the reduced fraction as `numerator/denominator`, omitting the slash and denominator for whole numbers. At most 4,096 characters.
- `to_units`: Count units at `places` decimal places, rounding once. For example, use two places to post dollars as cents. `Inexact` comes before `IntOverflow`. Choose places between zero and `Decimal.max_places`.
- `to_wide`: Round to a wide integer. `Exact` refuses non-whole numbers.
- `to_wide_units`: Like `to_units`, but the result doesn't have to fit in an `Int`.
- `wide_fraction`: Make a fraction from two wide integers. Both inputs can use the full range of `Int.Wide`. Only the reduced parts have to fit `max_digits`.

## `Error`

```midnite
type Error =
  | InputTooLong
  | InvalidFormat
  | TooManyDigits
  | DivisionByZero
  | InvalidPlaces
  | Inexact
  | IntOverflow
  | DecimalOverflow
# derives Eq
```

`InputTooLong` means the whole text or either integer is too long.
`InvalidFormat` means the text isn't an integer or a fraction.
`TooManyDigits` means a reduced numerator or denominator exceeds
`max_digits`. `DivisionByZero` also covers a zero denominator.

`InvalidPlaces` means the requested places are outside zero through
`Decimal.max_places`. `Inexact` means `Rounding.Exact` would have to
discard a fraction. `IntOverflow` and `DecimalOverflow` mean the rounded
answer doesn't fit the requested type.

```
Rational.fraction(0, ~over = 0) == Err(Rational.DivisionByZero)
```

## `Rational`

```midnite
type Rational
implement Eq for Rational
implement Comparable for Rational
```

A fraction in lowest terms, with a positive denominator. Equality
and order are numerical. Zero is always zero over one.

```
Rational.fraction(2, ~over = -4) == Rational.fraction(-1, ~over = 2)
Rational.fraction(0, ~over = -7) == Ok(Rational.from_int(0))
```

## `abs`

```midnite
fun abs(number : Rational) : Rational
```

The magnitude of the fraction.

```
Rational.from_string("-1/3") |> Result.map(Rational.abs) == Rational.from_string("1/3")
```

## `add`

```midnite
fun add(left : Rational, right : Rational) : Result<Rational, Error>
```

Add exactly. The denominators needn't match.

```
(let
   Ok(a) <- Rational.fraction(1, ~over = 3)
   Ok(b) <- Rational.fraction(1, ~over = 6)
 in Rational.add(a, b)) == Rational.fraction(1, ~over = 2)
```

## `denominator`

```midnite
fun denominator(number : Rational) : Wide
```

The positive denominator in lowest terms. One for a whole number.

```
Rational.from_string("6/-8") |> Result.map(Rational.denominator) == Ok(Int.Wide.from_int(4))
```

## `divide`

```midnite
fun divide(left : Rational, right : Rational) : Result<Rational, Error>
```

Divide by a nonzero fraction. The quotient is exact even if its
decimal expansion would never end. There is no rounding rule here.

```
Rational.divide(Rational.from_int(1), Rational.from_int(3)) == Rational.from_string("1/3")
```

## `fraction`

```midnite
fun fraction(n : Int, ~over : Int) : Result<Rational, Error>
```

Divide two `Int`s exactly. Either can be negative. Only a zero
denominator fails, even when the quotient wouldn't fit in an `Int`.

```
Rational.fraction(Int.min_value, ~over = -1) |> Result.map(Rational.to_string)
  == Ok("9223372036854775808")
```

## `from_decimal`

```midnite
fun from_decimal(number : Decimal) : Rational
```

Convert a decimal exactly. Every `Decimal` fits: its count of units
has at most 2,000 digits and its divisor at most 1,101.

```
Decimal.from_string("0.125")
  |> Result.map(Rational.from_decimal)
  |> Result.map(Rational.to_string) == Ok("1/8")
```

## `from_int`

```midnite
fun from_int(n : Int) : Rational
```

Make a whole number without losing digits.

```
Rational.from_int(Int.min_value) |> Rational.to_string() == "-9223372036854775808"
```

## `from_string`

```midnite
fun from_string(text : String) : Result<Rational, Error>
```

Read a whole number or two integers separated by `/`. Each integer
is an optional minus followed by digits `0` to `9`. No spaces or
underscores. For decimal text, use `Decimal.from_string` followed by
`from_decimal` instead.

The total length is checked first. With one slash, the integers are
read from left to right, each as with `Int.Wide.from_string`. Only
the reduced fraction must fit `max_digits`.

```
Rational.from_string("-003/006") == Rational.fraction(-1, ~over = 2)
Rational.from_string("42") == Ok(Rational.from_int(42))
Rational.from_string("1/0") == Err(Rational.DivisionByZero)
Rational.from_string("0.5") == Err(Rational.InvalidFormat)
```

## `from_wide`

```midnite
fun from_wide(n : Wide) : Result<Rational, Error>
```

Make a whole number from a wide integer of at most `max_digits` digits.

```
Rational.from_wide(Int.Wide.from_int(42)) == Ok(Rational.from_int(42))
```

## `max_digits`

```midnite
max_digits : Int
```

The most decimal digits in either part, not counting the sign.
The limit applies to each result **after** reducing it. A later
operation can't rescue a result that doesn't fit.

```
Rational.max_digits == 2047
```

## `max_input_length`

```midnite
max_input_length : Int
```

The longest input to `from_string`, in characters. Each integer can
have up to `Int.Wide.max_digits` digits, counting leading zeros.
Allow a minus on each and a slash between them.

```
Rational.max_input_length == 8195
```

## `multiply`

```midnite
fun multiply(left : Rational, right : Rational) : Result<Rational, Error>
```

Multiply exactly, cancelling common factors before checking the limit.

```
(let Ok(x) <- Rational.fraction(1, ~over = 3)
 in Rational.multiply(x, Rational.from_int(3))) == Ok(Rational.from_int(1))
```

## `negate`

```midnite
fun negate(number : Rational) : Rational
```

The opposite fraction. Both signs have the same limits.

```
Rational.from_string("1/3") |> Result.map(Rational.negate) == Rational.from_string("-1/3")
```

## `numerator`

```midnite
fun numerator(number : Rational) : Wide
```

The signed numerator in lowest terms.

```
Rational.from_string("6/-8") |> Result.map(Rational.numerator) == Ok(Int.Wide.from_int(-3))
```

## `power`

```midnite
fun power(base : Rational, ~exponent : Int) : Result<Rational, Error>
```

Raise `base` to an integer power exactly. Power zero gives one, even
for zero. A negative exponent takes the reciprocal, so a zero base
gives `DivisionByZero`. Both parts must still fit in `max_digits`.

```
(let Ok(x) <- Rational.fraction(-2, ~over = 3)
 in Rational.power(x, ~exponent = -3)) == Rational.fraction(-27, ~over = 8)
Rational.power(Rational.from_int(3), ~exponent = -1) == Rational.fraction(1, ~over = 3)
```

At 0.25% a month the growth factor is 1.0025, or 401/400. Its 360th
power needs 1,440 decimal places, but the fraction fits. Here a balance
of 10,000 dollars compounds for 30 years before rounding once to cents.

```
(let
   Ok(month) <- Rational.fraction(401, ~over = 400)
   Ok(growth) <- Rational.power(month, ~exponent = 360)
   Ok(total) <- Rational.multiply(Rational.from_int(10_000), growth)
 in Rational.to_units(total, ~places = 2, ~rounding = Rounding.NearestEven))
  == Ok(2_456_842)
```

## `subtract`

```midnite
fun subtract(left : Rational, right : Rational) : Result<Rational, Error>
```

Subtract `right` from `left` exactly.

```
(let Ok(x) <- Rational.fraction(5, ~over = 7)
 in Rational.subtract(x, x)) == Ok(Rational.from_int(0))
```

## `to_decimal`

```midnite
fun to_decimal(number : Rational, ~places : Int, ~rounding : Rounding.Mode) : Result<Decimal, Error>
```

Round once to `places` decimal places. `Exact` refuses a nonzero
remainder at those places, even if more places would suffice. Use
`Decimal.max_places` with `Exact` to accept any exactly representable
decimal. `Inexact` comes before `DecimalOverflow`.

```
(let Ok(x) <- Rational.fraction(1, ~over = 3)
 in Rational.to_decimal(x, ~places = 2, ~rounding = Rounding.NearestEven)
    |> Result.map(Decimal.to_string)) == Ok("0.33")
```

Only round between steps if the next step should use the saved value.
A meter that saves its running total to two places gets 0.99 rather
than 1 after adding a third three times.

```
(let
   Ok(third) <- Rational.fraction(1, ~over = 3)
   fun record(total) =
     let Ok(next) <- Rational.add(total, third)
     in Rational.to_decimal(next, ~places = 2, ~rounding = Rounding.NearestEven)
        |> Result.map(Rational.from_decimal)
   Ok(first) <- record(Rational.from_int(0))
   Ok(second) <- record(first)
 in record(second)) == Rational.fraction(99, ~over = 100)
```

## `to_int`

```midnite
fun to_int(number : Rational, ~rounding : Rounding.Mode) : Result<Int, Error>
```

Round to a signed 64-bit integer. Use `Exact` to refuse fractions.

```
(let Ok(x) <- Rational.fraction(5, ~over = 2)
 in Rational.to_int(x, ~rounding = Rounding.Exact)) == Err(Rational.Inexact)
```

## `to_string`

```midnite
fun to_string(number : Rational) : String
```

Write the reduced fraction as `numerator/denominator`, omitting the
slash and denominator for whole numbers. At most 4,096 characters.

```
Rational.from_string("12/-18") |> Result.map(Rational.to_string) == Ok("-2/3")
Rational.from_string("0/-7") |> Result.map(Rational.to_string) == Ok("0")
```

## `to_units`

```midnite
fun to_units(number : Rational, ~places : Int, ~rounding : Rounding.Mode) : Result<Int, Error>
```

Count units at `places` decimal places, rounding once. For example,
use two places to post dollars as cents. `Inexact` comes before
`IntOverflow`. Choose places between zero and `Decimal.max_places`.

```
(let Ok(x) <- Rational.fraction(1, ~over = 22)
 in Rational.to_units(x, ~places = 2, ~rounding = Rounding.NearestEven)) == Ok(5)
```

## `to_wide`

```midnite
fun to_wide(number : Rational, ~rounding : Rounding.Mode) : Result<Wide, Error>
```

Round to a wide integer. `Exact` refuses non-whole numbers.

```
(let Ok(x) <- Rational.fraction(-7, ~over = 3)
 in Rational.to_wide(x, ~rounding = Rounding.Floor)) == Ok(Int.Wide.from_int(-3))
```

## `to_wide_units`

```midnite
fun to_wide_units(number : Rational, ~places : Int, ~rounding : Rounding.Mode) : Result<Wide, Error>
```

Like `to_units`, but the result doesn't have to fit in an `Int`.

```
Rational.to_wide_units(Rational.from_int(1), ~places = 20, ~rounding = Rounding.Exact)
  |> Result.map(Int.Wide.to_string) == Ok("100000000000000000000")
```

## `wide_fraction`

```midnite
fun wide_fraction(n : Wide, ~over : Wide) : Result<Rational, Error>
```

Make a fraction from two wide integers. Both inputs can use the full
range of `Int.Wide`. Only the reduced parts have to fit `max_digits`.

```
(let n = Int.Wide.from_int(Int.min_value)
 in Rational.wide_fraction(n, ~over = n)) == Ok(Rational.from_int(1))
```
