# Dec

Fixed-point decimal numbers with 18 places after the point.

A `Dec` is a signed 128-bit count of steps of 0.000000000000000001.
A point gives an exact decimal literal. Use `Int.to_dec` for an `Int`
and `String.to_dec` to read digits without passing through a `Float`.
Multiplication and division round to the nearest step, ties to even.
Each result must fit. For errors as values, `import Checked`.

```
0.1 + 0.2 == 0.3
19.99 * 3 == 59.97
1.0 / 3 * 3 == 0.999999999999999999
```

- `Rounding`: When exactly halfway, choose the neighbour with an even last digit or the one farther from zero. Both modes choose the nearer neighbour in all other cases.
- `round`: Round to `places` digits after the point. This rounds the value given, not the calculation that produced it. The program stops if `places` is outside 0 through 18 or the rounded value overflows. `Checked.round` returns the error instead.
- `to_int`: The same value as an `Int`, or `None` for a fraction or a whole number outside the `Int` range. Use `Dec.round` first if you want to round.
- `to_string`: The exact decimal digits. A whole number ends in `.0`. Other numbers have no trailing zeros after the point.

## `Rounding`

```midnite
type Rounding =
  | TiesToEven
  | TiesAwayFromZero
# derives Eq
```

When exactly halfway, choose the neighbour with an even last digit
or the one farther from zero. Both modes choose the nearer neighbour
in all other cases.

```
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == -3.0
```

## `round`

```midnite
fun round(n : Dec, ~places : Int, ~mode : Rounding) : Dec
```

Round to `places` digits after the point. This rounds the value given,
not the calculation that produced it. The program stops if `places` is
outside 0 through 18 or the rounded value overflows. `Checked.round`
returns the error instead.

```
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesToEven) == -2.0
Dec.round(3.09 / 1.20, ~places = 2, ~mode = Dec.TiesToEven) == 2.58
```

## `to_int`

```midnite
fun to_int(n : Dec) : Option<Int>
```

The same value as an `Int`, or `None` for a fraction or a whole number
outside the `Int` range. Use `Dec.round` first if you want to round.

```
Dec.to_int(19.90 * 100) == Some(1990)
Dec.to_int(1.5) == None
Dec.to_int(9223372036854775808.0) == None
```

## `to_string`

```midnite
fun to_string(n : Dec) : String
```

The exact decimal digits. A whole number ends in `.0`. Other numbers
have no trailing zeros after the point.

```
Dec.to_string(42) == "42.0"
String.to_dec("19.90") |> Option.map(Dec.to_string) == Some("19.9")
```
