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

- `Rounding`: `TiesToEven` and `TiesAwayFromZero` choose the nearest value. When exactly halfway, choose the neighbour with an even last digit or the one farther from zero, respectively.
- `abs`: The magnitude. Only the smallest `Dec` overflows. Use `Checked.abs_dec` to handle that case without stopping the program.
- `round`: Round to `places` digits after the point. This rounds the value given, not the calculation that produced it. The program stops if `places` is outside 0 through 18 or the rounded value overflows. `Checked.round_dec` returns the error instead.
- `to_float`: The nearest `Float`, rounding once, with ties to even. This can lose precision even for small numbers such as `0.1`.
- `to_int`: The same value as an `Int`, or `None` for a fraction or a whole number outside the `Int` range. Use `Dec.round` first if you want to round.
- `to_string`: The exact decimal digits. A whole number ends in `.0`. Other numbers have no trailing zeros after the point.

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

`TiesToEven` and `TiesAwayFromZero` choose the nearest value. When
exactly halfway, choose the neighbour with an even last digit or the
one farther from zero, respectively.

`Floor` rounds towards negative infinity, `Ceiling` towards positive
infinity and `Truncate` towards zero. Exact values stay unchanged.

```
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == -3.0
Dec.round(-1.21, ~places = 1, ~mode = Dec.Floor) == -1.3
Dec.round(1.21, ~places = 1, ~mode = Dec.Ceiling) == 1.3
Dec.round(-1.29, ~places = 1, ~mode = Dec.Truncate) == -1.2
```

## `abs`

```midnite
fun abs(n : Dec) : Dec
```

The magnitude. Only the smallest `Dec` overflows. Use `Checked.abs_dec`
to handle that case without stopping the program.

```
Dec.abs(-1.25) == 1.25
Dec.abs(-1.0e-18) == 1.0e-18
```

## `round`

```midnite
fun round(n : Dec, ~places : Int, ~mode : Rounding) : Dec
```

Round to `places` digits after the point. This rounds the value given,
not the calculation that produced it. The program stops if `places` is
outside 0 through 18 or the rounded value overflows. `Checked.round_dec`
returns the error instead.

```
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesToEven) == -2.0
Dec.round(3.09 / 1.20, ~places = 2, ~mode = Dec.TiesToEven) == 2.58
```

## `to_float`

```midnite
fun to_float(n : Dec) : Float
```

The nearest `Float`, rounding once, with ties to even. This can lose
precision even for small numbers such as `0.1`.

```
Dec.to_float(1.25) == 1.25f64
Dec.to_float(9007199254740993.0) == 9007199254740992f64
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
