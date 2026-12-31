# Rounding

How to choose between neighbouring values when rounding a number.

`Rational.round` and `Rational.format` take a number of decimal places.
`Float.round`, `Float.round_to_int` and `Rational.round_to_int` round
to whole numbers. All take an explicit `~mode`.

- `Mode`: `NearestEven`, `NearestAway` and `NearestTiesPositive` choose the nearer neighbour. At a tie they choose the even one, the one farther from zero or the greater one, respectively. For a decimal, even means the last retained digit is even.

## `Mode`

```midnite
type Mode =
  | NearestEven
  | NearestAway
  | NearestTiesPositive
  | Floor
  | Ceiling
  | Truncate
# derives Eq
```

`NearestEven`, `NearestAway` and `NearestTiesPositive` choose the nearer
neighbour. At a tie they choose the even one, the one farther from zero
or the greater one, respectively. For a decimal, even means the last
retained digit is even.

`Floor` rounds down, `Ceiling` up and `Truncate` towards zero.

```
Rational.round_to_int(2.5, ~mode = Rounding.NearestEven) == 2
Rational.round_to_int(-2.5, ~mode = Rounding.NearestAway) == -3
Rational.round_to_int(-2.5, ~mode = Rounding.NearestTiesPositive) == -2
Rational.round_to_int(-2.1, ~mode = Rounding.Floor) == -3
Rational.round_to_int(-2.1, ~mode = Rounding.Ceiling) == -2
Rational.round_to_int(-2.1, ~mode = Rounding.Truncate) == -2
```
