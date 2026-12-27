# Rounding

How to turn a fraction into a whole number.

Write `import Rounding` and pass the rule where the rounding happens,
as in `Int.mul_div(n, ~times = 3, ~over = 4, ~rounding = Rounding.NearestEven)`.
With `Decimal.to_units` or `Rational.to_units`, the rule applies to the
count of units. Rounding 1.245 to two places means rounding 124.5
hundredths.

- `Mode`: A whole number stays as it is under every rule.

## `Mode`

```midnite
type Mode =
  | NearestEven
  | NearestAway
  | NearestTiesPositive
  | Floor
  | Ceiling
  | Truncate
  | Exact
# derives Eq
```

A whole number stays as it is under every rule.

The three nearest rules differ only halfway between two whole numbers:

- `NearestEven` takes the even neighbour.
- `NearestAway` takes the one farther from zero.
- `NearestTiesPositive` takes the larger one, even for negative inputs.

`Floor` always rounds down, `Ceiling` always rounds up and `Truncate`
rounds towards zero. `Exact` refuses to discard any nonzero fraction.

```
Int.mul_div(5, ~times = 1, ~over = 2, ~rounding = Rounding.NearestEven) == Ok(2)
Int.mul_div(-5, ~times = 1, ~over = 2, ~rounding = Rounding.NearestAway) == Ok(-3)
Int.mul_div(-5, ~times = 1, ~over = 2, ~rounding = Rounding.NearestTiesPositive) == Ok(-2)
```
