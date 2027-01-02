# Arithmetic

Shared rounding modes and arithmetic errors.

Write `import Arithmetic` to choose a rounding mode for `Int`, `Dec`
or `Float`, or to match an error such as `Arithmetic.Overflow`.

The `try_` functions in `Int` and `Dec` share `Arithmetic.Error`.
Use `<-` to combine integer and decimal steps, stopping at the first `Err`.

**Example**

```midnite
(let
   Ok(count) <- Int.try_multiply(2, 3)
 in Dec.try_multiply(1.25, Int.to_dec(count))) == Ok(7.50)
```

**2 stable** · Since 0.1.0

- `Error`: Why an integer or decimal operation failed.
- `Rounding`: How to choose between neighbouring values when rounding.

## `Error`

```midnite
type Error =
  | Overflow
  | DivisionByZero
  | NegativeExponent
  | InvalidPlaces
# derives Eq
```

Why an integer or decimal operation failed.

`Overflow` means a result doesn't fit. `DivisionByZero` includes
raising decimal zero to a negative power. `NegativeExponent` applies
only to `Int` powers. `InvalidPlaces` means the requested number of
decimal places is outside `0` through `18`.

Rounding itself isn't a failure, even when the result rounds to zero.

**Example**

```midnite
Dec.try_power(0.0, ~exponent = -1) == Err(Arithmetic.DivisionByZero)
```

**Stable** · Since 0.1.0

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

Pass `~mode` to `Int.mul_div`, `Dec.round`, `Dec.format`, `Dec.mul_div`
and their `try_` variants, or to `Float.round_to_int` and `Float.round_to_dec`.

`TiesToEven` and `TiesAwayFromZero` choose the nearest value. When
exactly halfway, choose the neighbour with an even last digit or the
one farther from zero, respectively.

`Floor` rounds towards negative infinity, `Ceiling` towards positive
infinity and `Truncate` towards zero. Exact values stay unchanged.

**Example**

```midnite
Int.mul_div(5, 1, ~over = 2, ~mode = Arithmetic.TiesToEven) == 2
Dec.round(-2.5, ~places = 0, ~mode = Arithmetic.TiesAwayFromZero) == -3.0
Dec.round(-1.21, ~places = 1, ~mode = Arithmetic.Floor) == -1.3
Dec.round(1.21, ~places = 1, ~mode = Arithmetic.Ceiling) == 1.3
Float.round_to_int(-1.29f64, ~mode = Arithmetic.Truncate) == Some(-1)
```

**Stable** · Since 0.1.0
