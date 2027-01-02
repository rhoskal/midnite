# Arithmetic

Errors shared by the `try_` functions in `Int` and `Dec`.

Use `<-` to combine integer and decimal steps. The first `Err` stops
the calculation. Write `import Arithmetic` to name the error type or
match a particular error.

**Example**

```midnite
(let
   Ok(count) <- Int.try_multiply(2, 3)
 in Dec.try_multiply(1.25, Int.to_dec(count))) == Ok(7.50)
```

**1 stable** · Since 0.1.0

- `Error`: Why an integer or decimal operation failed.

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
