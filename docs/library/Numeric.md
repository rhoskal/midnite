# Numeric

Arithmetic that keeps the type of its input: `Int`, `Rational` or `Float`.

- `power`: Raise the base to an integer exponent. A negative exponent gives `None` for an `Int` or for rational zero. A `Float` always gives `Some`, even when the result is infinite or `NaN`.

## `power`

```midnite
fun power(base : a, exponent : Int) : Option<a> where a : Numeric
```

Raise the base to an integer exponent. A negative exponent gives `None`
for an `Int` or for rational zero. A `Float` always gives `Some`, even
when the result is infinite or `NaN`.

Use `^` when the precondition is known. For a floating-point exponent
use `Float.pow` instead.

```
Numeric.power(2, -1) == None
Numeric.power(2.0, -1) == Some(0.5)
Numeric.power(0.0, -1) == None
Numeric.power(0, 0) == Some(1)
Numeric.power(0 /. 1, -1) == Some(1 /. 0)
```
