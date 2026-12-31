# Rational

Exact fractions, even when the decimal expansion goes on forever.

A `Rational` has a numerator and a positive denominator with no common
factor greater than one. Zero is always `0/1`. Decimal literals like
`19.99` are exact by default. Use `/` for an exact quotient, as in
`1 / 3`. If the divisor might be zero, use `Rational.divide`.
Use `String.to_rational` for text.

- `add`: Add two fractions without rounding either one.
- `denominator`: The positive denominator in lowest terms.
- `divide`: Divide exactly, or give `None` for a zero divisor. Either operand can be an `Int` or a `Rational`, independently of the other.
- `from_ratio`: The exact ratio of two integers, or `None` for a zero denominator.
- `multiply`: Multiply two fractions.
- `negate`: The same magnitude with the opposite sign. Zero stays zero.
- `numerator`: The signed numerator in lowest terms.
- `power`: Raise a fraction to an integer power. An exponent of zero gives one. A negative exponent takes the reciprocal, giving `None` for a zero base.
- `subtract`: Subtract the right value from the left.
- `to_int`: The same number as an `Int`, or `None` if it isn't a whole number.
- `to_string`: An exact decimal if the expansion ends, otherwise a reduced fraction. Whole numbers keep `.0`. `String.to_rational` reads the result back.

## `add`

```midnite
fun add(left : Rational, right : Rational) : Rational
```

Add two fractions without rounding either one.

```
Rational.add(0.1, 0.2) == 0.3
```

## `denominator`

```midnite
fun denominator(value : Rational) : Int
```

The positive denominator in lowest terms.

```
Rational.denominator(-1.5) == 2
```

## `divide`

```midnite
fun divide(left : a, right : b) : Option<Rational> where a : Exact, b : Exact
```

Divide exactly, or give `None` for a zero divisor. Either operand can
be an `Int` or a `Rational`, independently of the other.

```
Rational.divide(1, 3) == Rational.from_ratio(1, ~over = 3)
Rational.divide(1.5, 2) == Some(0.75)
Rational.divide(1, 0) == None
```

## `from_ratio`

```midnite
fun from_ratio(n : Int, ~over : Int) : Option<Rational>
```

The exact ratio of two integers, or `None` for a zero denominator.

```
Rational.from_ratio(2, ~over = -4) == Rational.from_ratio(-1, ~over = 2)
Rational.from_ratio(0, ~over = -7) == Some(0)
Rational.from_ratio(1, ~over = 0) == None
```

## `multiply`

```midnite
fun multiply(left : Rational, right : Rational) : Rational
```

Multiply two fractions.

```
Rational.multiply(19.99, 3) == 59.97
```

## `negate`

```midnite
fun negate(value : Rational) : Rational
```

The same magnitude with the opposite sign. Zero stays zero.

```
Rational.negate(3) == -3
```

## `numerator`

```midnite
fun numerator(value : Rational) : Int
```

The signed numerator in lowest terms.

```
Rational.numerator(-1.5) == -3
```

## `power`

```midnite
fun power(base : Rational, ~exponent : Int) : Option<Rational>
```

Raise a fraction to an integer power. An exponent of zero gives one.
A negative exponent takes the reciprocal, giving `None` for a zero base.

```
Rational.power(-2, ~exponent = -3) == Some(-0.125)
Rational.power(0, ~exponent = -1) == None
```

## `subtract`

```midnite
fun subtract(left : Rational, right : Rational) : Rational
```

Subtract the right value from the left.

```
Rational.subtract(2, 5) == -3
```

## `to_int`

```midnite
fun to_int(value : Rational) : Option<Int>
```

The same number as an `Int`, or `None` if it isn't a whole number.

```
Rational.to_int(5.0) == Some(5)
Rational.to_int(1.5) == None
```

## `to_string`

```midnite
fun to_string(value : Rational) : String
```

An exact decimal if the expansion ends, otherwise a reduced fraction.
Whole numbers keep `.0`. `String.to_rational` reads the result back.

```
Rational.to_string(1 / 8) == "0.125"
Rational.to_string(5) == "5.0"
Rational.to_string(19.90) == "19.9"
Rational.to_string(2 / 6) == "1/3"
```
