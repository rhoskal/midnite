# NonZero

Check an exact number once and use it as a divisor, even in another function.

For a single division, `Int.divide`, `Int.modulo` and `Rational.divide`
handle a zero divisor directly.

- `NonZero`: A nonzero `Int` or `Rational`. Use it on the right of `/`, or for `NonZero<Int>` on the right of `div` and `mod` too. For other arithmetic use `NonZero.value`: a result such as `x - x` needn't be nonzero.
- `from`: Keep the number in its original type, or give `None` for zero.
- `value`: Recover the original number.

## `NonZero`

```midnite
type NonZero<a>
implement Eq for NonZero<a> where a : Eq
```

A nonzero `Int` or `Rational`. Use it on the right of `/`, or for
`NonZero<Int>` on the right of `div` and `mod` too. For other arithmetic
use `NonZero.value`: a result such as `x - x` needn't be nonzero.

```
NonZero.from(3) |> Option.map(fn (d) -> Pair(7 div d, 7 mod d)) == Some(Pair(2, 1))
```

## `from`

```midnite
fun from(x : a) : Option<NonZero<a>> where a : Exact
```

Keep the number in its original type, or give `None` for zero.

```
NonZero.from(0) == None
NonZero.from(-2) |> Option.map(fn (d) -> 7 div d) == Some(-4)
NonZero.from(1.5) |> Option.map(fn (d) -> 1 / d) == Some(2 / 3)
```

## `value`

```midnite
fun value(divisor : NonZero<a>) : a
```

Recover the original number.

```
NonZero.from(-1.5) |> Option.map(NonZero.value) == Some(-1.5)
```
