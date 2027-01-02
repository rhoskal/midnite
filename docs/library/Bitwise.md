# Bitwise

Operations on the 64 bits of an `Int`.

Write `import Bitwise` to use these functions. The bits are those of a
signed integer in two's complement: the leftmost bit is the sign, and
`-1` has every bit set.

A shift discards the bits that pass either end. A rotation brings them
back at the other end. Both take a count `~by` from `0` through `63`.
Zero leaves the number unchanged. A count outside that range is a
runtime failure.

**14 stable** · Since 0.1.0

- `band`: The bits set in both `n` and `mask` (bitwise AND).
- `bnot`: Every bit of `n` inverted, including the sign bit (bitwise NOT).
- `bor`: The bits set in `n`, in `mask` or in both (bitwise OR).
- `bxor`: The bits set in exactly one of `n` and `mask` (bitwise exclusive OR).
- `count_ones`: The number of bits set in `n`, including the sign bit (Hamming weight).
- `count_zeros`: The number of zeros among all 64 bits of `n`.
- `hamming_distance`: The number of bit positions where `left` and `right` differ.
- `leading_zeros`: The number of consecutive zeros starting at the sign bit of `n`.
- `rotate_left`: Rotate `n` left, wrapping the leftmost bits around to the right.
- `rotate_right`: Rotate `n` right, wrapping the rightmost bits around to the left.
- `shift_left`: Shift `n` left, filling with zeros on the right.
- `shift_right`: Shift `n` right, filling with copies of the sign bit.
- `shift_right_logical`: Shift `n` right, filling with zeros even when `n` is negative.
- `trailing_zeros`: The number of consecutive zeros starting at the rightmost bit of `n`.

## `band`

```midnite
fun band(n : Int, ~mask : Int) : Int
```

The bits set in both `n` and `mask` (bitwise AND).

**Example**

```midnite
Bitwise.band(0b1100, ~mask = 0b1010) == 0b1000
```

**Stable** · Since 0.1.0

## `bnot`

```midnite
fun bnot(n : Int) : Int
```

Every bit of `n` inverted, including the sign bit (bitwise NOT).

**Example**

```midnite
Bitwise.bnot(0) == -1
Bitwise.bnot(-0x8000_0000_0000_0000) == 0x7FFF_FFFF_FFFF_FFFF
```

**Stable** · Since 0.1.0

## `bor`

```midnite
fun bor(n : Int, ~mask : Int) : Int
```

The bits set in `n`, in `mask` or in both (bitwise OR).

**Example**

```midnite
Bitwise.bor(0b1100, ~mask = 0b1010) == 0b1110
```

**Stable** · Since 0.1.0

## `bxor`

```midnite
fun bxor(n : Int, ~mask : Int) : Int
```

The bits set in exactly one of `n` and `mask` (bitwise exclusive OR).

**Example**

```midnite
Bitwise.bxor(0b1100, ~mask = 0b1010) == 0b0110
```

**Stable** · Since 0.1.0

## `count_ones`

```midnite
fun count_ones(n : Int) : Int
```

The number of bits set in `n`, including the sign bit (Hamming weight).

**Example**

```midnite
Bitwise.count_ones(0b1011) == 3
Bitwise.count_ones(0) == 0
Bitwise.count_ones(-1) == 64
```

**Stable** · Since 0.1.0

## `count_zeros`

```midnite
fun count_zeros(n : Int) : Int
```

The number of zeros among all 64 bits of `n`.

**Example**

```midnite
Bitwise.count_zeros(0b101100) == 61
Bitwise.count_zeros(0) == 64
Bitwise.count_zeros(-1) == 0
```

**Stable** · Since 0.1.0

## `hamming_distance`

```midnite
fun hamming_distance(left : Int, right : Int) : Int
```

The number of bit positions where `left` and `right` differ.

**Example**

```midnite
Bitwise.hamming_distance(0b1100, 0b1010) == 2
Bitwise.hamming_distance(42, 42) == 0
Bitwise.hamming_distance(0, -1) == 64
```

**Stable** · Since 0.1.0

## `leading_zeros`

```midnite
fun leading_zeros(n : Int) : Int
```

The number of consecutive zeros starting at the sign bit of `n`.

Zero has 64 leading zeros. A negative `Int` has none.

**Example**

```midnite
Bitwise.leading_zeros(0b101100) == 58
Bitwise.leading_zeros(0) == 64
Bitwise.leading_zeros(-1) == 0
```

**Stable** · Since 0.1.0

## `rotate_left`

```midnite
fun rotate_left(n : Int, ~by : Int) : Int
```

Rotate `n` left, wrapping the leftmost bits around to the right.

A count outside `0` through `63` is a runtime failure.

**Example**

```midnite
Bitwise.rotate_left(0x1200_0000_0000_0034, ~by = 8) == 0x3412
Bitwise.rotate_left(-0x8000_0000_0000_0000, ~by = 1) == 1
Bitwise.rotate_left(42, ~by = 0) == 42
```

**Stable** · Since 0.1.0

## `rotate_right`

```midnite
fun rotate_right(n : Int, ~by : Int) : Int
```

Rotate `n` right, wrapping the rightmost bits around to the left.

A count outside `0` through `63` is a runtime failure.

**Example**

```midnite
Bitwise.rotate_right(0x3412, ~by = 8) == 0x1200_0000_0000_0034
Bitwise.rotate_right(1, ~by = 1) == -0x8000_0000_0000_0000
11 |> Bitwise.rotate_left(~by = 63) |> Bitwise.rotate_right(~by = 63) == 11
```

**Stable** · Since 0.1.0

## `shift_left`

```midnite
fun shift_left(n : Int, ~by : Int) : Int
```

Shift `n` left, filling with zeros on the right.

Bits shifted past the sign bit are discarded without overflow.
A count outside `0` through `63` is a runtime failure.

**Example**

```midnite
Bitwise.shift_left(0b101, ~by = 2) == 0b10100
Bitwise.shift_left(1, ~by = 63) == -0x8000_0000_0000_0000
Bitwise.shift_left(-0x8000_0000_0000_0000, ~by = 1) == 0
```

**Stable** · Since 0.1.0

## `shift_right`

```midnite
fun shift_right(n : Int, ~by : Int) : Int
```

Shift `n` right, filling with copies of the sign bit.

A negative number stays negative. Use `shift_right_logical` to fill
with zeros instead. A count outside `0` through `63` is a runtime failure.

**Example**

```midnite
Bitwise.shift_right(-3, ~by = 1) == -2
Bitwise.shift_right(-1, ~by = 1) == -1
```

**Stable** · Since 0.1.0

## `shift_right_logical`

```midnite
fun shift_right_logical(n : Int, ~by : Int) : Int
```

Shift `n` right, filling with zeros even when `n` is negative.

A count outside `0` through `63` is a runtime failure.

**Example**

```midnite
Bitwise.shift_right_logical(-1, ~by = 1) == 0x7FFF_FFFF_FFFF_FFFF
Bitwise.shift_right_logical(-1, ~by = 0) == -1
```

**Stable** · Since 0.1.0

## `trailing_zeros`

```midnite
fun trailing_zeros(n : Int) : Int
```

The number of consecutive zeros starting at the rightmost bit of `n`.

Zero has 64 trailing zeros. An odd `Int` has none.

**Example**

```midnite
Bitwise.trailing_zeros(0b101100) == 2
Bitwise.trailing_zeros(0) == 64
Bitwise.trailing_zeros(-8) == 3
```

**Stable** · Since 0.1.0
