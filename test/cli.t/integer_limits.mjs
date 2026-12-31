import assert from "node:assert/strict";
import {
  high, low, add, subtract, multiply, negate, quotient, remainder, power,
  negated_power, nearest, down, up, whole_part, halved,
  exact_float, exact_integer, as_ratio, as_float,
  band, bor, bxor, bnot, shift_left, shift_right, shift_right_logical,
  rotate_left, rotate_right,
  count_ones, count_zeros, leading_zeros, trailing_zeros, hamming_distance,
} from "./integers.mjs";

// Both sides of the old signed boundary, as arguments and results.
assert.equal(low, -(2n ** 63n));
assert.equal(high, 2n ** 63n - 1n);
assert.equal(add(high, 1n), -low);
assert.equal(subtract(low, 1n), low - 1n);
assert.equal(multiply(low, -1n), -low);
assert.equal(multiply(high, high), high * high);
assert.equal(negate(low), -low);
assert.equal(negated_power(), low);

const wide = 2n ** 256n + 1n;
for (const a of [-wide, low, low + 1n, -1n, 0n, 1n, high, wide]) {
  for (const b of [-wide, low, -3n, -2n, -1n, 1n, 2n, 3n, high, wide]) {
    const r = remainder(a, b);
    assert.ok(b < 0n ? b < r && r <= 0n : 0n <= r && r < b);
    assert.equal(quotient(a, b) * b + r, a);
  }
}

assert.equal(power(0n, 0n), 1n);
assert.equal(power(0n, wide), 0n);
assert.equal(power(-1n, wide), -1n);
assert.equal(power(wide, 3n), wide ** 3n);
assert.equal(power(-2n, 129n), -(2n ** 129n));

// A Number would lose the lowest bit of this mask. No implicit word size
// should clear the highest one, even through a function passed as a value.
const mask = wide + 2n ** 53n;
assert.equal(band(mask, wide), wide);
assert.equal(bor(2n ** 53n, wide), mask);
assert.equal(bxor(mask, wide), 2n ** 53n);
assert.equal(bnot(mask), -mask - 1n);
assert.equal(shift_right(-mask, wide), -1n);
assert.equal(shift_right(mask, wide), 0n);
assert.equal(shift_left(0n, wide), 0n);
// Counts too large for a nonzero result on this host must not be masked.
assert.throws(() => shift_left(1n, wide), RangeError);
assert.throws(() => power(2n, wide), RangeError);
for (const width of [8n, 64n, 129n]) {
  const top = 2n ** (width - 1n);
  const all = top * 2n - 1n;
  for (let by = 0n; by < width; by++) {
    const bit = 2n ** by;
    assert.equal(leading_zeros(bit, width), width - by - 1n);
    assert.equal(trailing_zeros(bit, width), by);
    assert.equal(shift_left(1n, by), bit);
    assert.equal(shift_left(-top, by), -top * bit);
    assert.equal(shift_right(-top, by), -top / bit);
    assert.equal(shift_right_logical(-top, width, by), top / bit);
    assert.equal(rotate_left(1n, width, by), bit);
    assert.equal(rotate_right(bit, width, by), 1n);
    for (const n of [-wide, -top, -1n, 0n, 1n, mask]) {
      assert.equal(rotate_right(rotate_left(n, width, by), width, by), n & all);
      assert.equal(rotate_left(rotate_right(n, width, by), width, by), n & all);
    }
    assert.equal(count_ones(-bit, width), width - by);
    assert.equal(count_zeros(-bit, width), by);
    assert.equal(trailing_zeros(-bit, width), by);
    assert.equal(hamming_distance(-bit, -1n, width), by);
  }
}
for (const invalid of [-wide, -1n]) {
  for (const attempt of [
    () => shift_left(1n, invalid),
    () => shift_right(1n, invalid),
    () => shift_right_logical(1n, 8n, invalid),
    () => shift_right_logical(1n, invalid, 0n),
    () => rotate_left(0n, invalid, 0n),
    () => count_ones(0n, invalid),
  ]) {
    assert.throws(attempt, { message: "shift count or bit width cannot be negative" });
  }
}

// Only explicit approximation rounds, including ties in both directions.
assert.equal(halved(2n ** 53n + 1n), 2 ** 52);
assert.equal(halved(2n ** 53n + 3n), 2 ** 52 + 2);
assert.equal(halved(high), 2 ** 62);
assert.equal(halved(wide), 2 ** 255);
assert.equal(halved(10n ** 400n), Infinity);
function some(option) {
  assert.equal(option.$, "Some");
  return option.$0;
}
for (const convert of [nearest, down, up, whole_part, exact_integer]) {
  for (const x of [-0, 2 ** 63, -(2 ** 63) - 2048, 1e300, -Number.MAX_VALUE]) {
    assert.equal(some(convert(x)), BigInt(x));
  }
  for (const x of [Infinity, -Infinity, NaN]) {
    assert.equal(convert(x).$, "None");
  }
}
for (const x of [0, -0, Number.MIN_VALUE, -(2 ** -1022), 0.1, -0.5, 1e300, Number.MAX_VALUE]) {
  assert.equal(some(as_float(some(as_ratio(x)))), x === 0 ? 0 : x);
}
for (const x of [Infinity, -Infinity, NaN]) assert.equal(as_ratio(x).$, "None");
assert.equal(exact_integer(Number.MIN_VALUE).$, "None");
for (const n of [0n, -low, 2n ** 53n + 2n, BigInt(Number.MAX_VALUE)]) {
  assert.equal(some(exact_float(n)), Number(n));
}
for (const n of [high, wide, 2n ** 1024n]) assert.equal(exact_float(n).$, "None");
