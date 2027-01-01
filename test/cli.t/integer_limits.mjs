import assert from "node:assert/strict";
import {
  high, low, add, subtract, multiply, negate, quotient, remainder, power,
  negated_power, abs, gcd, lcm, product, nearest, down, up, whole_part, halved,
  band, bor, bxor, bnot, shift_left, shift_right, shift_right_logical,
  rotate_left, rotate_right,
  count_ones, count_zeros, leading_zeros, trailing_zeros, hamming_distance,
} from "./integers.mjs";

assert.equal(low, -(2n ** 63n));
assert.equal(high, 2n ** 63n - 1n);
assert.equal(add(high, low), -1n);
assert.equal(subtract(-1n, high), low);
assert.equal(multiply(low / 2n, 2n), low);
assert.equal(negate(high), low + 1n);

// The mathematical identity holds even when the product, or the quotient
// itself, would not fit in an Int. Form it here with unbounded integers.
for (const a of [low, low + 1n, -1n, 0n, 1n, high - 1n, high]) {
  for (const b of [low, -3n, -2n, -1n, 1n, 2n, 3n, high]) {
    const r = remainder(a, b);
    assert.ok(b < 0n ? b < r && r <= 0n : 0n <= r && r < b);
    if (a === low && b === -1n) assert.equal(r, 0n);
    else assert.equal(quotient(a, b) * b + r, a);
  }
}

assert.equal(power(0n, 0n), 1n);
assert.equal(power(0n, high), 0n);
assert.equal(power(-1n, high), -1n);
assert.equal(power(high, 1n), high);
assert.equal(power(low, 1n), low);
assert.equal(power(-2n, 63n), low);
for (const attempt of [
  () => add(high, 1n),
  () => subtract(low, 1n),
  () => multiply(low, -1n),
  () => multiply(high, high),
  () => negate(low),
  () => abs(low),
  () => gcd(low, 0n),
  () => lcm(low, 1n),
  () => lcm(high, 2n),
  () => product(high),
  () => quotient(low, -1n),
  () => power(2n, 63n),
  () => power(2n, high),
  negated_power,
]) {
  assert.throws(attempt, { message: "integer overflow" });
}

// A Number would lose the lowest bit of this mask. Set and clear the sign
// bit without disturbing either of the other two.
const mask = 2n ** 53n + 1n;
assert.equal(band(low + mask, high), mask);
assert.equal(bor(low, mask), low + mask);
assert.equal(bxor(low, high), -1n);
assert.equal(bnot(high), low);
assert.equal(bnot(low), high);
assert.equal(count_ones(low + mask), 3n);
assert.equal(count_zeros(low + mask), 61n);
assert.equal(hamming_distance(mask, low + mask), 1n);
for (let by = 0n; by < 64n; by++) {
  const bit = 2n ** by;
  const signedBit = by === 63n ? low : bit;
  const fromTop = 2n ** (63n - by);
  assert.equal(leading_zeros(signedBit), 63n - by);
  assert.equal(trailing_zeros(signedBit), by);
  assert.equal(shift_left(1n, by), signedBit);
  assert.equal(shift_left(high, by), by === 0n ? high : -bit);
  assert.equal(shift_right(low, by), -fromTop);
  assert.equal(shift_right_logical(low, by), by === 0n ? low : fromTop);
  assert.equal(rotate_left(1n, by), signedBit);
  assert.equal(rotate_right(signedBit, by), 1n);
  for (const n of [low, low + mask, -1n, 0n, 1n, high]) {
    assert.equal(rotate_right(rotate_left(n, by), by), n);
    assert.equal(rotate_left(rotate_right(n, by), by), n);
  }
  // `-bit` has `by` trailing zeros and every higher bit set.
  assert.equal(count_ones(-bit), 64n - by);
  assert.equal(count_zeros(-bit), by);
  assert.equal(trailing_zeros(-bit), by);
  assert.equal(hamming_distance(-bit, -1n), by);
}
for (const move of [
  shift_left, shift_right, shift_right_logical, rotate_left, rotate_right,
]) {
  for (const by of [low, -1n, 64n, high]) {
    assert.throws(() => move(1n, by), {
      message: "shift count must be between 0 and 63",
    });
  }
}

// Ties go to the even significand, in either direction.
assert.equal(halved(2n ** 53n + 1n), 2 ** 52);
assert.equal(halved(2n ** 53n + 3n), 2 ** 52 + 2);

// The upper endpoint rounds up to 2^63 as a Float. Its predecessor among
// Floats still fits, as does the lower endpoint, exactly.
assert.equal(halved(high), 2 ** 62);
for (const convert of [nearest, down, up, whole_part]) {
  assert.equal(convert(-0), 0n);
  assert.equal(convert(-(2 ** 63)), low);
  assert.equal(convert(2 ** 63 - 1024), high - 1023n);
  for (const x of [2 ** 63, -(2 ** 63) - 2048, Infinity, -Infinity, NaN]) {
    assert.throws(() => convert(x), { message: `cannot convert ${x} to an Int` });
  }
}
