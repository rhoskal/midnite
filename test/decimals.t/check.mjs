import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import * as dec from "./decimal.mjs";

// Only the explicit Float keeps the JavaScript number representation.
assert.equal(dec.rate, 1250000000000000000n);
assert.equal(dec.binary_rate, 1.25);
const unit = 10n ** 18n;
const low = -(2n ** 127n);
const high = -low - 1n;
const smallest = "-170141183460469231731.687303715884105728";
const largest = "170141183460469231731.687303715884105727";
assert.equal(dec.write(low), smallest);
assert.equal(dec.write(high), largest);
assert.throws(() => dec.abs(low), /decimal overflow/);
assert.throws(() => dec.product(high), /decimal overflow/);
assert.throws(() => dec.intermediate(high), /decimal overflow/);
assert.throws(() => dec.argument(high), /decimal overflow/);
assert.deepEqual(dec.read(smallest), { $: "Some", $0: low });
assert.deepEqual(dec.read(largest), { $: "Some", $0: high });
assert.deepEqual(dec.read("-170141183460469231731.687303715884105729"), { $: "None" });
assert.deepEqual(dec.read("170141183460469231731.687303715884105728"), { $: "None" });
for (const n of [-(2n ** 63n), 0n, 2n ** 53n + 1n, 2n ** 63n - 1n]) {
  assert.equal(dec.from_int(n), n * unit);
}

// Exact model: compare the distances to the two neighbouring ticks, in
// units of 1/d of a tick. Only the chosen tick has to fit. No JS floats.
function nearest(n, d, tiesAway = false) {
  if (d === 0n) return "DivisionByZero";
  if (d < 0n) return nearest(-n, -d, tiesAway);
  const below = n >= 0n ? n / d : (n - d + 1n) / d;
  const above = below + 1n;
  const down = n - below * d, up = above * d - n;
  if (down !== up) return down < up ? below : above;
  if (tiesAway) return n < 0n ? below : above;
  return below % 2n === 0n ? below : above;
}

const inputs = [], answers = [];
function check(op, a, b, expected) {
  checkCall(op, [a, b], `${op} ${a} ${b}`, expected);
}

function checkCall(op, args, input, expected) {
  if (typeof expected === "bigint" && (expected < low || expected > high)) expected = "Overflow";
  const result = typeof expected === "bigint"
    ? { $: "Ok", $0: expected }
    : { $: "Err", $0: { $: expected } };
  assert.deepEqual(dec[op](...args), result, input);
  const run = () => dec[`op_${op}`](...args);
  if (expected === "Overflow") assert.throws(run, /decimal overflow/, input);
  else if (expected === "DivisionByZero") assert.throws(run, /division by zero/, input);
  else if (expected === "InvalidPlaces") assert.throws(run, /decimal places/, input);
  else assert.equal(run(), expected, input);
  inputs.push(input);
  answers.push(String(expected));
}

function arithmetic(a, b) {
  check("add", a, b, a + b);
  check("subtract", a, b, a - b);
  check("multiply", a, b, nearest(a * b, unit));
  check("divide", a, b, nearest(a * unit, b));
}

const modes = {
  round: "TiesToEven", round_away: "TiesAwayFromZero",
  floor: "Floor", ceiling: "Ceiling", truncate: "Truncate",
};

// Compare distances to multiples of step, without first rounding n/d to ticks.
function roundings(n, d, places, test) {
  const invalidPlaces = places < 0n || places > 18n;
  if (invalidPlaces || d === 0n) {
    const error = invalidPlaces ? "InvalidPlaces" : "DivisionByZero";
    for (const mode of Object.keys(modes)) test(mode, error);
    return;
  }
  if (d < 0n) return roundings(-n, -d, places, test);
  const step = 10n ** (18n - places), width = d * step;
  const below = (n >= 0n ? n : n - width + 1n) / width * step;
  const above = below * d === n ? below : below + step;
  test("round", nearest(n, width) * step);
  test("round_away", nearest(n, width, true) * step);
  test("floor", below);
  test("ceiling", above);
  test("truncate", n < 0n ? above : below);
}

function rounding(a, places) {
  roundings(a, 1n, places, (op, expected) => check(op, a, places, expected));
}

function mulDiv(a, times, over, places) {
  roundings(a * times, over, places, (mode, expected) => {
    const input = `mul_div ${a} ${times} ${over} ${places} ${mode}`;
    checkCall("mul_div", [a, times, over, places, { $: modes[mode] }], input, expected);
  });
}

const bytes = Buffer.alloc(8);
function fromFloat(x, places) {
  bytes.writeDoubleBE(x);
  const bits = bytes.readBigUInt64BE();
  function test(mode, ticks) {
    const fits = typeof ticks === "bigint" && low <= ticks && ticks <= high;
    const expected = fits ? { $: "Some", $0: ticks } : { $: "None" };
    assert.deepEqual(dec.from_float(x, places, { $: modes[mode] }), expected,
                     `from_float ${x} ${places} ${mode}`);
    inputs.push(`from_float ${bits} ${places} ${mode}`);
    answers.push(fits ? String(ticks) : "None");
  }
  if (!Number.isFinite(x)) {
    for (const mode of Object.keys(modes)) test(mode);
    return;
  }
  // Recover an exact fraction independently of the binary64 layout. Doubling
  // is exact and stops as soon as the last fractional bit reaches the units.
  let n = x, d = 1n;
  while (!Number.isInteger(n)) { n *= 2; d *= 2n; }
  roundings(BigInt(n) * unit, d, places, test);
}

for (let places = 0n; places <= 18n; places++) {
  // Multiplication by 10^places would give exactly 5^places / 2 at the tie.
  const tie = 2 ** (-Number(places) - 1);
  for (const x of [0, Number.MIN_VALUE, 2 ** -61, 5e-19, 0.005, 0.1, 2.675,
                   tie * (1 - 2 ** -53), tie, tie * (1 + 2 ** -52), 3 * tie,
                   2 ** 52 - 0.5, 2 ** 52, 1.701411834604692e20, 1.7014118346046924e20,
                   Number.MAX_VALUE, Infinity, NaN]) {
    fromFloat(x, places);
    fromFloat(-x, places);
  }
}

const values = [low, low + 1n, -2n * unit, -unit, -unit / 2n, -3n, -1n, 0n,
  1n, 3n, unit / 2n, unit, unit + 1n, 2n * unit, 100n * unit, high - 1n, high];
for (const a of values) {
  assert.deepEqual(dec.read(dec.write(a)), { $: "Some", $0: a });
  check("negate", a, 0n, -a);
  for (const b of values) arithmetic(a, b);
  for (let places = 0n; places <= 18n; places++) {
    rounding(a, places);
    mulDiv(a, low, low, places); // Same value, with a full-width product and divisor.
  }
  check("power", a, 0n, unit);
  check("power", a, 1n, a); // No unused final square.
  check("power", a, -1n, nearest(unit * unit, a));
}

for (const places of [-(2n ** 63n), -1n, 19n, 2n ** 63n - 1n]) {
  rounding(unit, places);
  fromFloat(0, places);
  mulDiv(high, low, 0n, places); // Invalid places take precedence.
}

mulDiv(3000000010000000000n, 2999999990000000000n, 600n * unit, 2n);
mulDiv(low, low, 0n, 18n);
mulDiv(low, -unit, unit, 0n); // Truncation brings an oversized quotient back into range.
mulDiv(high - 1n, high - 1n, high - 2n, 18n); // Just above the largest Dec.
for (const offset of [-1n, 0n, 1n]) {
  mulDiv(1010000000000000000n + offset, unit, -2n * unit, 2n);
}

// Reproducible operands across the full range. Vary their widths too:
// the product of two full-width samples would almost always overflow.
let seed = 0x5eed1234;
function word() {
  seed ^= seed << 13;
  seed ^= seed >>> 17;
  seed ^= seed << 5;
  return seed >>> 0;
}
function ticks() {
  let n = 0n;
  for (let i = 0; i < 4; i++) n = (n << 32n) | BigInt(word());
  return BigInt.asIntN(1 + word() % 128, n);
}
for (let i = 0; i < 1024; i++) {
  const a = ticks(), b = ticks();
  assert.deepEqual(dec.read(dec.write(a)), { $: "Some", $0: a });
  arithmetic(a, b);
  rounding(a, BigInt(word() % 19));
}
for (let i = 0; i < 1024; i++) {
  mulDiv(ticks(), ticks(), ticks(), BigInt(word() % 19));
}
for (let i = 0; i < 1024; i++) {
  bytes.writeUInt32BE(word());
  bytes.writeUInt32BE(word(), 4);
  fromFloat(bytes.readDoubleBE(), BigInt(word() % 19));
}

// Golden results from exact fractions rounded at each step, not from the
// power function under test. In particular the second exact power would
// overflow if evaluated first and rounded just once.
check("power", 1000136986301369863n, 10950n, 4481228688524513964n);
check("power", 2815616770601183486n, 45n, 170141183460469231650593193101096056239n);
check("power", 1100000000000000000n, -8n, 466507380209733414n);
check("power", -2n * unit, -3n, -unit / 8n);
check("power", -unit, -(2n ** 63n), unit);
check("power", 0n, -2n, "DivisionByZero");
check("power", 2n * unit, 2n ** 63n - 1n, "Overflow");
check("power", 10n ** 8n, -2n, 10n ** 38n); // Reciprocal before squaring.

// An underflow is a value; using it as a divisor is a separate failure.
check("multiply", 10n ** 8n, 10n ** 8n, 0n);
check("divide", unit, 0n, "DivisionByZero");

// Removing tax directly or via a rounded reciprocal, then posting cents.
check("divide", 3090000000000000000n, 1200000000000000000n, 2575000000000000000n);
check("round", 2575000000000000000n, 2n, 2580000000000000000n);
check("divide", unit, 1200000000000000000n, 833333333333333333n);
check("multiply", 3090000000000000000n, 833333333333333333n, 2574999999999999999n);
check("round", 2574999999999999999n, 2n, 2570000000000000000n);
check("divide", 1010000000000000001n, 2n * unit, 505000000000000000n);
check("round", 505000000000000000n, 2n, 500000000000000000n);

const native = execFileSync("../native/dec", { input: inputs.join("\n"), encoding: "utf8" });
const lines = native.trimEnd().split("\n");
assert.equal(lines.length, answers.length);
lines.forEach((line, i) => assert.equal(line, answers[i], inputs[i]));
