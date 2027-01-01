import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { count, power } from "./powers.mjs";

const bytes = Buffer.alloc(8);
function bits(x) {
  bytes.writeDoubleBE(x);
  return bytes.toString("hex");
}

const inputs = [], answers = [];
function check(x, y) {
  const integer = typeof y === "bigint";
  inputs.push(integer ? `i ${bits(x)} ${y}` : `f ${bits(x)} ${bits(y)}`);
  answers.push(integer ? count(x, y) : power(x, y));
}

const above = 1.0000000000000002, below = 0.9999999999999999;
const smallest = Number.MIN_VALUE;
for (const x of [NaN, Infinity, 0, smallest, below, 1, above, 2, Number.MAX_VALUE]) {
  for (const base of [x, -x]) {
    for (const n of [-(1n << 63n), -1075n, -3n, -2n, -1n, 0n, 1n, 2n, 3n, 1024n,
                     9007199254740993n, (1n << 63n) - 1n]) {
      check(base, n);
      check(base, Number(n));
    }
    for (const y of [NaN, -Infinity, Infinity, -0, -smallest, smallest, -0.5, 0.5,
                     0.49999999999999994, 2.5, 1.0503208545953324e-19]) {
      check(base, y);
    }
  }
}

// Neighbours at the range limits, and powers close enough to a midpoint
// to require more than the initial 128 bits in the native reference.
for (const n of [3196577161300664269n, -3355781687888880948n]) {
  check(above, n);
  check(above, n + 1n);
}
check(below, -1443539356675194305n);
check(above, -3167642000000000000n);
check(7.43486665821814e-100, 2.432008100798311e-19);
check(4.926920114766696e-248, 1.25);

// Reproducible binary64 bases with small fractional exponents. For large
// signed counts, use neighbours of one so the results don't all saturate.
let state = 0x5eed1234n;
function word() {
  state = BigInt.asUintN(64, 6364136223846793005n * state + 1442695040888963407n);
  return state;
}
for (let i = 0; i < 256; i++) {
  bytes.writeBigUInt64BE(word());
  const x = bytes.readDoubleBE();
  check(x, BigInt(i % 9 - 4));
  check(Math.abs(x), Number(word() >> 11n) / 2 ** 51 - 2);
  const n = BigInt.asIntN(63, word());
  check(above, n);
  check(-below, n);
}

const native = execFileSync("../native/power", { input: inputs.join("\n"), encoding: "utf8" });
const lines = native.trimEnd().split("\n");
assert.equal(lines.length, answers.length);
// Strict equality here uses Object.is: zeros must agree in sign, NaNs match.
lines.forEach((line, i) => {
  const expected = Buffer.from(line, "hex").readDoubleBE();
  assert.equal(answers[i], expected, inputs[i]);
});
