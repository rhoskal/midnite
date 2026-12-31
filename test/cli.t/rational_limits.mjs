import assert from "node:assert/strict";
import { add_cents, halfway, parts, whole } from "./fractions.mjs";

// Always check the entire result. With --measure, report the median of
// seven runs after two warmups, excluding module loading and verification.
const measure = process.argv.includes("--measure");
function check(name, loop, steps, start, numerator, denominator) {
  const times = [];
  for (let i = 0; i < (measure ? 9 : 1); i++) {
    const before = performance.now();
    const value = loop(steps, start);
    const elapsed = performance.now() - before;
    const pair = parts(value);
    assert.equal(pair.$0, numerator);
    assert.equal(pair.$1, denominator);
    if (i >= 2) times.push(elapsed);
  }
  if (measure) {
    times.sort((a, b) => a - b);
    console.log(`${name}, ${steps} steps: ${times[3].toFixed(2)} ms`);
  }
}

const zero = whole(0n), one = whole(1n);
check("add cents", add_cents, 1_000_000n, zero, 10_000n, 1n);
check("fixed", halfway, 1_000_000n, one, 1n, 1n);
for (const n of [4096n, 8192n, 16384n, 32768n, 65536n]) {
  const d = 1n << n;
  check("growing", halfway, n, zero, d - 1n, d);
}
