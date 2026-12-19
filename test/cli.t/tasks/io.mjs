import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { readFileSync } from "node:fs";

// A watchdog for a stuck command, not a timing assertion. In particular a
// read must not hold up the alarm, or require closing stdin to let Node exit.
async function run(file, args, exercise, status = 0) {
  const child = spawn("midnite", ["run", `tasks/${file}.nite`, ...args], {
    detached: true, stdio: ["pipe", "pipe", "inherit"],
  });
  const watchdog = setTimeout(() => {
    console.error(`${file} did not finish`);
    process.kill(-child.pid, "SIGKILL");
  }, 10000);
  try {
    const exit = once(child, "close");
    let output = "";
    child.stdout.setEncoding("utf8");
    child.stdout.on("data", text => { output += text; });
    exercise?.(child, () => output);
    assert.deepEqual(await exit, [status, null]);
    return output;
  } finally {
    clearTimeout(watchdog);
  }
}

assert.equal(await run("timeout", []), "");

// Complete the first character only after cancellation, then give the next
// two readers a bad line and a final line with no newline.
assert.equal(await run("input", [], (child, output) => {
  child.stdin.write(Buffer.from([0x61, 0xe2]));
  child.stdout.on("data", () => {
    if (output() === "released\nexpired\n") {
      child.stdin.end(Buffer.concat([Buffer.from([0x82, 0xac, 13, 10, 0xff, 10]), Buffer.from("tail")]));
    }
  });
}), "released\nexpired\n");

const lines = (await run("output", [])).split("\n");
assert.deepEqual(lines.sort(), ["", "!".repeat(100000), "😀".repeat(100000)]);

// Signal just the command, then the whole group as a terminal would.
// The first interrupt lets cleanup use the original grant. A second can
// force termination even while cleanup is waiting for input.
for (const force of [false, true]) {
  const output = await run("interrupt", ["--allow-write=closed"], (child, text) => {
    child.stdout.on("data", () => {
      if (text() === "ready\n") {
        if (force) process.kill(-child.pid, "SIGINT");
        else child.kill("SIGINT");
      } else if (text() === "ready\nclosing\n") {
        if (force) child.kill("SIGINT");
        else child.stdin.end("finish\n");
      }
    });
  }, 130);
  assert.equal(output, "ready\nclosing\n");
  if (!force) assert.equal(readFileSync("closed", "utf8"), "released");
}
