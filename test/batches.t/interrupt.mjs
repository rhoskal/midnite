import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdirSync, readdirSync } from "node:fs";
import { resolve } from "node:path";

const scratch = resolve("scratch");
mkdirSync(scratch);
for (const closePipe of [false, true]) {
  const child = spawn("midnite", ["test", "--verbose"], {
    detached: true, stdio: ["ignore", "pipe", "inherit"],
    env: { ...process.env, TMPDIR: scratch },
  });
  const watchdog = setTimeout(() => {
    console.error("no progress or the interrupt was lost");
    process.kill(-child.pid, "SIGKILL");
  }, 10000);
  try {
    const exit = once(child, "close");
    if (closePipe) {
      child.stdout.destroy();
      assert.deepEqual(await exit, [null, "SIGPIPE"]);
    } else {
      let output = "";
      child.stdout.setEncoding("utf8");
      child.stdout.on("data", text => {
        output += text;
        if (output === "PASS  FirstTest  1 test\n") child.kill("SIGINT");
      });
      assert.deepEqual(await exit, [130, null]);
      assert.equal(output, "PASS  FirstTest  1 test\n");
    }
    assert.deepEqual(readdirSync(scratch).filter(name => name.startsWith("midnite-")), []);
  } finally {
    clearTimeout(watchdog);
    // Don't leave the infinite loop running even if the assertion failed.
    assert.throws(() => process.kill(-child.pid, "SIGKILL"), { code: "ESRCH" });
  }
}
