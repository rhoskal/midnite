import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { closeSync, constants, mkdtempSync, openSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setImmediate } from "node:timers/promises";
import { pathToFileURL } from "node:url";
import { session } from "./client.mjs";

// A FIFO writer connects only when the compiler has started reading the
// import. Hold it open until the editor's request has been answered.
async function blockImport(path, exercise) {
  const deadline = performance.now() + 4000;
  let fd;
  while (fd === undefined) {
    try {
      fd = openSync(path, constants.O_WRONLY | constants.O_NONBLOCK);
    } catch (error) {
      if (error.code !== "ENXIO" || performance.now() > deadline) throw error;
      await setImmediate();
    }
  }
  try {
    await exercise();
  } finally {
    closeSync(fd);
  }
}

await session(async ({ request, notify, publication }) => {
  const dir = mkdtempSync(join(tmpdir(), "midnite busy "));
  try {
    const slow = join(dir, "Slow.nite");
    execFileSync("mkfifo", [slow]);
    const uri = pathToFileURL(join(dir, "Main.nite")).href;
    const text = "import Slow\nmain = Slow.value";
    const capabilities = { textDocument: { publishDiagnostics: { versionSupport: true } } };
    await request(0, "initialize", { capabilities });
    notify("initialized", {});
    notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 1, text } });
    await blockImport(slow, async () => {
      notify("textDocument/didChange", {
        textDocument: { uri, version: 2 }, contentChanges: [{ text: 'main=1+"bad"' }],
      });
      const reply = await request(1, "textDocument/formatting", {
        textDocument: { uri }, options: { tabSize: 4, insertSpaces: true },
      });
      assert.equal(reply.result[0].newText, 'main = 1 + "bad"\n');
    });
    // The empty import would produce an error on Slow. Only v2 may publish.
    const current = await publication();
    assert.equal(current.uri, uri);
    assert.equal(current.version, 2);
    assert.match(current.diagnostics[0].message, /needs an Int/);
    notify("textDocument/didSave", { textDocument: { uri }, text });
    await blockImport(slow, async () => {
      assert.equal((await request(2, "shutdown")).result, null);
      notify("exit");
    });
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
