import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { closeSync, constants, mkdtempSync, openSync, rmSync, writeSync } from "node:fs";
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
    await exercise(fd);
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
    const capabilities = {
      workspace: { workspaceEdit: { documentChanges: true } },
      textDocument: {
        publishDiagnostics: { versionSupport: true },
        codeAction: { codeActionLiteralSupport: { codeActionKind: { valueSet: ["quickfix"] } } },
      },
    };
    await request(0, "initialize", { capabilities });
    notify("initialized", {});
    notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 1, text } });
    const hover = id => request(id, "textDocument/hover", {
      textDocument: { uri }, position: { line: 1, character: 1 },
    });
    const definition = id => request(id, "textDocument/definition", {
      textDocument: { uri }, position: { line: 1, character: 13 },
    });
    await blockImport(slow, async () => {
      const outline = await request("outline", "textDocument/documentSymbol", { textDocument: { uri } });
      assert.deepEqual(outline.result.map(s => s.name), ["main"]);
      const cancelled = hover("first");
      notify("$/cancelRequest", { id: "first" });
      assert.equal((await cancelled).error.code, -32800);
      const lookup = definition("lookup");
      notify("$/cancelRequest", { id: "lookup" });
      assert.equal((await lookup).error.code, -32800);
      const stale = hover("second");
      const moved = definition("moved");
      notify("textDocument/didChange", {
        textDocument: { uri, version: 2 }, contentChanges: [{ text: 'main=1+"bad"' }],
      });
      assert.equal((await stale).result, null);
      assert.equal((await moved).result, null);
      const reply = await request(1, "textDocument/formatting", {
        textDocument: { uri }, options: { tabSize: 4, insertSpaces: true },
      });
      assert.equal(reply.result[0].newText, 'main = 1 + "bad"\n');
    });
    // The empty import would produce an error on Slow. Only v2 may publish.
    const current = await publication();
    assert.equal(current.uri, uri);
    assert.equal(current.version, 2);
    assert.match(current.diagnostics[0].message, /needs two numbers/);
    assert.equal((await definition("broken")).result, null);
    // Broken syntax stops ordinary checking before Slow. Only the cursor
    // request reads it; even a disk change absent from the check's inputs
    // must supersede that answer. A cancelled ID can be reused immediately.
    const incomplete = "import Slow\nmain = Slow.";
    notify("textDocument/didSave", { textDocument: { uri }, text: incomplete });
    assert.equal((await publication()).diagnostics.length, 1);
    const complete = () => request("members", "textDocument/completion", {
      textDocument: { uri }, position: { line: 1, character: 12 },
    });
    const reading = complete();
    await blockImport(slow, async () => {
      notify("workspace/didChangeWatchedFiles", {
        changes: [{ uri: pathToFileURL(slow).href, type: 2 }],
      });
      assert.equal((await reading).result, null);
    });
    const cancelled = complete();
    await blockImport(slow, async () => {
      notify("$/cancelRequest", { id: "members" });
      assert.equal((await cancelled).error.code, -32800);
      const stale = complete();
      const help = request("call", "textDocument/signatureHelp", {
        textDocument: { uri }, position: { line: 1, character: 12 },
      });
      notify("textDocument/didChange", {
        textDocument: { uri, version: 3 }, contentChanges: [{ text: "main = 42" }],
      });
      assert.equal((await stale).result, null);
      assert.equal((await help).result, null);
    });
    assert.deepEqual((await publication()).diagnostics, []);
    const source = "import Slow\nfun add(x) = x + Slow.value\nmain = add(1)";
    const target = { textDocument: { uri }, position: { line: 1, character: 8 } };
    const rename = () => request("rename", "textDocument/rename", { ...target, newName: "amount" });
    notify("textDocument/didSave", { textDocument: { uri }, text: source });
    await blockImport(slow, fd => writeSync(fd, "module Slow exposing (value)\nvalue = 1"));
    assert.ok((await request("ready", "textDocument/hover", target)).result);
    // Cancel inside a fresh refactoring check. Reusing its ID must not
    // resurrect it, even while the worker remains blocked in the same read.
    const editing = rename();
    await blockImport(slow, async () => {
      notify("$/cancelRequest", { id: "rename" });
      assert.equal((await editing).error.code, -32800);
      const stale = rename();
      const refs = request("refs", "textDocument/references", {
        ...target, context: { includeDeclaration: true },
      });
      notify("workspace/didChangeWatchedFiles", {
        changes: [{ uri: pathToFileURL(join(dir, "Other.nite")).href, type: 2 }],
      });
      assert.equal((await stale).result, null);
      assert.equal((await refs).result, null);
      const prepare = request("prepare", "textDocument/prepareRename", target);
      const fix = request("fix", "textDocument/codeAction", {
        textDocument: { uri }, range: { start: target.position, end: target.position },
        context: { diagnostics: [] },
      });
      notify("textDocument/didChange", {
        textDocument: { uri, version: 4 }, contentChanges: [{ text: "main = 0" }],
      });
      assert.equal((await prepare).result, null);
      assert.equal((await fix).result, null);
    });
    notify("textDocument/didSave", { textDocument: { uri }, text });
    await blockImport(slow, async () => {
      const pending = hover(3);
      const shutdown = request(2, "shutdown");
      assert.equal((await pending).error.code, -32800);
      assert.equal((await shutdown).result, null);
      notify("exit");
    });
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
