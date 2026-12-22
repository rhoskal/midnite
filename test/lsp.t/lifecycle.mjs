import assert from "node:assert/strict";
import { range, session } from "./client.mjs";

const params = {
  processId: process.pid,
  rootUri: null,
  capabilities: { general: { positionEncodings: ["utf-8", "utf-16"] } },
};

await session(async ({ request, notify }) => {
  assert.equal((await request(0, "tooEarly")).error.code, -32002);
  assert.equal((await request("bad", "initialize", {})).error.code, -32602);
  const { result } = await request("init 😀", "initialize", params);
  assert.deepEqual(result.capabilities, {
    positionEncoding: "utf-16",
    documentFormattingProvider: true,
    hoverProvider: true,
    definitionProvider: true,
    referencesProvider: true,
    completionProvider: { triggerCharacters: [".", "~"] },
    signatureHelpProvider: { triggerCharacters: ["(", ","], retriggerCharacters: [")"] },
    documentSymbolProvider: true,
    textDocumentSync: { openClose: true, change: 2, save: { includeText: true } },
  });
  notify("initialized", {});
  assert.equal((await request(1, "initialize", params)).error.code, -32600);

  const uri = "file:///project%20one/src/Main.nite";
  notify("textDocument/didOpen", {
    textDocument: { uri, languageId: "midnite", version: 1, text: 'main = "😀"\r\n' },
  });
  notify("textDocument/didChange", {
    textDocument: { uri, version: 2 },
    contentChanges: [
      { range: range(0, 8, 10), text: "a" },
      { range: range(0, 9, 9), text: "b" },
    ],
  });
  notify("textDocument/didSave", { textDocument: { uri }, text: 'main = "ab"\r\n' });
  const hover = await request("hover", "textDocument/hover", {
    textDocument: { uri }, position: { line: 0, character: 0 },
  });
  assert.deepEqual(hover.result, {
    contents: { kind: "plaintext", value: "main : String" }, range: range(0, 0, 4),
  });
  // No unversioned fallback even for a direct request from an older client.
  const variable = { textDocument: { uri }, position: { line: 0, character: 1 } };
  assert.equal((await request("rename", "textDocument/rename", {
    ...variable, newName: "other",
  })).result, null);
  assert.equal((await request("fix", "textDocument/codeAction", {
    textDocument: { uri }, range: range(0, 0, 4), context: { diagnostics: [] },
  })).result, null);
  notify("textDocument/didClose", { textDocument: { uri } });
  notify("$/unknown", {});
  assert.equal((await request(2, "notSupported")).error.code, -32601);
  assert.equal((await request(3, "shutdown")).result, null);
  assert.equal((await request(4, "tooLate")).error.code, -32600);
  notify("exit");
});

// Some clients omit nullable initialize fields and send null rather than
// omitting params on calls with no parameters.
await session(async ({ request, notify }) => {
  const { result } = await request(0, "initialize", { capabilities: {} });
  assert.equal(result.capabilities.positionEncoding, "utf-16");
  notify("initialized", {});
  assert.equal((await request(1, "shutdown", null)).result, null);
  notify("exit", null);
});

await session(({ notify }) => notify("exit"), 1);
await session(async ({ request, notify, end }) => {
  await request(0, "initialize", params);
  notify("initialized", {});
  end();
});
