import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";

// Use byte lengths, not JavaScript string lengths, in both directions.
function frame(message) {
  const body = Buffer.from(JSON.stringify({ jsonrpc: "2.0", ...message }));
  return Buffer.concat([Buffer.from(`Content-Length: ${body.length}\r\n\r\n`), body]);
}

async function* messages(stdout) {
  let bytes = Buffer.alloc(0);
  for await (const chunk of stdout) {
    bytes = Buffer.concat([bytes, chunk]);
    for (;;) {
      const split = bytes.indexOf("\r\n\r\n");
      if (split < 0) break;
      const header = bytes.toString("ascii", 0, split);
      const match = /^Content-Length: (\d+)(?:\r\nContent-Type: [^\r\n]+)?$/i.exec(header);
      assert.ok(match, `unexpected stdout: ${header}`);
      const end = split + 4 + Number(match[1]);
      if (bytes.length < end) break;
      yield JSON.parse(bytes.toString("utf8", split + 4, end));
      bytes = bytes.subarray(end);
    }
  }
  assert.equal(bytes.length, 0, "trailing output or incomplete frame");
}

async function session(exercise, status = 0) {
  const child = spawn("midnite", ["lsp"], {
    stdio: ["pipe", "pipe", "inherit"], timeout: 10000,
  });
  const exit = once(child, "close");
  const replies = messages(child.stdout);
  function notify(method, params) {
    child.stdin.write(frame({ method, params }));
  }
  async function request(id, method, params) {
    child.stdin.write(frame({ id, method, params }));
    const { value } = await replies.next();
    assert.equal(value?.jsonrpc, "2.0", `no response to ${method}`);
    assert.equal(value.id, id);
    return value;
  }
  try {
    await exercise({ request, notify, end: () => child.stdin.end() });
    assert.ok((await replies.next()).done, "unexpected message");
    assert.deepEqual(await exit, [status, null]);
  } finally {
    child.kill();
  }
}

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
      { range: { start: { line: 0, character: 8 }, end: { line: 0, character: 10 } }, text: "a" },
      { range: { start: { line: 0, character: 9 }, end: { line: 0, character: 9 } }, text: "b" },
    ],
  });
  notify("textDocument/didSave", { textDocument: { uri }, text: 'main = "ab"\r\n' });
  const hover = await request("hover", "textDocument/hover", {
    textDocument: { uri }, position: { line: 0, character: 0 },
  });
  assert.equal(hover.error.code, -32601);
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
