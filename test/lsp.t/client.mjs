import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";

export function range(line, start, end) {
  return { start: { line, character: start }, end: { line, character: end } };
}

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

export async function session(exercise, status = 0) {
  const child = spawn("midnite", ["lsp"], {
    stdio: ["pipe", "pipe", "inherit"], timeout: 10000,
  });
  const exit = once(child, "close");
  const replies = messages(child.stdout);
  function notify(method, params) {
    child.stdin.write(frame({ method, params }));
  }
  async function receive(expected) {
    const { value } = await replies.next();
    assert.equal(value?.jsonrpc, "2.0", `expected ${expected}`);
    return value;
  }
  async function request(id, method, params) {
    child.stdin.write(frame({ id, method, params }));
    const value = await receive(`response to ${method}`);
    assert.equal(value.id, id, `unexpected reply: ${JSON.stringify(value)}`);
    return value;
  }
  async function serverRequest(method, result) {
    const value = await receive(method);
    assert.equal(value.method, method);
    assert.ok(["number", "string"].includes(typeof value.id));
    child.stdin.write(frame({ id: value.id, result }));
    return value.params;
  }
  async function publication() {
    const value = await receive("diagnostic notification");
    assert.equal(value.method, "textDocument/publishDiagnostics");
    assert.equal(value.id, undefined);
    return value.params;
  }
  try {
    await exercise({ request, notify, serverRequest, publication, end: () => child.stdin.end() });
    assert.ok((await replies.next()).done, "unexpected message");
    assert.deepEqual(await exit, [status, null]);
  } finally {
    child.kill();
  }
}
