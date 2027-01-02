// The launcher announces the actual bound port. Never guess a startup
// delay or reserve a port in one process to bind in another.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { createConnection, createServer } from "node:net";
import { createInterface } from "node:readline";

export const host = "127.0.0.1";
export const grant = `--allow-listen=${host}:0`;

function reader(stream) {
  const lines = createInterface({ input: stream })[Symbol.asyncIterator]();
  return async () => (await lines.next()).value;
}

export async function run(file, args, check, { status = 0, signal = null, error, env } = {}) {
  const child = spawn("midnite", ["run", file, ...args], {
    detached: true, env: { ...process.env, MIDNITE_LISTEN_TEST: "granted", ...env },
  });
  // The parent can exit while Node still holds its standard streams.
  let closed = false;
  const exit = once(child, "close").then(result => { closed = true; return result; });
  const out = reader(child.stdout), err = reader(child.stderr);
  const kill = () => {
    try { process.kill(-child.pid, "SIGKILL"); } catch (e) { if (e.code !== "ESRCH") throw e; }
  };
  const watchdog = setTimeout(() => {
    console.error("Timed out:", file, args);
    kill();
  }, 15000);
  async function ready() {
    const line = await err();
    assert.match(line ?? "", /^Listening on http:\/\/127\.0\.0\.1:\d+$/);
    return Number(line.split(":").at(-1));
  }
  try {
    const port = await check({
      child, ready, out, err,
      expect: async line => assert.equal(await out(), line),
      resume: () => child.stdin.write("go\n"),
      stop: (signal = "SIGTERM") => child.kill(signal),
      group: signal => process.kill(-child.pid, signal),
    });
    assert.deepEqual(await exit, [status, signal], `${file} ${args.join(" ")}`);
    if (error) for (const line of error.split("\n")) assert.equal(await err(), line);
    assert.equal(await err(), undefined);
    assert.equal(await out(), undefined);
    // No orphaned launcher, worker or listening handle.
    if (port) await withPort(() => {}, port);
  } finally {
    clearTimeout(watchdog);
    if (!closed) kill();
    await exit;
  }
}

export async function withPort(check, port = 0) {
  const listener = createServer(socket => socket.destroy());
  listener.listen({ host, port });
  await once(listener, "listening");
  try {
    await check(listener.address().port);
  } finally {
    listener.close();
    await once(listener, "close");
  }
}

export async function server(file, args, check, result, extra = []) {
  await run(file, [grant, ...extra, "--", ...args], async control => {
    const port = await control.ready();
    await check(port, control);
    return port;
  }, result);
}

export function head(method, path, fields = "") {
  return `${method} ${path} HTTP/1.1\r\nHost: localhost\r\n${fields}\r\n`;
}

export function post(body, path = "/reservations") {
  return head("POST", path, `Content-Type: application/json\r\nContent-Length: ${Buffer.byteLength(body)}\r\n`) + body;
}

export async function peer(port, first) {
  const socket = createConnection({ host, port });
  const received = [];
  let error;
  socket.on("error", e => { error = e; });
  const closed = new Promise(resolve => socket.on("close", resolve));
  socket.on("data", bytes => received.push(bytes));
  await once(socket, "connect");
  if (first) socket.write(first);
  async function read() {
    await closed;
    if (error && error.code !== "ECONNRESET") throw error;
    return Buffer.concat(received).toString("utf8");
  }
  // Use 100 Continue as a barrier for an accepted but incomplete body.
  async function continued() {
    let text = "";
    while (!text.includes("\r\n\r\n")) {
      if (socket.destroyed) throw new Error("connection closed before 100 Continue: " + text);
      await once(socket, "data");
      text = Buffer.concat(received).toString("utf8");
    }
    assert.equal(text, "HTTP/1.1 100 Continue\r\n\r\n");
    received.length = 0;
  }
  return { socket, read, continued };
}

export function response(text) {
  const split = text.indexOf("\r\n\r\n");
  assert.notEqual(split, -1, `missing response: ${text.slice(0, 100)}`);
  const headers = text.slice(0, split);
  const body = text.slice(split + 4);
  assert.match(headers, /^HTTP\/1\.1 \d{3} /);
  assert.match(headers, /\r\nConnection: close/i);
  return { status: Number(headers.slice(9, 12)), headers, body };
}

export function failedRequest(reply) {
  assert.equal(reply.status, 500);
  assert.equal(reply.body, "");
  assert.match(reply.headers, /content-length: 0/i);
  assert.doesNotMatch(reply.headers, /overflow|zero|exponent|shift|\.nite/i);
}

export async function send(port, bytes) {
  const client = await peer(port, bytes);
  return response(await client.read());
}

export const get = (port, path) => send(port, head("GET", path));
