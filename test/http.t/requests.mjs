import assert from "node:assert/strict";
import { once } from "node:events";
import { createConnection } from "node:net";
import { setTimeout as backoff } from "node:timers/promises";
import { get, grant, head, host, peer, post, response, run, send, server, withPort } from "./client.mjs";

const app = "src/Main.nite", pure = "test/Transport.nite";
const failure = error => ({ status: 1, error });

// A denied bind tells nothing about whether this endpoint is already busy.
await withPort(async port => {
  const endpoint = `${host}:${port}`;
  const exact = `--allow-listen=${endpoint}`;
  for (const options of [[], [grant], ["--allow-env=MIDNITE_LISTEN_TEST"]]) {
    await run(app, [...options, "--", port], () => {},
      failure(`Listening denied. Run with ${exact}`));
  }
  await run(app, [grant, exact, "--", port], () => {}, failure(`Address in use: ${endpoint}`));
  await run("test/Starts.nite", [exact, "--", port], () => {});
});
await run(pure, ["--", grant], () => {}, failure(`Listening denied. Run with ${grant}`));
for (const [arg, field] of [
  ["address", "address"], ["overflow", "max_active"],
  ["negative", "max_request_bytes"], ["unlimited", "head_ms"],
]) {
  await run(pure, [grant, "--", arg], () => {}, failure("Invalid HTTP server setting: " + field));
}

await server(app, ["0"], async (port, { stop }) => {
  const path = "/reservations/A1";
  assert.equal((await get(port, path)).status, 404);
  const attempts = ["Ada", "Bea"].map(name => JSON.stringify({ seat: "A1", name }));
  const replies = await Promise.all(attempts.map(body => send(port, post(body))));
  assert.deepEqual(replies.map(r => r.status).sort(), [201, 409]);
  const winner = replies.findIndex(r => r.status === 201);
  assert.equal(replies[winner].body, attempts[winner]);
  assert.match(replies[winner].headers, /location: \/reservations\/A1/i);
  assert.match(replies[winner].headers, /content-type: application\/json/i);
  const read = await get(port, "/reservations/%41%31");
  assert.equal(read.status, 200);
  assert.equal(read.body, attempts[winner]);
  const meta = await send(port, head("HEAD", path));
  assert.equal(meta.status, 200);
  assert.equal(meta.body, "");
  assert.match(meta.headers, new RegExp("content-length: " + Buffer.byteLength(read.body), "i"));
  assert.equal((await send(port, post("{"))).status, 400);
  assert.equal((await send(port, head("POST", "/reservations"))).status, 415);
  const notAllowed = await send(port, head("PUT", path));
  assert.equal(notAllowed.status, 405);
  assert.match(notAllowed.headers, /allow: GET, HEAD/i);
  assert.equal((await get(port, path + "/extra")).status, 404);

  // Valid JSON padded beyond the cap would create A2 if dispatched.
  const large = JSON.stringify({ seat: "A2", name: "Bea" }).padEnd(4097);
  assert.equal((await send(port, post(large))).status, 413);
  const chunked = head("POST", "/reservations", "Content-Type: application/json\r\nTransfer-Encoding: chunked\r\n");
  assert.equal((await send(port, chunked + "1000\r\n" + large.slice(0, 4096) + "\r\n1\r\n \r\n0\r\n\r\n")).status, 413);
  // Far more than fits into one socket read. A reset while the client is
  // still uploading can lose the 413 before the client sees it.
  for (const mib of [1, 10]) {
    const upload = large.padEnd(mib * 1024 * 1024);
    assert.equal((await send(port, post(upload))).status, 413);
  }
  assert.equal((await get(port, "/reservations/A2")).status, 404);
  assert.equal((await send(port, post(large.slice(0, 4096)))).status, 201);
  // A pipelined second request must never reach the store.
  for (const suffix of [head("GET", path), post('{"seat":"A3","name":"Bea"}'), "not a request\r\n"]) {
    const first = await send(port, head("GET", path) + suffix);
    assert.equal(first.status, 200);
    assert.equal(first.body, attempts[winner]); // exactly one response
  }
  assert.equal((await get(port, "/reservations/A3")).status, 404);
  stop();
});

// The server must send the final answer and FIN without waiting for content.
async function rejectedUpload(port) {
  const sender = createConnection({ host, port, allowHalfOpen: true });
  let early = "";
  sender.on("data", bytes => { early += bytes; });
  sender.write(head("POST", "/echo", "Content-Length: 1048576\r\n"));
  await once(sender, "end");
  assert.equal(response(early).status, 413);
  return sender;
}

await server(pure, [], async (port, { stop }) => {
  const echo = fields => head("POST", "/echo", fields);
  const chunked = echo("Transfer-Encoding: chunked\r\n");
  // Writing the rest of the upload after FIN must not hit a reset.
  const sender = await rejectedUpload(port);
  sender.end(Buffer.alloc(1048576));
  await once(sender, "close");

  // The input fits in seconds but not in milliseconds. Refuse just this request.
  assert.equal((await get(port, "/milliseconds/9223372036854776")).status, 422);
  assert.equal((await get(port, "/milliseconds/9223372036854775")).body, "9223372036854775000");

  // An operator failure isn't a validation response. Don't leak the
  // diagnostic to the client or lose the only worker on the first failure.
  for (const path of ["/overflow", "/power", "/shift"]) {
    const failed = await get(port, path);
    assert.equal(failed.status, 500);
    assert.equal(failed.body, "");
    assert.doesNotMatch(failed.headers, /overflow|exponent|shift/i);
  }

  const inspect = "http://other.test:8080/inspect/%E2%98%83?x&x=&x=a+b";
  const read = await send(port, head("GET", inspect, "X-Note: first\r\nx-note: second\r\n"));
  assert.equal(read.body, "☃|a+b|other.test:8080|first|second");
  const upgrade = "Connection: Upgrade, HTTP2-Settings\r\nUpgrade: h2c\r\nHTTP2-Settings: AAMAAABk\r\n";
  assert.equal((await send(port, head("GET", "/", upgrade))).body, "hi");
  const opaque = head("GET", "/headers", "X-Note: one\ttwo\r\nCookie: a=\x80\xff\r\n");
  assert.equal((await send(port, Buffer.from(opaque, "latin1"))).body, "one\ttwo|a=\x80\xff");
  assert.equal((await get(port, "/cookies")).headers.match(/set-cookie: .+/gi).length, 2);
  assert.equal((await get(port, "/" + "a".repeat(8191))).status, 200);
  assert.equal((await send(port, head("GET", "/", "X: 1\r\n".repeat(99)))).status, 200);
  const exact = "😀".repeat(32);
  const result = await send(port, echo("Content-Length: 128\r\n") + exact);
  assert.equal(result.body, exact);
  assert.match(result.headers, /content-length: 128/i);
  // Split the UTF-8 scalar across HTTP chunks, not just socket writes.
  const euro = Buffer.from("€");
  const split = Buffer.concat([Buffer.from(chunked + "1\r\n"), euro.subarray(0, 1),
    Buffer.from("\r\n2\r\n"), euro.subarray(1), Buffer.from("\r\n0\r\n\r\n")]);
  assert.equal((await send(port, split)).body, "€");
  const half = await peer(port);
  half.socket.end(head("GET", "/"));
  assert.equal(response(await half.read()).body, "hi");

  for (const [input, status] of [
    ["GET / HTTP/1.1\r\n\r\n", 400],
    ["\r\n\r\n" + head("GET", "/"), 400],
    [head("GET", "/", "Host: another\r\n"), 400],
    ["GET / HTTP/1.1\r\nHost: bad host\r\n\r\n", 400],
    [head("GET", "/", "X: a\r\n more\r\n"), 400],
    [echo("Content-Type: a\r\ncontent-type: b\r\n"), 400],
    [echo("Content-Length: 0\r\nContent-Length: 0\r\n"), 400],
    [echo("Content-Length: 0\r\nTransfer-Encoding: chunked\r\n"), 400],
    [echo("Transfer-Encoding: gzip, chunked\r\n"), 400],
    [chunked + "0\r\nX-Note: trailer\r\n\r\n", 400],
    [chunked + "ZZ\r\n", 400],
    [echo("Content-Encoding: gzip\r\n"), 415],
    [echo("Expect: other\r\n"), 417],
    [Buffer.concat([Buffer.from(echo("Content-Length: 1\r\n")), Buffer.from([0xff])]), 400],
    [head("GET", "/%2F"), 400],
    [head("GET", "/a/%2e./b"), 400],
    [head("GET", "/?q=%ff"), 400],
    [head("GET", "/" + "a".repeat(8192)), 414],
    [head("GET", "/", "X: 1\r\n".repeat(100)), 431],
    [head("GET", "/", "X: " + "a".repeat(16384) + "\r\n"), 431],
    [head("GET", "/", "X:" + " ".repeat(16384) + "a\r\n"), 431],
    [echo("Expect: 100-continue\r\nContent-Length: 129\r\n"), 413],
    [chunked + "81\r\n" + "x".repeat(129) + "\r\n", 413],
    [head("OPTIONS", "*"), 204],
  ]) {
    const reply = await send(port, input);
    assert.equal(reply.status, status, String(input).slice(0, 128));
    assert.equal(reply.body, "");
  }
  for (const code of [204, 205, 304]) {
    const reply = await get(port, "/" + code);
    assert.equal(reply.status, code);
    assert.equal(reply.body, "");
    if (code === 205) assert.match(reply.headers, /content-length: 0/i);
    else assert.doesNotMatch(reply.headers, /content-length|transfer-encoding/i);
  }
  const intentional = await get(port, "/500");
  assert.equal(intentional.status, 500);
  assert.equal(intentional.body, "expected"); // not a host diagnostic
  for (const path of ["/over", "/unsafe", "/large-header"]) {
    const reply = await get(port, path);
    assert.equal(reply.status, 500);
    assert.equal(reply.body, "");
  }

  // Partial uploads consume connections, not the single worker. Stop at
  // four even before the incomplete bodies can enter the application.
  const uploads = [];
  for (let i = 0; i < 4; i++) {
    const client = await peer(port, echo("Content-Length: 3\r\nExpect: 100-continue\r\n"));
    await client.continued();
    uploads.push(client);
    if (!i) assert.equal((await get(port, "/")).status, 200);
  }
  assert.equal(await (await peer(port, head("GET", "/"))).read(), "");
  for (const upload of uploads) {
    upload.socket.write("€");
    assert.equal(response(await upload.read()).body, "€");
  }
  for (let i = 0; i < 250; i++) assert.equal((await get(port, "/")).body, "hi");
  stop();
}, { error: [
  "HTTP request failed: integer overflow",
  "HTTP request failed: negative exponent",
  "HTTP request failed: shift count must be between 0 and 63",
  "HTTP 500: response body exceeds max_response_bytes (128)",
  "HTTP 500: invalid response headers",
  "HTTP 500: response headers exceed the size limit",
].join("\n") });

await server(pure, ["deadlines"], async (port, { stop }) => {
  const header = await peer(port, "GET / HTTP/1.1\r\n");
  const upload = await peer(port, head("POST", "/echo", "Content-Length: 2\r\nExpect: 100-continue\r\n"));
  await upload.continued();
  upload.socket.write("x");
  assert.equal(response(await header.read()).status, 408);
  assert.equal(response(await upload.read()).status, 408);
  // Leave all four peers half-open. Discarding input must expire without
  // any client completing its upload. Poll for capacity, not a fixed delay.
  const waiting = await Promise.all(Array.from({ length: 4 }, () => rejectedUpload(port)));
  try {
    let text;
    do {
      text = await (await peer(port, head("GET", "/"))).read();
      if (!text) await backoff(10);
    } while (!text);
    assert.equal(response(text).status, 200);
  } finally {
    for (const client of waiting) client.destroy();
  }
  stop();
});

// A real non-reading peer. Wait for a byte without draining the reply.
async function stalled(port) {
  const reader = createConnection({ host, port, highWaterMark: 1 });
  reader.write(head("GET", "/large"));
  await once(reader, "readable");
  return reader;
}

await server(pure, ["write"], async (port, { stop }) => {
  const reader = await stalled(port);
  assert.equal((await get(port, "/")).status, 503);
  // The write deadline, not a read or reset by this client, frees capacity.
  let answer;
  do {
    await backoff(10);
    answer = await get(port, "/");
  } while (answer.status === 503);
  assert.equal(answer.status, 200);
  reader.destroy();
  stop();
});

await server(pure, ["drain"], async (port, { stop }) => {
  const upload = await peer(port, head("POST", "/echo", "Content-Length: 2\r\nExpect: 100-continue\r\n"));
  await upload.continued();
  const reader = await stalled(port);
  stop();
  // Wait for proof of shutdown before allowing the write to finish.
  assert.equal(await upload.read(), "");
  const chunks = [];
  for await (const bytes of reader) chunks.push(bytes);
  const reply = response(Buffer.concat(chunks).toString("utf8"));
  assert.equal(reply.status, 200);
  assert.equal(reply.body.length, 4194304);
});
