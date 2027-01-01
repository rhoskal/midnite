// The trusted HTTP/1.1 transport. node:http owns parsing and framing. Only
// this adapter knows that an exchange has a whole connection to itself.
import { createServer, STATUS_CODES } from "node:http";
import { isIPv6 } from "node:net";

const maxHead = 16 * 1024, maxTarget = 8192, maxFields = 100;
// Leave space for the status line, date, framing and final CRLF.
const maxReplyFieldsBytes = maxHead - 256;
const maxChunkOverhead = 16 * 1024;
// After an early 413 the peer may still be transmitting. These are limits
// on discarding bytes, not permission to buffer or dispatch a larger body.
const maxDiscard = 16 * 1024 * 1024, discardMs = 1000;
const utf8 = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

function validAuthority(text) {
  const parts = /^(?:\[([0-9a-f:.]+)\]|([a-z0-9.-]+))(?::([0-9]{1,5}))?$/i.exec(text);
  if (!parts || (parts[3] && Number(parts[3]) > 65535)) return false;
  if (parts[1]) return isIPv6(parts[1]);
  const host = parts[2].replace(/\.$/, "");
  return host.length <= 253 && host.split(".").every(label =>
    label.length && label.length <= 63 && !label.startsWith("-") && !label.endsWith("-"));
}

// Check the head before 100 Continue, reading a body or reserving a worker.
// Do not use req.headers: it combines or drops repeated field lines.
function readHead(req, limit, decode) {
  if (req.httpVersion !== "1.1") return 505;
  const fields = req.rawHeaders;
  if (fields.length > 2 * maxFields) return 431;
  let host, length, chunked = false, expect = false;
  for (let i = 0; i < fields.length; i += 2) {
    const value = fields[i + 1];
    switch (fields[i].toLowerCase()) {
      case "host":
        if (host !== undefined || !validAuthority(value)) return 400;
        host = i + 1;
        break;
      case "content-length":
        if (length !== undefined || !/^[0-9]+$/.test(value)) return 400;
        length = Number(value);
        break;
      case "transfer-encoding":
        if (chunked || value.toLowerCase() !== "chunked") return 400;
        chunked = true;
        break;
      case "content-encoding": return 415;
      case "trailer": return 400;
      case "expect":
        if (expect || value.toLowerCase() !== "100-continue") return 417;
        expect = true;
        break;
    }
  }
  if (host === undefined || (chunked && length !== undefined)) return 400;
  if (length > limit) return 413;
  let target = req.url;
  if (target.length > maxTarget) return 414;
  if (target === "*" && req.method === "OPTIONS") return 204;
  if (!target.startsWith("/")) {
    // Absolute-form: replace Host, never resolve or forward it. A URL
    // resolver would also silently remove dot segments before validation.
    const absolute = /^http:\/\/([^/?#]+)(.*)$/i.exec(target);
    if (!absolute || !validAuthority(absolute[1])) return 400;
    fields[host] = absolute[1];
    target = absolute[2];
    if (!target.startsWith("/")) target = "/" + target;
  }
  const request = decode(req.method, target, fields);
  if (typeof request === "number") return request;
  return { request, expect, chunked, size: chunked ? limit : length ?? 0 };
}

function connection(socket, limits, decode, encode, offer) {
  let phase, deadline, timer, response, admitted = false, lost, released;
  let head = Buffer.allocUnsafe(maxHead), headBytes = 0;
  let bodyBytes = 0, pipelined = false, discardLimit;

  function stage(name, ms) {
    clearTimeout(timer);
    phase = name;
    deadline = performance.now() + ms;
    timer = setTimeout(check, ms);
  }

  function abandon() {
    const wake = lost;
    lost = undefined;
    wake?.();
  }

  function check() {
    if (phase === "closed") return;
    const remaining = deadline - performance.now();
    if (remaining > 0) {
      timer = setTimeout(check, Math.ceil(remaining));
    } else if (phase === "write" || phase === "discard") {
      socket.destroy();
    } else if (phase === "application") {
      write(503);
      abandon();
    } else {
      write(408);
    }
  }

  function current(name) {
    if (phase !== name || socket.destroyed) return false;
    if (performance.now() < deadline) return true;
    check();
    return false;
  }

  // Exactly one final response. The connection and any worker remain
  // occupied through finish or destruction.
  function write(status, headers = [], body = "", length = 0) {
    if (!socket.writable || phase === "closed" || phase === "write" || phase === "discard") return;
    const discard = status === 413 && response && !response.req.complete;
    if (discard) stage("discard", Math.min(limits.write, discardMs));
    else stage("write", limits.write);
    if (!response) {
      // A parser rejection or deadline before we have a ServerResponse.
      const line = `HTTP/1.1 ${status} ${STATUS_CODES[status]}\r\n`;
      socket.end(line + "Connection: close\r\nContent-Length: 0\r\n\r\n", () => socket.destroy());
      return;
    }
    headers.push("Connection", "close");
    if (status === 204 || status === 304) {
      body = "";
    } else {
      if (status === 205) {
        body = "";
        length = 0;
      }
      headers.push("Content-Length", String(length));
    }
    response.writeHead(status, headers);
    if (discard) {
      // response.end() with Connection: close destroys the socket as soon
      // as the write finishes. Unread upload data can then reset the peer
      // before it sees the rejection. Send FIN but leave the read side open.
      discardLimit = socket.bytesRead + maxDiscard;
      response.flushHeaders();
      socket.end();
      response.req.resume();
      return;
    }
    if (!body || response.req.method === "HEAD") return response.end();
    // end(body) marks the response finished before the socket drains.
    // server.close() would then reap a stalled write as an idle connection.
    response.write(body, error => {
      if (error) socket.destroy();
      else if (!socket.destroyed) response.end();
    });
  }

  function invalidResponse(reason) {
    if (!current("application")) return;
    // Only fixed diagnostics, never request data or response contents. A
    // blocked stderr must not build up a queue of errors from clients.
    if (!process.stderr.writableNeedDrain) console.error("HTTP 500: " + reason);
    write(500);
  }

  // These callbacks belong to this exchange, never to a reusable slot.
  // A peer can already have gone before the worker enters the race.
  const exchange = {
    active: () => current("application"),
    abandoned(wake) {
      if (!current("application")) return wake();
      lost = wake;
      return () => { lost = undefined; return true; };
    },
    send(value) {
      const reply = encode(value, maxFields, maxReplyFieldsBytes);
      if (reply.error) return invalidResponse(reply.error);
      // UTF-16 units are a lower bound. Don't scan a huge answer just to
      // reject it. Check the deadline again after validation and sizing.
      const length = reply.body.length > limits.output ? Infinity : Buffer.byteLength(reply.body);
      if (length > limits.output) {
        return invalidResponse(`response body exceeds max_response_bytes (${limits.output})`);
      }
      if (current("application")) write(reply.status, reply.headers, reply.body, length);
    },
    release(done) {
      if (phase === "closed") return done();
      released = done;
      if (phase !== "write") socket.destroy();
    },
  };

  stage("head", limits.head);
  socket.once("close", () => {
    phase = "closed";
    clearTimeout(timer);
    abandon();
    released?.();
  });

  // Node's header limit excludes leading whitespace in values. Count the
  // whole head on the wire, leaving field syntax to the strict parser.
  socket.prependListener("data", chunk => {
    if (!head || phase !== "head") return;
    const before = headBytes;
    headBytes += chunk.copy(head, headBytes);
    const end = head.subarray(0, headBytes).indexOf("\r\n\r\n", Math.max(0, before - 3));
    if (end < 0) {
      if (headBytes === maxHead) write(431);
      return;
    }
    // Don't let extra blank lines end the count before the request line.
    if (end === 0) return write(400);
    headBytes = end + 4;
    head = undefined;
  });

  // Run *after* Node has parsed this read. It can see a second message in
  // the very same buffer. Never admit it or let read-ahead grow a queue,
  // but leave the first exchange (including its pending write) intact.
  socket.on("data", () => {
    if (pipelined) return socket.pause();
    if (phase === "discard" && socket.bytesRead >= discardLimit) return socket.destroy();
    if (phase === "body") {
      // Charge only reads belonging to the first request, not bytes of a
      // second request parsed before the first end event.
      bodyBytes = socket.bytesRead - headBytes;
      if (!response.req.complete && bodyBytes > limits.input + maxChunkOverhead) write(413);
    }
  });

  function request(req, res) {
    if (response) {
      pipelined = true;
      return;
    }
    response = res;
    req.on("error", () => socket.destroy());
    res.on("error", () => socket.destroy());
    if (!current("head")) return;
    if (head) return write(400);
    const info = readHead(req, limits.input, decode);
    if (typeof info === "number") return write(info);
    if (!current("head")) return;
    stage("body", limits.body);
    if (info.expect) res.writeContinue();
    // One allocation even for many tiny chunks. Decode only the initialized
    // prefix and only after a complete, well-framed message.
    const buffer = Buffer.allocUnsafe(info.size);
    let used = 0;
    req.on("data", bytes => {
      if (!current("body")) return;
      if (used + bytes.length > buffer.length) return write(413);
      used += bytes.copy(buffer, used);
    });
    req.on("end", () => {
      if (!current("body")) return;
      if (!req.complete || req.rawTrailers.length) return write(400);
      if (info.chunked && bodyBytes - used > maxChunkOverhead) return write(413);
      let body;
      try {
        body = utf8.decode(buffer.subarray(0, used));
      } catch (error) {
        if (error.code !== "ERR_ENCODING_INVALID_ENCODED_DATA") throw error;
        return write(400);
      }
      if (!current("body")) return;
      stage("application", limits.application);
      admitted = offer(info.request(body), exchange);
      if (!admitted) write(503);
    });
  }

  return {
    request,
    error(error) {
      if (!error.code?.startsWith("HPE_")) return socket.destroy();
      // A parse error after a complete message belongs to the next one,
      // even if the first request's end event hasn't run yet.
      if (response?.req.complete) {
        pipelined = true;
        return;
      }
      if (phase === "write" || phase === "discard") return;
      if (error.code === "HPE_HEADER_OVERFLOW") return write(431);
      if (error.code === "HPE_CHUNK_EXTENSIONS_OVERFLOW") return write(413);
      write(400);
    },
    stop(force) {
      if (force || !admitted) socket.destroy();
    },
  };
}

export function http1(endpoint, limits, decode, encode, offer, ready, fail) {
  const [host, port] = endpoint.split(":");
  const peers = new Map();
  const server = createServer({
    insecureHTTPParser: false, requireHostHeader: false, maxHeaderSize: maxHead,
    shouldUpgradeCallback: () => false,
    requestTimeout: 0, headersTimeout: 0, highWaterMark: 16384,
  });
  server.maxConnections = limits.connections;
  // Do not let the parser silently truncate the list we check in readHead.
  server.maxHeadersCount = 0;
  // A read-side FIN after a complete request needn't mean a lost response.
  server.httpAllowHalfOpen = true;
  let binding = true, stopping = false, closed = false, joined;
  function join() {
    if (closed && !peers.size) joined?.();
  }
  function close() {
    server.close(() => { closed = true; join(); });
  }

  server.on("connection", socket => {
    if (stopping) return socket.destroy();
    peers.set(socket, connection(socket, limits, decode, encode, offer));
    socket.once("close", () => { peers.delete(socket); join(); });
  });
  function request(req, res) {
    peers.get(req.socket)?.request(req, res);
  }
  server.on("request", request);
  server.on("checkContinue", request);
  server.on("checkExpectation", request);
  server.on("clientError", (error, socket) => peers.get(socket)?.error(error));
  server.on("error", error => {
    binding = false;
    if (!stopping) fail(error.code ?? "ListenFailed");
    else close();
  });
  server.listen({ host, port: Number(port), exclusive: true, backlog: limits.connections }, () => {
    binding = false;
    if (stopping) return close();
    ready(host + ":" + server.address().port);
  });
  return {
    stop(force) {
      // close() before listening can miss a pending bind. Keep ownership
      // until the listening/error callback has also observed the stop.
      if (!stopping && !binding) close();
      stopping = true;
      for (const peer of peers.values()) peer.stop(force);
    },
    closed(done) { joined = done; join(); },
  };
}
