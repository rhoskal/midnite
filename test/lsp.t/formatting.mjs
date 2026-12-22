import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { range, session } from "./client.mjs";

// JavaScript indexes UTF-16 code units, not the compiler's byte offsets.
// Require real positions, including at EOF without a final newline.
function apply(text, edits) {
  const lines = text.split("\n");
  function offset({ line, character }) {
    assert.ok(line >= 0 && line < lines.length);
    assert.ok(character >= 0 && character <= lines[line].replace(/\r$/, "").length);
    return lines.slice(0, line).reduce((n, s) => n + s.length + 1, character);
  }
  let result = text;
  let limit = text.length;
  for (const { range, newText } of edits.slice().reverse()) {
    const start = offset(range.start), end = offset(range.end);
    assert.ok(start <= end && end <= limit);
    result = result.slice(0, start) + newText + result.slice(end);
    limit = start;
  }
  return result;
}

await session(async ({ request, notify, publication }) => {
  const { result } = await request(0, "initialize", { capabilities: {} });
  assert.equal(result.capabilities.documentFormattingProvider, true);
  notify("initialized", {});

  const uri = "untitled:Untitled-1";
  const textDocument = { uri };
  // The CLI has one style. Even a client requesting generic whitespace
  // trimming must not change the value of a multiline string.
  const options = {
    tabSize: 2, insertSpaces: false, trimTrailingWhitespace: true,
    trimFinalNewlines: true, insertFinalNewline: true,
  };
  let id = 1, version = 1;
  const change = (...contentChanges) => notify("textDocument/didChange", {
    textDocument: { uri, version: ++version }, contentChanges,
  });
  async function format(document = textDocument) {
    const reply = await request(id++, "textDocument/formatting", {
      textDocument: document, options,
    });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  const expected = input => execFileSync("midnite", ["fmt", "--stdin"], {
    input, encoding: "utf8",
  });
  async function compare(text) {
    const cli = expected(text);
    assert.notEqual(text, cli);
    const edits = await format();
    assert.equal(apply(text, edits), cli);
    // A reply proposes changes. Only the client's didChange applies them.
    assert.deepEqual(await format(), edits);
    change(...edits.map(({ range, newText }) => ({ range, text: newText })).reverse());
    assert.deepEqual(await format(), []);
    return cli;
  }

  // An actual compiler error must not prevent formatting.
  const text = 'fun double(x)=x*2\r\nmain=double("😀")';
  const file = { uri: "file:///unsaved%20project/src/Main.nite" };
  notify("textDocument/didOpen", {
    textDocument: { ...file, languageId: "midnite", version: 0, text },
  });
  assert.equal((await publication()).diagnostics[0].severity, 1);
  assert.equal(apply(text, await format(file)), expected(text));
  notify("textDocument/didClose", { textDocument: file });
  assert.deepEqual((await publication()).diagnostics, []);
  assert.equal(await format(file), null);

  // Exercise unsaved edits without a path or a race against live diagnostics.
  notify("textDocument/didOpen", {
    textDocument: { uri, languageId: "midnite", version, text },
  });
  change({ range: range(1, 15, 15), text: "é" });
  await compare(text.replace("😀", "😀é"));

  const multiline = 'main="""\r\n  keep  \r\n  """\r\n';
  change({ text: multiline });
  assert.ok((await compare(multiline)).includes("keep  \r\n"));

  change({ text: "main = (" });
  assert.equal(await format(), null);
  change({ text: "main=42" });
  await compare("main=42");
  notify("textDocument/didClose", { textDocument });
  assert.equal(await format(), null);
  assert.equal((await request(id++, "shutdown")).result, null);
  notify("exit");
});
