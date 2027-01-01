import assert from "node:assert/strict";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

await session(async ({ request, notify, publication }) => {
  const capabilities = { textDocument: { publishDiagnostics: { versionSupport: true } } };
  const { result } = await request(0, "initialize", { capabilities });
  notify("initialized", {});
  const timer = "../testing.t/src/Timer/";
  const uri = pathToFileURL(timer + "Command.nite").href;
  const textDocument = { uri };
  let id = 1, version = 1;
  async function change(text) {
    notify("textDocument/didChange", {
      textDocument: { uri, version: ++version }, contentChanges: [{ text }],
    });
    const current = await publication();
    assert.equal(current.version, version);
    assert.equal(current.diagnostics.length, 1);
  }
  async function query(method, line, character) {
    const reply = await request(id++, `textDocument/${method}`, { textDocument, position: { line, character } });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  async function complete(line, character) {
    const result = await query("completion", line, character);
    return result.items ?? result;
  }
  const item = (items, label) => items.find(i => i.label === label);
  const header = "module Timer.Command exposing (program)\nimport Timer.Span as Span\n";
  notify("textDocument/didOpen", {
    textDocument: { uri, version, languageId: "midnite", text: header + "program = List." },
  });
  // The current buffer has never parsed. Keep its real compiler diagnostic.
  assert.match((await publication()).diagnostics[0].message, /expected a name after `List\.`/);
  const list = await complete(2, 15);
  assert.ok(item(list, "map"));
  assert.ok(item(list, "empty?"));
  assert.ok(!item(list, "length_from"));
  assert.ok(result.capabilities.completionProvider.triggerCharacters.includes("."));
  await change(header + "program = Span.");
  const span = await complete(2, 15);
  assert.ok(item(span, "milliseconds"));
  assert.ok(!item(span, "seconds"));
  const parse = item(span, "parse");
  assert.equal(parse.detail, "fun parse(text : String) : Option<Span.Span>");
  assert.match(parse.documentation, /A positive duration/);
  assert.deepEqual(parse.textEdit, { range: range(2, 15, 15), newText: "parse" });
  // The syntax error stops the normal check before it reads Span. Still
  // follow the current overlay, not a previously loaded or saved interface.
  const dependency = pathToFileURL(timer + "Span.nite").href.replace("/Span.nite", "/%53pan.nite");
  const module = "module Timer.Span exposing (fresh?)\r\nfun fresh?(n) = n == 42";
  notify("textDocument/didOpen", {
    textDocument: { uri: dependency, version: 1, languageId: "midnite", text: module },
  });
  const fresh = await complete(2, 15);
  assert.deepEqual(fresh.map(i => i.label), ["fresh?"]);
  assert.equal(fresh[0].detail, "fun fresh?(n : Int) : Bool");
  notify("textDocument/didChange", {
    textDocument: { uri: dependency, version: 2 },
    contentChanges: [{ range: range(1, 21, 23), text: '"now"' }],
  });
  assert.equal((await complete(2, 15))[0].detail, "fun fresh?(n : String) : Bool");
  notify("textDocument/didClose", { textDocument: { uri: dependency } });
  assert.deepEqual(await complete(2, 15), span);
  assert.equal(await query("hover", 2, 12), null);

  // No call has type checked yet. The pipe has already supplied `text`.
  const piped = 'program = "😀" |> String.replace(~each = ",", ';
  await change(header + piped);
  // Both requests can be outstanding at the same cursor.
  const [help, named] = await Promise.all([
    query("signatureHelp", 2, piped.length), complete(2, piped.length),
  ]);
  assert.equal(help.activeSignature, 0);
  assert.equal(help.activeParameter, 2);
  const [replace] = help.signatures;
  assert.equal(replace.label, "fun replace(text : String, ~each : String, ~by : String) : String");
  assert.deepEqual(replace.parameters.map(p => p.label), ["text : String", "~each : String", "~by : String"]);
  assert.ok(replace.documentation);
  assert.deepEqual(named.map(i => i.label), ["~by"]);
  assert.deepEqual(named[0].textEdit, { range: range(2, piped.length, piped.length), newText: "~by = " });
  await change(header + piped + "~b)");
  assert.deepEqual(item(await complete(2, piped.length + 2), "~by").textEdit, {
    range: range(2, piped.length, piped.length + 2), newText: "~by = ",
  });
  assert.equal(await query("completion", 2, piped.indexOf("😀") + 1), null);
  const full = "program = [1] |> List.length() + True";
  await change(header + full);
  const supplied = await query("signatureHelp", 2, full.indexOf(")"));
  assert.match(supplied.signatures[0].label, /^fun length\(/);
  // Older clients only accept a number here, not the protocol's newer null.
  assert.equal(supplied.activeParameter, undefined);
  notify("textDocument/didClose", { textDocument });
  assert.deepEqual((await publication()).diagnostics, []);
  assert.equal(await query("completion", 2, 15), null);
  assert.equal(await query("signatureHelp", 2, piped.length), null);
  assert.equal((await request(id++, "shutdown")).result, null);
  notify("exit");
});

await session(async ({ request, notify }) => {
  const documentationFormat = ["markdown", "plaintext"];
  const signatureInformation = {
    documentationFormat, parameterInformation: { labelOffsetSupport: true },
    activeParameterSupport: true, noActiveParameterSupport: true,
  };
  const capabilities = { textDocument: {
    completion: { completionItem: { documentationFormat } }, signatureHelp: { signatureInformation },
  } };
  await request("init", "initialize", { capabilities });
  notify("initialized", {});
  const textDocument = { uri: "file:///a%20project/src/Main.nite" };
  const source = [
    "## Add `start` to every input.",
    "fun sums(inputs, ~start) = List.map(inputs, fn (n) -> start + n)",
    'main = Pair("😀", List.empty?(sums([1, 2], ~start = 0)))',
    "count = [1] |> List.length()",
  ];
  notify("textDocument/didOpen", {
    textDocument: { ...textDocument, languageId: "midnite", version: 1, text: source.join("\r\n") },
  });
  async function query(method, line, character) {
    const reply = await request(method, `textDocument/${method}`, { textDocument, position: { line, character } });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  const predicate = source[2].indexOf("empty?");
  const [empty] = await query("completion", 2, predicate + 2);
  assert.equal(empty.label, "empty?");
  assert.equal(empty.documentation.kind, "markdown");
  assert.match(empty.documentation.value, /```midnite doc\nList\.empty\?/);
  assert.deepEqual(empty.textEdit, { range: range(2, predicate, predicate + 6), newText: "empty?" });
  const named = source[2].indexOf("~start");
  const help = await query("signatureHelp", 2, named);
  assert.equal(help.activeParameter, 1);
  const [sums] = help.signatures;
  assert.deepEqual(sums.documentation, { kind: "markdown", value: "Add `start` to every input." });
  assert.deepEqual(sums.parameters.map(p => sums.label.slice(...p.label)), ["inputs : List<Int>", "~start : Int"]);
  assert.equal(sums.activeParameter, 1);
  for (const offset of [named, named + 1, named + 3]) {
    const [label] = await query("completion", 2, offset);
    assert.deepEqual(label.textEdit, { range: range(2, named, named + 6), newText: "~start" });
  }
  const supplied = await query("signatureHelp", 3, source[3].length - 1);
  assert.match(supplied.signatures[0].documentation.value, /```midnite doc\nList\.length/);
  assert.equal(supplied.activeParameter, null);
  assert.equal(supplied.signatures[0].activeParameter, null);
  assert.equal((await query("signatureHelp", 2, source[2].length - 2)).signatures[0].label,
    "fun empty?(list : List<Int>) : Bool");
  const n = source[1].lastIndexOf("n");
  assert.equal((await query("completion", 1, n + 1))[0].detail, "n : Int");
  assert.equal(await query("signatureHelp", 2, source[2].length), null);
  assert.equal(await query("completion", 0, 7), null);
  await request("shutdown", "shutdown");
  notify("exit");
});
