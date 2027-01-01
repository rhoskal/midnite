import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

await session(async ({ request, notify, publication }) => {
  const capabilities = {
    textDocument: {
      hover: { contentFormat: ["markdown", "plaintext"] },
      documentSymbol: { hierarchicalDocumentSymbolSupport: true },
    },
  };
  const { result } = await request(0, "initialize", { capabilities });
  notify("initialized", {});
  const uri = "file:///unsaved%20project/src/Main.nite";
  const textDocument = { uri };
  let id = 1;
  async function hover(line, character) {
    const reply = await request(id++, "textDocument/hover", { textDocument, position: { line, character } });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  async function symbols() {
    const reply = await request(id++, "textDocument/documentSymbol", { textDocument });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  const text = ["## Twice `x`. 😀", "##", "## Pure.", "fun double(x) = x * 2", "main = double(21)"].join("\r\n");
  notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 1, text } });
  // No sleep or save: this request can arrive before the first check finishes.
  assert.deepEqual(await hover(3, 5), {
    range: range(3, 4, 10),
    contents: { kind: "markdown", value: "```midnite doc\nfun double(x : Int) : Int\n```\n\nTwice `x`. 😀\n\nPure." },
  });
  assert.equal(result.capabilities.hoverProvider, true);
  assert.equal(result.capabilities.documentSymbolProvider, true);
  assert.equal(await hover(3, 10), null);
  assert.deepEqual(await hover(4, 15), {
    range: range(4, 14, 16),
    contents: { kind: "markdown", value: "```midnite doc\nInt\n```" },
  });
  const literal = await request(id++, "textDocument/definition", {
    textDocument, position: { line: 4, character: 15 },
  });
  assert.equal(literal.result, null);
  assert.equal(await hover(0, 4), null);
  assert.equal((await hover(4, 0)).contents.value, "```midnite doc\nmain : Int\n```");
  const outline = await symbols();
  assert.deepEqual(outline.map(s => s.name), ["double", "main"]);
  assert.equal(outline[0].kind, 12);
  assert.deepEqual(outline[0].selectionRange, range(3, 4, 10));
  assert.deepEqual(outline[0].range, range(3, 0, 21));
  assert.deepEqual(outline[1].selectionRange, range(4, 0, 4));

  const change = (version, edit) => notify("textDocument/didChange", {
    textDocument: { uri, version }, contentChanges: [edit],
  });
  // Same name at the same position; an edit to the body changes the type.
  change(2, { range: range(3, 17, 21), text: "" });
  assert.match((await hover(3, 9)).contents.value, /fun double\(x : a\) : a/);
  const unicode = 'main = "π😀" fun more?(x, ~than) = x > than';
  change(3, { text: unicode });
  const start = unicode.indexOf("more?");
  assert.deepEqual(await hover(0, start + 4), {
    range: range(0, start, start + 5),
    contents: { kind: "markdown", value: "```midnite doc\nfun more?(x : a, ~than : a) : Bool where a : Comparable\n```" },
  });
  assert.deepEqual((await symbols())[1].selectionRange, range(0, start, start + 5));
  assert.equal(await hover(0, unicode.indexOf("😀") + 1), null);
  assert.equal(await hover(0, 1000), null);

  const groups = [
    "type Box<t> = Box(value : t)",
    "constraint Show<a> =",
    "  ## Show a value.",
    "  fun show(item : a) : String",
    "end",
    "implement Show for Int = render",
    "fun render(item) = Int.to_string(item)",
    "effect Clock = fun now() : Int end",
    "fun live?() = let fun check?(n) = n > 3 current = now() in check?(current)",
    "value = 1",
    "main = value",
  ];
  change(4, { text: groups.join("\r\n") });
  const tree = await symbols();
  assert.deepEqual(tree.map(s => s.name), ["Box", "Show", "Show for Int", "render", "Clock", "live?", "value", "main"]);
  const [box, show, impl, , clock, live] = tree;
  assert.deepEqual(box.selectionRange, range(0, 5, 8));
  const [constructor] = box.children;
  assert.deepEqual(constructor.selectionRange, range(0, 14, 17));
  assert.deepEqual(constructor.range, range(0, 14, 28));
  assert.deepEqual(constructor.children[0].selectionRange, range(0, 18, 23));
  assert.deepEqual(show.children[0].selectionRange, range(3, 6, 10));
  assert.deepEqual(impl.selectionRange, range(5, 10, 22));
  assert.deepEqual(clock.children[0].selectionRange, range(7, 19, 22));
  assert.deepEqual(live.children.map(s => s.name), ["check?"]);
  assert.deepEqual(live.children[0].selectionRange, range(8, 22, 28));
  // The constructor shares its type's name, and its field shares a value's name.
  for (const symbol of [box, constructor, constructor.children[0]]) {
    const item = await hover(0, symbol.selectionRange.start.character);
    assert.deepEqual(item.range, symbol.selectionRange);
    assert.equal(item.contents.value, "```midnite doc\ntype Box<t> = Box(value : t)\n# derives Eq where t : Eq\n```");
  }
  assert.equal((await hover(9, 0)).contents.value, "```midnite doc\nvalue : Int\n```");
  assert.match((await hover(3, 6)).contents.value, /fun show\(item : a\) : String where a : Show\n```\n\nShow a value\./);
  assert.match((await hover(7, 21)).contents.value, /fun now\(\) uses Clock : Int/);

  // A type error rules out the old hover, not the new parsed outline.
  change(5, { text: 'fun triple(x) = x * 3\nmain = triple("bad")' });
  assert.match((await publication()).diagnostics[0].message, /must be an Int/);
  assert.equal(await hover(0, 5), null);
  assert.deepEqual((await symbols()).map(s => s.name), ["triple", "main"]);
  change(6, { text: "main = (" });
  await publication();
  assert.equal(await symbols(), null);
  notify("textDocument/didClose", { textDocument });
  assert.deepEqual((await publication()).diagnostics, []);
  assert.equal(await hover(0, 5), null);
  assert.equal(await symbols(), null);
  const untitled = { uri: "untitled:draft" };
  notify("textDocument/didOpen", { textDocument: {
    ...untitled, languageId: "midnite", version: 1, text: "foreign effect File\nforeign fun read() uses File : String",
  } });
  const draft = await request(id++, "textDocument/documentSymbol", { textDocument: untitled });
  assert.deepEqual(draft.result.map(s => s.name), ["File", "read"]);
  assert.deepEqual(draft.result[1].selectionRange, range(1, 12, 16));
  assert.equal((await request(id++, "shutdown")).result, null);
  notify("exit");
});

// An older client asks for a flat outline and prefers plain text. Check
// real compiler fixtures, not just annotated or fully self-contained files.
await session(async ({ request, notify }) => {
  const capabilities = { textDocument: { hover: { contentFormat: ["plaintext", "markdown"] } } };
  await request(0, "initialize", { capabilities });
  notify("initialized", {});
  let id = 1;
  function open(file, text = readFileSync(file, "utf8")) {
    const uri = pathToFileURL(file).href.replace("/Timer/", "/%54imer/");
    notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 1, text } });
    return { uri };
  }
  async function hover(textDocument, line, character) {
    const reply = await request(id++, "textDocument/hover", { textDocument, position: { line, character } });
    assert.equal(reply.result?.contents.kind, "plaintext");
    return reply.result.contents.value;
  }
  const effects = open("../cli.t/library/requirements.nite");
  assert.equal(await hover(effects, 4, 4), "fun snapshot() uses Time : (Int) -> Bool");
  assert.equal(await hover(effects, 8, 4), "fun live() : (Int) uses Time -> Bool");
  assert.equal(await hover(effects, 14, 4), "fun twice(step : () uses e -> Int) uses e : Int where e fits (Time)");
  const command = open("../testing.t/src/Timer/Command.nite");
  assert.equal(await hover(command, 5, 22), "module Timer.Span");
  assert.equal(await hover(command, 7, 4),
    "fun wait(span : Span.Span) uses Console.Read, Console.Write, Task.Concurrent, Task.Wait : Cli.Exit");
  const span = open("../testing.t/src/Timer/Span.nite");
  assert.equal(await hover(span, 0, 30), "type Span\nimplement Eq for Span");
  assert.equal(await hover(span, 2, 5), "type Span = Span(Int)\nimplement Eq for Span");
  assert.equal(await hover(span, 4, 4), "fun seconds(n : Int) : Option<Span>");
  assert.match(await hover(span, 16, 5), /^fun parse\(text : String\) : Option<Span>\n\nA positive duration/);
  const { result: symbols } = await request(id++, "textDocument/documentSymbol", { textDocument: span });
  assert.deepEqual(symbols.map(s => s.name), ["Timer.Span", "Span", "Span", "seconds", "parse", "milliseconds", "Eq for Span", "equal?"]);
  assert.equal(symbols[2].containerName, "Span");
  assert.deepEqual(symbols[2].location, { uri: span.uri, range: range(2, 12, 16) });

  const client = open("../testing.t/src/Client.nite", [
    "import Timer.Span exposing (Span, parse)", "import List exposing (map)", 'main = map(["42"], parse)',
  ].join("\n"));
  assert.equal(await hover(client, 0, 28), "type Span\nimplement Eq for Span");
  assert.match(await hover(client, 0, 35), /A positive duration/);
  assert.match(await hover(client, 1, 22), /fun map\(list : List<a>, f : \(a\) uses e -> b\) uses e : List<b>\n\nApply `f` to each element from first to last/);
  // A change in another document, with the client still at version 1.
  notify("textDocument/didChange", {
    textDocument: { ...span, version: 2 },
    contentChanges: [{ range: range(10, 3, 22), text: "Edited duration" }],
  });
  assert.match(await hover(client, 0, 35), /Edited duration/);
  assert.equal((await request(id++, "shutdown")).result, null);
  notify("exit");
});
