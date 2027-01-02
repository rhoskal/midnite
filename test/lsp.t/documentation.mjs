import assert from "node:assert/strict";
import { session } from "./client.mjs";

// The examples form a single block, even with multiple assertions. Preserve
// explicit labels, shorter fences inside a block and longer closing fences.
for (const [kind, support, marker] of [
  ["markdown", { tagSupport: { valueSet: [1] }, deprecatedSupport: true }, { tags: [1] }],
  ["plaintext", { deprecatedSupport: true }, { deprecated: true }],
  ["markdown", {}, {}],
]) {
  await session(async ({ request, notify }) => {
    const markdown = kind === "markdown";
    const documentationFormat = [kind];
    const capabilities = { textDocument: {
      hover: { contentFormat: [kind] },
      completion: { completionItem: { documentationFormat, ...support } },
      signatureHelp: { signatureInformation: { documentationFormat } },
    } };
    await request(0, "initialize", { capabilities });
    notify("initialized", {});
    const textDocument = { uri: "file:///src/Measure.nite" };
    const examples = ["Measure.double(1) == 2", "Measure.double(2)", "  == 4", "```"];
    const display = ["````text", "```", "````", "", "```midnite", "result = Measure.double(1)", "```"];
    const indented = ["  Measure.double(0) == 0", "  ~~~~"];
    const body = ["Double a number.", "", "```", ...examples, "", ...display, "", "  ~~~", ...indented];
    const lines = [
      "## Measurements.", "## @since 1.0.0", "## @deprecated 1.3.0 Use `Scale` instead.",
      "module Measure exposing (double, twice, triple)", "import Arithmetic",
      "## Multiply by three.", "## @stability experimental", "fun triple(x : Int) = x * 3",
      "## Multiply by two.", "## @stability stable", "## @since 1.0.0",
      "## @deprecated 1.2.0 Use `Measure.double` instead.",
      "fun twice(x : Int) = double(x)", "six = twice(3)",
      ...body.map(line => line ? `## ${line}` : "##"), "##", "## @since 1.2.0",
      "fun double(x : Int) = x + x", "four = double(2)",
      "price = Dec.round(1.25, ~places = 1, ~mode = Arithmetic.TiesToEven)",
    ];
    notify("textDocument/didOpen", { textDocument: {
      ...textDocument, languageId: "midnite", version: 1, text: lines.join("\r\n"),
    } });
    async function query(method, line, character) {
      const reply = await request(method, `textDocument/${method}`, { textDocument, position: { line, character } });
      assert.equal(reply.error, undefined);
      return reply.result;
    }
    // Even inside the module, count only public declarations. The deprecated
    // function still counts as stable; its replacement has no stability tag.
    const strong = text => markdown ? `**${text}**` : text;
    const moduleHover = await query("hover", lines.findIndex(line => line.startsWith("module ")), 9);
    const counts = ["1 stable", "1 experimental", "1 unspecified"].map(strong).join(" · ");
    assert.ok(moduleHover.contents.value.endsWith(
      `\n\n${strong("Deprecated since 1.3.0")} — Use \`Scale\` instead.\n\nMeasurements.\n\n${counts} · Since 1.0.0`,
    ));

    // A declaration with just @since inherits neither deprecation nor stability.
    const doc = markdown ? [
      "Double a number.", "", "**Example**", "", "```midnite doc", ...examples, "", ...display,
      "", "  **Example**", "", "  ~~~midnite doc", ...indented, "", "Since 1.2.0",
    ].join("\n") : body.join("\n") + "\n\nSince 1.2.0";
    const signature = "fun double(x : Int) : Int";
    const header = markdown ? "```midnite doc\n" + signature + "\n```" : signature;
    const use = lines.length - 2;
    const hover = await query("hover", use - 1, 4);
    assert.deepEqual(hover.contents, { kind, value: `${header}\n\n${doc}` });
    const expected = markdown ? { kind, value: doc } : doc;
    const [double] = await query("completion", use, lines[use].indexOf("double") + 2);
    assert.equal(double.label, "double");
    assert.equal(double.tags, undefined);
    assert.equal(double.deprecated, undefined);
    assert.deepEqual(double.documentation, expected);
    const help = await query("signatureHelp", use, lines[use].indexOf("2"));
    assert.equal(help.signatures[0].label, signature);
    assert.deepEqual(help.signatures[0].documentation, expected);

    // Prefer the standard completion tag over the older deprecated flag.
    const old = lines.indexOf("six = twice(3)");
    const notice = strong("Deprecated since 1.2.0");
    const status = strong("Stable");
    const advice = `${notice} — Use \`Measure.double\` instead.\n\nMultiply by two.\n\n${status} · Since 1.0.0`;
    const name = lines[old].indexOf("twice") + 2;
    const [twice] = await query("completion", old, name);
    assert.equal(twice.label, "twice");
    assert.deepEqual(twice.tags, marker.tags);
    assert.equal(twice.deprecated, marker.deprecated);
    assert.deepEqual(twice.documentation, markdown ? { kind, value: advice } : advice);
    const oldHover = await query("hover", old, name);
    assert.ok(oldHover.contents.value.endsWith("\n\n" + advice));
    const oldHelp = await query("signatureHelp", old, lines[old].indexOf("3"));
    assert.deepEqual(oldHelp.signatures[0].documentation, twice.documentation);

    // An imported module reports its entries, not a stability of its own.
    const price = use + 1;
    const qualifier = lines[price].indexOf("Dec") + 2;
    const [dec] = await query("completion", price, qualifier);
    assert.equal(dec.label, "Dec");
    const overview = markdown ? dec.documentation.value : dec.documentation;
    assert.match(overview, markdown ? /\*\*18 stable\*\* · Since [\d.]+$/ : /18 stable · Since [\d.]+$/);
    const decHover = await query("hover", price, qualifier);
    assert.ok(decHover.contents.value.endsWith("\n\n" + overview));

    // The function keeps its own stability and version.
    const position = lines[price].indexOf("round") + 2;
    const [round] = await query("completion", price, position);
    const text = markdown ? round.documentation.value : round.documentation;
    assert.match(text, markdown ? /\*\*Stable\*\* · Since [\d.]+$/ : /Stable · Since [\d.]+$/);
    const decimal = await query("hover", price, position);
    assert.ok(decimal.contents.value.endsWith("\n\n" + text));
    const call = await query("signatureHelp", price, lines[price].indexOf("1.25"));
    assert.match(call.signatures[0].label, /~mode : Arithmetic\.Rounding/);
    assert.deepEqual(call.signatures[0].documentation, round.documentation);
    await request("shutdown", "shutdown");
    notify("exit");
  });
}
