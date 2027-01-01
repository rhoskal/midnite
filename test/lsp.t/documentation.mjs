import assert from "node:assert/strict";
import { session } from "./client.mjs";

// The examples form a single block, even with multiple assertions. Preserve
// explicit labels, shorter fences inside a block and longer closing fences.
for (const kind of ["markdown", "plaintext"]) {
  await session(async ({ request, notify }) => {
    const documentationFormat = [kind];
    const capabilities = { textDocument: {
      hover: { contentFormat: [kind] },
      completion: { completionItem: { documentationFormat } },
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
      "## Measurements.", "## @stability experimental", "## @since 1.0.0",
      "module Measure exposing (double)",
      ...body.map(line => line ? `## ${line}` : "##"), "##", "## @since 1.2.0",
      "fun double(x : Int) = x + x", "four = double(2)",
      "price = Dec.round(1.25, ~places = 1, ~mode = Dec.TiesToEven)",
    ];
    notify("textDocument/didOpen", { textDocument: {
      ...textDocument, languageId: "midnite", version: 1, text: lines.join("\r\n"),
    } });
    async function query(method, line, character) {
      const reply = await request(method, `textDocument/${method}`, { textDocument, position: { line, character } });
      assert.equal(reply.error, undefined);
      return reply.result;
    }
    const markdown = kind === "markdown";
    // A new function with just @since makes no promise about stability.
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
    assert.deepEqual(double.documentation, expected);
    const help = await query("signatureHelp", use, lines[use].indexOf("2"));
    assert.equal(help.signatures[0].label, signature);
    assert.deepEqual(help.signatures[0].documentation, expected);

    // An imported function keeps its own stability and version.
    const price = use + 1;
    const position = lines[price].indexOf("round") + 2;
    const [round] = await query("completion", price, position);
    const text = markdown ? round.documentation.value : round.documentation;
    assert.match(text, markdown ? /\*\*Stable\*\* · Since [\d.]+$/ : /Stable · Since [\d.]+$/);
    const decimal = await query("hover", price, position);
    assert.ok(decimal.contents.value.endsWith("\n\n" + text));
    const call = await query("signatureHelp", price, lines[price].indexOf("1.25"));
    assert.deepEqual(call.signatures[0].documentation, round.documentation);
    await request("shutdown", "shutdown");
    notify("exit");
  });
}
