import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

await session(async ({ request, notify }) => {
  const { result } = await request(0, "initialize", { capabilities: {} });
  notify("initialized", {});
  let id = 1;
  function open(uri, text) {
    notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 1, text } });
    return { uri };
  }
  async function query(method, textDocument, line, character) {
    const reply = await request(id++, `textDocument/${method}`, { textDocument, position: { line, character } });
    assert.equal(reply.error, undefined);
    return reply.result;
  }
  const timer = "../testing.t/src/Timer/";
  const file = timer + "Command.nite";
  const command = open(pathToFileURL(file).href, readFileSync(file, "utf8"));
  const span = pathToFileURL(timer + "Span.nite").href;
  // Span.parse is passed to Option.and_then. Its definition isn't the import,
  // the exposing list or a doc example, and Span.nite isn't open.
  assert.deepEqual(await query("definition", command, 22, 62), { uri: span, range: range(16, 4, 9) });
  assert.equal(result.capabilities.definitionProvider, true);
  const parse = await query("hover", command, 22, 60);
  assert.deepEqual(parse.range, range(22, 60, 65));
  assert.match(parse.contents.value, /^fun parse\(text : String\) : Option<Span\.Span>\n\nA positive duration/);
  assert.deepEqual(await query("definition", command, 22, 56), { uri: span, range: range(0, 7, 17) });
  assert.deepEqual(await query("definition", command, 5, 22), { uri: span, range: range(0, 7, 17) });
  assert.equal(await query("definition", command, 22, 59), null); // dot
  assert.equal(await query("definition", command, 22, 65), null); // closing parenthesis
  assert.deepEqual(await query("definition", command, 23, 25), { uri: command.uri, range: range(23, 9, 13) });
  assert.deepEqual(await query("definition", command, 9, 81), { uri: command.uri, range: range(7, 9, 13) });
  assert.equal((await query("hover", command, 23, 20)).contents.value,
    "fun wait(span : Span.Span) uses Console.Read, Console.Write, Task.Concurrent, Task.Wait : Cli.Exit");

  // No fabricated file links for implicit imports or the embedded library.
  assert.equal(await query("definition", command, 23, 4), null);
  assert.match((await query("hover", command, 23, 4)).contents.value, /^Some : Option<Span\.Span>\n\nA value/);
  assert.equal(await query("definition", command, 22, 14), null);
  assert.match((await query("hover", command, 22, 14)).contents.value, /^fun first\(list : List<String>\) : Option<String>/);

  // An unsaved dependency repositions the binding without changing the caller's
  // version. Keep the client's spelling, even when the URI is percent-escaped.
  const source = readFileSync(timer + "Span.nite", "utf8");
  const buffer = open(span.replace("/Span.nite", "/%53pan.nite"), "# 😀\r\n" + source);
  assert.deepEqual(await query("definition", command, 22, 61), { ...buffer, range: range(17, 4, 9) });
  assert.deepEqual(await query("definition", buffer, 1, 35), { ...buffer, range: range(17, 4, 9) });
  notify("textDocument/didChange", {
    textDocument: { ...buffer, version: 2 }, contentChanges: [{ range: range(0, 4, 4), text: "\r\n" }],
  });
  assert.deepEqual(await query("definition", command, 22, 64), { ...buffer, range: range(18, 4, 9) });
  notify("textDocument/didClose", { textDocument: buffer });
  assert.equal(await query("definition", buffer, 1, 35), null);
  assert.deepEqual(await query("definition", command, 22, 60), { uri: span, range: range(16, 4, 9) });

  // Uses inside a function have the final invocation requirements, not the
  // fresh placeholders that existed when the identifier was first checked.
  const effects = "../cli.t/library/requirements.nite";
  const requirements = open(pathToFileURL(effects).href, readFileSync(effects, "utf8"));
  const signature = async (line, column) => (await query("hover", requirements, line, column)).contents.value.split("\n")[0];
  assert.equal(await signature(10, 48), "fun live() : (Int) uses Time -> Bool");
  assert.equal(await signature(10, 30), "fun filter(list : List<Int>, f : (Int) uses Time -> Bool) uses Time : List<Int>");
  assert.equal(await signature(14, 24), "step : () uses e -> Int");
  assert.equal(await signature(14, 18), "fun timed(step : () uses e -> Int) uses e : Int where e fits (Time)");
  assert.deepEqual(await query("definition", requirements, 12, 63), { ...requirements, range: range(0, 7, 11) });
  const bounds = readFileSync(effects, "utf8").split("\n")[12];
  const introduced = bounds.indexOf("e ->");
  assert.deepEqual(await query("definition", requirements, 12, bounds.indexOf("e fits")), {
    ...requirements, range: range(12, introduced, introduced + 1),
  });

  const lines = [
    "type Box<a> = Box(value : a)",
    "fun pair(x, y) = Pair(x, Box(value = y))",
    "fun first(x) = ((x))",
    "fun second(x) = match x with | Some((n)) -> ((n)) | None -> 0 end",
    "fun apply(f, x) = let fun get() = f(x) in get()",
    "fun id(item : a) : a = let copy : a = item in copy",
    'text = "λ😀" main = Pair(id(text), id(second(Some(1))))',
  ];
  const local = open("file:///unsaved%20project/Local.nite", lines.join("\r\n"));
  const jump = (line, character) => query("definition", local, line, character);
  const at = (line, start, end) => ({ ...local, range: range(line, start, end) });
  assert.deepEqual(await jump(1, 22), at(1, 9, 10));
  const x = lines[2].lastIndexOf("x");
  assert.deepEqual(await jump(2, x), at(2, 10, 11));
  assert.equal(await jump(2, x - 1), null);
  assert.equal(await jump(2, x + 1), null);
  assert.deepEqual(await jump(3, lines[3].indexOf("(n)) |") + 1), at(3, 37, 38));
  assert.deepEqual(await jump(4, 44), at(4, 26, 29));
  assert.deepEqual(await jump(5, lines[5].indexOf("a = item")), at(5, 14, 15));
  assert.deepEqual(await jump(0, 26), at(0, 9, 10));
  assert.deepEqual(await jump(0, 9), at(0, 9, 10));
  assert.deepEqual(await jump(1, 27), at(0, 14, 17));
  assert.deepEqual(await jump(1, 31), at(0, 18, 23));
  const hover = (line, character) => query("hover", local, line, character);
  assert.equal((await hover(1, 37)).contents.value, "y : b");
  assert.equal((await hover(4, 44)).contents.value, "fun get() uses e : b");
  const first = lines[6].indexOf("id("), last = lines[6].lastIndexOf("id(");
  assert.deepEqual(await jump(6, first), at(5, 4, 6));
  assert.deepEqual(await jump(6, last), at(5, 4, 6));
  assert.deepEqual(await hover(6, first), {
    contents: { kind: "plaintext", value: "fun id(item : String) : String" }, range: range(6, first, first + 2),
  });
  assert.equal((await hover(6, last)).contents.value, "fun id(item : Int) : Int");
  const main = lines[6].indexOf("main");
  assert.deepEqual(await jump(6, main), at(6, main, main + 4));
  assert.equal(await jump(6, lines[6].indexOf("😀") + 1), null);
  const api = open("file:///unsaved%20project/Api.nite", [
    "module Api exposing (Clock(..), Show(..), timed, twice)",
    "effect Clock = fun now() : Int end",
    "constraint Show<a> = fun show(item : a) : String end",
    "implement Show for Int = render",
    "fun render(item) = Int.to_string(item)",
    "fun timed(step : () uses e -> Int) uses e : Int where e fits (Clock) = step()",
    "fun twice(step) = timed(step) + timed(step)",
  ].join("\n"));
  const app = open("file:///unsaved%20project/Main.nite", [
    "import Api as A exposing (Clock(..), Show(..))",
    "fun step() uses A.Clock : Int = now()",
    "fun run(x) = handle step() with | A.now() -> x end",
    "fun display(x : a) : String where a : Show = A.show(x)",
    "main = display(run(1))",
  ].join("\n"));
  const site = (line, start, end) => ({ ...api, range: range(line, start, end) });
  // A bare operation imported by Clock(..) has no spelling of its own in
  // the import. The qualified handler and the call resolve to the same name.
  assert.deepEqual(await query("definition", app, 1, 18), site(1, 7, 12));
  assert.deepEqual(await query("definition", app, 1, 32), site(1, 19, 22));
  assert.deepEqual(await query("definition", app, 2, 37), site(1, 19, 22));
  assert.deepEqual(await query("definition", app, 3, 38), site(2, 11, 15));
  assert.deepEqual(await query("definition", app, 3, 48), site(2, 25, 29));
  assert.deepEqual(await query("definition", api, 2, 37), site(2, 16, 17));
  assert.deepEqual(await query("definition", api, 2, 16), site(2, 16, 17));
  assert.deepEqual(await query("definition", api, 3, 28), site(4, 4, 10));
  assert.equal((await query("hover", app, 2, 20)).contents.value, "fun step() uses Clock : Int");
  assert.equal((await query("hover", app, 4, 15)).contents.value, "fun run(x : Int) : Int");

  // A constraint is called by its name in this file. Only the function
  // that actually asks for it should display it, even at the same type.
  const names = [
    "import Api as A",
    "fun id(x) = x",
    "fun display(x : a) : String where a : A.Show = A.show(x)",
    "fun custom(x : b) : String where b : A.Show = A.show(id(x))",
    "fun local(x) = let fun render(y) = A.show(y) in render(x)",
    "main = A.show(1)",
    "fun run(step) = ((A.timed))(step) + A.twice(step)",
    "fun bound(step : () uses h -> Int) uses h : Int where h fits (A.Clock) = A.timed(step) + A.twice(step)",
    "fun other(step) = let fun within(f) = A.timed(f) in within(step)",
    "fun pure() = A.timed(fn () -> 1) + A.twice(fn () -> 1)",
    "fun both?(x, y) = x == x and y == y",
    "fun same?(x) = both?(x, x)",
    "fun nested?(x) = both?([x], Some(x))",
    "fun compare?(x, y) = x == x and y < y",
    "fun stronger?(x) = compare?(x, x)",
    "fun outer(k, tag : () uses e -> Int) = let fun go(f : () uses h -> Int) where h fits (A.Clock, e) = k(f) in go(tag)",
    "fun found?(x, xs) = match xs with | [] -> False | y :: ys -> x == y or found?(x, ys) end",
    "fun repeat(step, n) = if n == 0 then A.timed(step) else repeat(step, n - 1)",
    "fun local?(x) = let fun again?(v) = v == v or again?(v) in again?(x)",
    "fun half(x) = x / 2",
    "exact = half(19.99)",
    "whole = half(7)",
    "fun tenth() = 0.1",
    "binary : Float = tenth()",
    "decimal = tenth()",
    "rate = (0.0_5e1)",
    "big = 0x20_0000_0000_0001",
    "fun add(x, y) = Pair(x, y + 0.5)",
    "fun show() = let total = 0.1 + 0.2 in Float.to_string(total)",
    "fun match_float?(x : Float) = match x with | -0.5 -> True | _ -> False end",
    "fun fixed() = let total : Rational = 0.1 + 0.2 in Float.to_string(Float.approximate(total))",
    "fun shifted(x) = (x + 0.5) / 2",
    "answer = shifted(1)",
  ];
  const client = open("file:///unsaved%20project/Names.nite", names.join("\n"));
  const shown = async (line, name) => (await query("hover", client, line, names[line].indexOf(name))).contents.value;
  assert.equal(await shown(2, "show"), "fun show(item : a) : String where a : A.Show");
  assert.equal(await shown(3, "show"), "fun show(item : b) : String where b : A.Show");
  assert.equal(await shown(3, "id("), "fun id(x : b) : b");
  assert.equal(await shown(4, "render"), "fun render(y : b) : String where b : A.Show");
  assert.equal(await shown(5, "show"), "fun show(item : Int) : String");
  for (const name of ["timed", "twice"]) {
    assert.equal(await shown(6, name), `fun ${name}(step : () uses e -> Int) uses e : Int where e fits (A.Clock)`);
    assert.equal(await shown(7, name), `fun ${name}(step : () uses h -> Int) uses h : Int where h fits (A.Clock)`);
    assert.equal(await shown(9, name), `fun ${name}(step : () -> Int) : Int`);
  }
  assert.equal(await shown(8, "within"), "fun within(f : () uses e -> Int) uses e : Int where e fits (A.Clock)");
  // A use can merge two parameters, or put one inside another type. Only
  // the constraints still needed on its variables belong in the signature.
  assert.equal(await shown(11, "both?"), "fun both?(x : a, y : a) : Bool where a : Eq");
  assert.equal(await shown(12, "both?"), "fun both?(x : List<a>, y : Option<a>) : Bool where a : Eq");
  assert.equal(await shown(14, "compare?"), "fun compare?(x : a, y : a) : Bool where a : Comparable");
  assert.equal(await shown(15, "go(tag)"), "fun go(f : () uses e -> Int) uses e1 : a");
  // Recursive uses can precede discovery of a function's constraints.
  assert.equal(await shown(16, "found?(x, ys)"), await shown(16, "found?"));
  assert.equal(await shown(17, "repeat(step, n -"), await shown(17, "repeat"));
  assert.equal(await shown(18, "again?(v) in"), await shown(18, "again?"));
  // Hover on the definition stays generic. Uses reflect the final context
  // or default, even when the literal is in the function body.
  assert.equal(await shown(19, "half"), "fun half(x : a) : Rational where a : Exact");
  assert.equal(await shown(20, "half"), "fun half(x : Rational) : Rational");
  assert.equal(await shown(21, "half"), "fun half(x : Int) : Rational");
  assert.equal(await shown(22, "tenth"), "fun tenth() : a where a : Fractional");
  assert.equal(await shown(23, "tenth"), "fun tenth() : Float");
  assert.equal(await shown(24, "tenth"), "fun tenth() : Rational");

  // Literals have a final type, but no binding to follow or rename.
  assert.equal(await shown(19, "2"), "2 : Int");
  assert.equal(await shown(20, "19.99"), "19.99 : Rational");
  assert.equal(await shown(22, "0.1"), "0.1 : a where a : Fractional");
  assert.deepEqual(await query("hover", client, 25, 11), {
    contents: { kind: "plaintext", value: "0.0_5e1 : Rational" }, range: range(25, 8, 15),
  });
  assert.equal(await query("hover", client, 25, 15), null);
  assert.equal(await query("definition", client, 25, 11), null);
  assert.equal(await query("prepareRename", client, 25, 11), null);
  assert.equal(await shown(26, "0x"), "0x20_0000_0000_0001 : Int");
  assert.equal(await shown(27, "0.5"), "0.5 : b where b : Fractional");
  assert.equal(await shown(28, "0.1"), "0.1 : Float");
  assert.equal(await shown(29, "-0.5"), "-0.5 : Float");
  assert.equal(await shown(30, "0.1"), "0.1 : Rational");
  assert.equal(await shown(31, "0.5"), "0.5 : a where a : Fractional, a : Exact");
  assert.equal(await shown(32, "1"), "1 : Rational");
  assert.equal((await request(id++, "shutdown")).result, null);
  notify("exit");
});
