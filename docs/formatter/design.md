# `midnite fmt` · design for review

**Proposal, not a shipped command.** Based on `main` at `2fa391d` (#94). [Compare the Midnite layouts](visual-guide.md) · [Evidence from eight formatters](research.md)

The promise I'd make: **you decide what the program says, the formatter decides how it fits on the page.** A reader should recognise a pipeline, a decision or the start of a definition from across the room. A writer should be able to paste in a badly spaced function, save, and trust that no example, literal, comment or binding changed its meaning.

One style per Midnite release. No project file, line-width option, ignore comments or per-function exceptions. An editor, CI and the CLI should get the same answer without finding a project or running a program. This isn't a linter, an import organiser, a syntax migration or a way to repair invalid programs.

## Reading in paragraphs

[The revised examples](visual-guide.md#reading-in-paragraphs) replace the first study's recommendation of C. **Indentation shows what belongs inside what. Blank lines show where the next idea starts.** A pattern and its answer are one paragraph. Two patterns and their answers are two paragraphs. The stages of a pipeline are one expression; putting blank lines between them would erase that distinction.

Use four spaces per step. Keep even a single export, one binding, one pipeline stage or a one-word match answer in its full structural frame.

Use [conventional separators for parameters and arguments](visual-guide.md#commas-at-a-call-site). Keep `(` attached to the name. When the list breaks, put one item per line with a comma after each item except the last. Vertical list literals and `exposing` keep their leading commas; sum types keep their leading bars.

Align the bars of a `match` or `handle` with its opening keyword. Separate [local bindings](visual-guide.md#give-even-one-binding-a-frame) with one blank line. [Fit lists from scratch](visual-guide.md#editing) so removing a long row restores the same layout as writing the shorter list directly.

## Layout contract

Use **structure, then fit, then overflow**, in that order. The program determines where a break is legal and useful. Width only chooses between those shapes. No padding based on a neighbouring definition, arrow or field, no breaks based on the length of a module name alone.

Start with a **soft target of 88 columns**, including indentation and closing punctuation. A line of exactly 88 characters fits. Break longer lines where the syntax allows, but never split a literal or reflow a comment to meet the target. See [how the target affects a pipeline and a concatenation](visual-guide.md#the-88-column-target).

### A page

- Keep source order everywhere, including `exposing`, imports, implementations mixed with functions, constructors, operations and local bindings. Don't materialise implicit imports. Keep scripts headerless.
- One name per line in the module header. Group an import's alias and exposing list with the import if they fit; otherwise use the same vertical exposing list. `Type(..)` stays together.
- **Two empty lines** before the first top-level definition after a header or imports, and between top-level definitions. Count any attached comments and documentation as part of the following definition. Never separate a doc from its owner.
- **One empty line** between header and imports, between successive local bindings, between arms of a `match` or `handle`, and before `else` or `else if`. Keep standalone comment paragraphs distinct; preserve a single existing gap between import groups.
- **No empty line** between a pattern and its answer, within a pipeline, between items in a list of names, fields, arguments or constructors, or just inside a block or delimiter. Don't pad the first or last arm. Keep imports within a group together.
- Indent in steps of four spaces, no generated trailing blanks. One final line break after the last item, including a final comment; no leading blank lines. Empty or whitespace-only input becomes empty. Preserve uniform CRLF; use LF for new or mixed input. This policy only governs generated whitespace, never bytes inside protected source text.

### A definition

- Keep `name : Type = value` when flat. Otherwise start the RHS one step below `=`. Same for a field value and a binding with `<-`. A `fun` body always starts below its `=`, including a local `fun`. Never synthesise a type, `uses` or `where`.
- Try a whole signature, including `=`. If it doesn't fit, break the parameters one per line, closing at the definition's indent with the result and clauses. If the suffix itself won't fit there, keep a fitting parameter list together and stack `uses`, `:`, `where` two steps in. Leave `=` on the final clause. A long clause can break its own comma-separated list, one per line another step in. Don't split `()`.
- A multi-constructor `type` always has `=` on the head, then one `|` per constructor a step in. A single constructor has **no** bar and stays on the head if it fits; otherwise move it down before opening up its fields. `effect` and `constraint` have indented signatures and a closing `end`; `foreign effect` only has a name. `implement` ends in the provider name.
- Use `List<Pair<k, v>>`, `(a, b) uses e -> c`, `e fits (Time, rest)`. Long nested types use the same one-per-line rule inside their own delimiters. Keep the arrow with the parameter types and invocation requirements when possible; a long result goes below the arrow. Never invent grouping parentheses in a type.

### An expression

- No space inside a flat pair of delimiters; one after a comma. In broken parameter and argument lists, put the comma after the preceding item. Calls attach to their callee. `fn (x) -> expression` can be flat. When a call breaks, one argument per line one step in and a closing `)` back at the start of the construct's line. Reconsider each argument independently, including callbacks. A multiline `fn` body starts a step below `->`. Same layout for constructor fields and `..source` updates. No final commas.
- Try `[first, next]` on one line regardless of how the author wrapped the list. If it doesn't fit or an item or comment forces a break, use `[ first`, `, next`, `]` down one column; each item starts two characters in. Don't guess which lists are tables.
- A pipeline starts with its input; each `|>` starts another line at the same indent. Calls within stages fit independently. Don't turn a pipe into a normal call, combine stages or drop the empty `()` of a stage.
- `if condition then`, indented result, `else`, indented alternative. `else if` stays at the outer level. `match subject with` and `handle target with state = initial` open similar frames. If a subject or condition needs a block, put it between its keywords on indented lines. Keep state on the `with` side; a long initial value breaks after `=`.
- [Align `|` and `end`](visual-guide.md#where-a-paragraph-begins) with `match` or `handle` and a standalone `with`. **Every** arm ends its head with `->` and starts its answer on the next line, one step past the bar. This applies to alternatives, not a callback's `fn` or a function type. A long pattern breaks within its own delimiters, keeping `->` on its last line. Use the written pattern, including prefix strings, parentheses, `::`, field renaming, qualified constructors and `_`. Handler parameters are names, not call arguments.
- `let` and `in` each occupy a line, even for one binding. Indent the bindings one step, keeping a short `name = value` or `pattern <- call()` together. The result starts on the line after `in`, aligned with `let`.
- Spaces around infix operators, annotation colons, `=`, `<-` and `->`; one after `not`; none after numeric negation, `~` or update `..`, or around dots. Break long operator chains before the loosest operators first, one continuation step in, keeping equal-precedence continuations level. This is layout only: don't regroup, even for `+` (checked overflow), `<>`, `++` or `::`. Respect parentheses, right-associative powers, short circuiting and the extent of `if`, `let` and `fn`.
- A comment or protected token can override any of those spacing rules. Never split a name, escape, number, string or comment just to meet the target. Count Unicode scalar values in **source spelling**, including punctuation, as [diagnostics](../../lib/diagnostics.ml) do. Not UTF-8 bytes, terminal cells or the decoded length of a string.

## The command

[The command slot](../../bin/cmd_format.ml) currently prints a placeholder and succeeds. I'd replace it with these modes, using the existing Cmdliner conventions. This is a proposed session, not output from a working formatter:

```console
$ midnite fmt --check
src/Main.nite
test/GreetingTest.nite
$ midnite fmt
Formatted src/Main.nite
Formatted test/GreetingTest.nite
$ midnite fmt --check
```

| Invocation | Effect |
|---|---|
| `midnite fmt [PATH ...]` | Format the selected files in place. Report only files actually replaced. No prompt. No output when already clean. |
| `midnite fmt --check [PATH ...]` | No writes, not even temporary files. List differing paths on stdout, one per line. Exit 1 on differences, 0 if clean. |
| `midnite fmt --stdout FILE` | Preview one file. Only the complete formatted source on stdout. |
| `midnite fmt --stdin` | Read one UTF-8 source to EOF, write only complete formatted source to stdout. Use `<stdin>` for diagnostics. No files, project lookup or implicit selection by terminal detection. |

Modes are exclusive. No `--diff` in the first cut; `--stdout` and ordinary diff tools cover inspection. The case for a default preview is protection against unintended writes. I'd favour an explicit `fmt` verb that does the job, **provided** that discovery stays narrow and the preflight below is mandatory. Even on a terminal, don't ask CI or an editor a question.

- **Selection.** No path means the current directory. For a project directory, take `src/` if present, otherwise that directory, plus its `test/` if present. In each root include non-hidden `.nite` files (including scripts and test helpers), descending only through directories beginning with an uppercase ASCII letter, as [test discovery](../../bin/test_plan.ml) does. Apply the same rule to a named subtree. A project is recognised by its immediate `src/` or `test/`, not a search up to the Git root. Don't discover imports. Explicitly name other roots such as `scripts/` or `stdlib/`, or a specific `.nite` file. Don't silently accept a missing input, wrong extension or an empty selection.
- **Predictability.** Sort by path, process overlapping selections once, including aliases for the same file on case-insensitive volumes. No reliance on Git, shell globs, locale or a project that type-checks. Don't wander into `.git`, `_build`, dependencies, fixtures under `*.t` or ignored `examples/` from the repository root. This is a module-tree convention, **not** a promise to honour `.gitignore`. It also excludes lowercase subfolders containing scripts unless named. `midnite fmt --check stdlib test/Library test/Support` is the explicit repository check.
- **Links.** Don't follow directory links. Reject an explicitly linked path or linked source file with a diagnostic rather than quietly checking or overwriting its target. Reject multiply linked files and special files. A read-only file can be checked or previewed. Formatting must not bypass write protection by replacing a name in a writable directory.
- **Failures.** Show the ordinary source diagnostic with path, line, column, underline and hint on stderr, using the input snapshot, not a second read. A broken input is not merely “unformatted”. In a batch collect independent input errors in stable order, don't emit a success list, and make **no source changes**. For example, [apart.nite](../../test/cli.t/documented/apart.nite) should still say “this doc comment is not directly above a declaration”, not quietly remove the gap. Follow [the other commands](../../bin/main.ml): 123 for reported input/I/O errors, 124 for usage, 125 for an internal failure, reserving 1 for a successful check that found differences, like the separate test-failure status. Don't send a candidate to an editor if verification fails.

## Compiler boundary

The formatter should be a pure, whole-source operation, taking a filename for diagnostics and returning either verified text, an input diagnostic, or a distinct internal failure. Keep paths and file replacement in the CLI/host. A small `lib/formatter/` library can depend on `common` and `frontend`; no checker, backend, standard library, Node, project evaluation or editor dependency. Give new OCaml modules documented interfaces.

### Don't build another parser

| Approach | What breaks in Midnite |
|---|---|
| Whitespace pass over tokens | `n<-1` and the arrow in a `let` use the same lexer tokens. The two `uses` in a callback signature have different owners. Tokens don't say where a branch body ends. |
| Unparse just the AST | Parentheses, escape and number spelling, optional first bars, the spelling of `~name` vs `~name = name`, and ordinary comments can disappear. Declaration categories lose their interleaving. Diagnostic source printers are deliberately not lossless. |
| A new concrete grammar | Every extension and every diagnostic now needs two implementations. A real cost for a language still changing. |
| **Existing parser + original tokens, source and gaps** | More bookkeeping than an AST printer. But the parser decides syntax; the formatting layer only recovers details of *how that successful parse was written*. |

1. **Parse the file as written.** Check UTF-8. Use [`Parser.parse_program`](../../lib/frontend/parser.mli), not `Cli.compile`, `Loader.load`, the typed tree or an expression-only entry. A file with unresolved imports or a type error can be formatted. A lexer/parser error, including an invalid doc attachment, cannot. Never run the source or its examples. No speculative output for a partial tree.
2. **Index the source.** A separate linear scan with [the existing lexer](../../lib/frontend/lexer.mli) is a simple starting point: drain both comment channels at each token **through EOF**. Keep original byte spans, lexemes, line boundaries and `after_code`. No regex over strings. A separate scan avoids recording parser lookahead on copied lexers and changing the normal compilation path. If measurement later warrants it, record only committed parser consumption instead.
3. **Associate syntax with the written pieces.** Merge the already ordered declaration lists in [`Ast.program`](../../lib/frontend/ast.mli) by start offset; include the doc with its owner. Index matching parentheses and brackets once. Use node spans and the punctuation in the gaps to retain every explicit layer of grouping, including around a pattern or the right-hand call of a pipe. Type angles are contextual, not a global delimiter stack. Some spans cover only the name, others cover surrounding punctuation; don't equate a span with a complete print recipe. Keep the AST for structure and a small source-order view for printing. Don't duplicate every AST node or put formatting fields throughout type checking.
4. **Account for contextual tokens.** The parser [combines `<` and `-`](../../lib/frontend/parser.ml#L255) at a fallible binding's `arrow` span; elsewhere print the comparison and unary minus separately. It can [split `>=`](../../lib/frontend/parser.ml#L524) at a type close, as in `numbers : List<Int>= []`. Record that precise boundary, not a global token rewrite. If an AST span isn't sufficient, expose a narrow parser fact at the actual decision, not a second angle-bracket grammar. Keep `~x` shorthand as written. The one deliberate punctuation insertion is a missing initial `|` for a **multi**-constructor type. Insert it immediately before the first constructor, after any preceding comment lines.

### Comments are part of the input, not a clean-up pass

- Give each ordinary comment a gap between two concrete tokens (including start/end sentinels), an order within that gap, and a trailing/standalone role. Distinguish the two sides of a comma, arrow, operator or opening delimiter. A trailing comment gets a space after its token and forces a line break *after* the comment. Don't wrap or trim its text. An overlong suffix can exceed the target. A standalone comment stays on its own line in the same gap, indented with the item or enclosing block. Preserve one paragraph gap where present. Handle files with just comments.
- When a leading comma would cross a comment, prefer end-of-line separators for that group. If a specific separator is forced to the following line by a comment *before* it, keep it there even in a mixed group. The local exception is less harmful than making a comment about the wrong item. Never insert code after a `#` on the same line.
- The parser owns `##` attachment. Copy the original block **with margins and interior lines**, not reconstructed text from [`Ast.doc`](../../lib/frontend/ast.mli). `##` by itself can be a meaningful blank line. `###` is ordinary. [`Doc_comment.parts`](../../lib/frontend/doc_comment.ml) recognises fenced blocks; [`Example.of_doc` and `Example.parse`](../../lib/frontend/example.ml) group continuations and preserve original columns. [The `Margin` experiment](visual-guide.md#comments) makes the risk observable. No reflow, changing fence info, or recursive formatting of an example. An example can be incomplete or intentionally failing without the surrounding source being unparseable.
- Use the original token slices for strings, chars and numbers. For a multiline string, lay out the opening token at the chosen position and copy its bytes through the closing quotes, including interior line endings and the closing indentation. Resume normal layout **after** the quotes; a comment or `)` may follow there. No global `trim`, newline conversion or indentation pass over the output.

### How to choose breaks

Take the group idea from [Wadler](https://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf) and nesting from [Leijen](https://hackage.haskell.org/package/wl-pprint/docs/Text-PrettyPrint-Leijen.html). The syntax printer describes a few acceptable layouts. A separate small renderer chooses among them. This keeps “does a pipeline always break?” out of the width algorithm.

- A document needs text, concatenation, nesting by a fixed step, hard lines, soft lines that flatten to a space or nothing, groups, and a way to select punctuation layout in a broken group. Add protected multiline slices and explicit comment line endings, not a general plugin API. Never hide a newline inside ordinary measured text.
- Cache the cost of a flat rendering bottom-up, saturating beyond the target. A hard line makes a flat rendering impossible. Include mandatory suffixes such as the comma, `)`, ` ->`, ` then` or ` =` in the enclosing fit decision. Don't count only the middle of a line. A broken group gives its children fresh decisions at the new indent. For the long `Result.map` in [the `project` example](visual-guide.md#where-a-paragraph-begins), the pipeline is forced, the call doesn't fit, the `fn` now fits, and the `Pair` stays a single expression.
- Flatten a chain for *layout* by walking the appropriate AST spine, stopping at explicit parentheses. Keep associativity and order. Avoid repeatedly rescanning token ranges or rendering whole subtrees just to learn their length. Use a work stack for large sequences; test deep trees and very long chains rather than assuming recursion is safe.

**OCaml choice.** [`Format`](https://ocaml.org/manual/5.3/api/Format.html) boxes are useful for streaming messages, but a poor place to intertwine source slices, comments and alternate delimiter layouts. [PPrint](https://github.com/fpottier/pprint/blob/767ef4ae0d5de95b21e0d650e8bb752830d75a47/src/PPrintEngine.mli) is a much closer fit: groups, `ifflat`, nesting and [cached requirements](https://github.com/fpottier/pprint/blob/767ef4ae0d5de95b21e0d650e8bb752830d75a47/src/PPrintEngine.ml#L301-L327). Its ordinary strings can't contain newlines; verbatim blocks and suffix accounting need special care. I'd start with a small private document interface and a measured renderer along those lines, **not** a search over line partitions or the full Prettier engine. Prefer PPrint behind that interface if it handles the two special cases more simply. No dependency needed for the design; any later dependency belongs in `dune-project`.

## Refuse unsafe output

The strongest test for a source formatter isn't “the compiled example printed the same result”. A changed comment, reordered export list, missing parenthesis or different example can pass that test.

For a changed candidate, before **any** output or write:

1. Parse it again with the same frontend. Compare the whole untyped trees ignoring locations, not just the last definition or inferred types. Use an exhaustive, typed comparison or location-erasing traversal so a new syntax constructor creates work the compiler can point out. Include all declarations, annotation and requirement structure, pattern shape, argument kinds/order, literal values, doc contents and ownership.
2. Independently compare the concrete token sequence, including original literal bytes, parentheses and declaration order. Only permit the documented type-close split and optional first bar at their verified grammar positions. Verify ordinary comment bytes, order, gap and trailing role, and protected doc blocks with their owners. Spans change; token identity here means ordinal in the corresponding sequence, not old coordinates. Don't use the same pretty-printer as the equality check.
3. Render the reparsed candidate once more and require **byte equality**. A second different output is a bug, not a request to keep iterating. Unchanged input is already a fixed point. Treat any mismatch as an internal failure; show the path, stage and relevant span if known, not a misleading Midnite syntax error. Leave the original alone.

This costs more than trusting a single pass. Start with the checks enabled, measure before optimising, and don't let `--check`, stdin and write mode disagree.

## Replacement, not truncation

[**`Cli.write`**](../../bin/cli.ml) truncates and can make directories. [**`Publication.at`**](../../lib/host/publication.mli) intentionally never replaces. Neither has the contract of a source editor. Use the descriptor-relative, no-follow operations of [**`Host.Directory`**](../../lib/host/directory.mli) and a distinct, narrow replacement operation for the compiler. Don't weaken the runtime file grants. `with_destination` isn't a read-only path walk.

1. Discover and read snapshots in a deterministic order. Inspect a candidate before opening and recheck the actual descriptor (regular file, one link); don't open a pipe and wait. Check every input and format the complete batch before replacing anything. Leave identical files alone, including mode, inode and modification time.
2. Stage changed files under exclusive temporary names in the same open parent directories, with private initial permissions. Write all bytes, handle delayed write/close errors, preserve ordinary permissions and ownership, and refuse replacement where needed protections can't be carried over. Include read-only, special mode bits, ACLs and extended attributes in the platform review. Don't silently weaken access or discard protected metadata. Clean up only temporary entries still belonging to this operation. Finish staging **all** files before publishing the first.
3. Recheck parent, named entry, identity, metadata and content against the snapshot before replacing. Abort on a detected concurrent edit. Publish by same-directory atomic replacement, never by unlink-then-create. Stop on the first publish failure; name any files already replaced and clean up the remainder. No claim of a multi-file transaction, durability after power loss, or portable compare-and-swap between the last check and rename. An editor should use stdin for an unsaved buffer.

## What would count as done, after approval

1. **Freeze examples first.** Turn approved before/after pairs into goldens, including full modules, not only fragments. Test fit at 87, 88 and 89 columns, including indentation and closing punctuation. Add edit/undo tests and a parse/format/parse/fixed-point property. Mutate legal whitespace and comments in real inputs and generate small programs with nested calls, patterns, effects and operators. Exercise all AST forms, long names, empty files, CRLF, non-ASCII, escapes, extreme numeric literals, trailing comments, comments in empty delimiters and at EOF, and the `Margin` case. Deliberately corrupt output to prove the checks reject it.
2. **Validate a corpus without touching it.** At this revision: parse all 228 tracked `.nite` files, check round trips on the 216 parseable ones, and confirm the other 12 still give source diagnostics and no writes. Don't demand that type-error fixtures type-check. Include positive snippets from OCaml tests, starter output, test projects and runnable examples in their own contexts. Exercise the full embedded library too: [`stdlib/embed.ml`](../../stdlib/embed.ml) appends a generated `.nite.inc` table to `Tzdb`; don't edit that table. Measure large inputs, deep nesting, memory, time and changed lines, and inspect outliers. Local ignored trials can inform review, never be a CI dependency or migration target.
3. **Test the command.** Cram tests for paths, discovery, stdin, preview, check status, clean reruns, diagnostics and batches containing a broken input. Host tests for permission failures, no-follow traversal, links, races, interrupted staging, short writes, partial publication and cleanup. Compare check/write/preview bytes. Neither selecting a directory nor checking an input should need Node.
4. **Teach the same style.** Document the contract and CLI in `docs/language.md` and help, keep `.editorconfig`'s four-space `.nite` indent, and ensure a fresh `midnite init` passes `fmt --check`. Update starter strings and the tested [getting-started guide](../../test/getting-started.t/run.t) together. Review examples in the language guide. Don't reformat prose, negative fixtures or intentionally odd syntax tests. Check example results and generated pages; never edit `docs/library/*.md` by hand.
5. **Separate the migration.** Keep the mechanical library/test-source diff independently reviewable from the engine and CLI. Replace the temporary line heuristics of `test_library_layout` with formatter checks on the intended files, retaining explicit goldens for the original four decisions. No blanket walk over every `.nite` file in the checkout. Run `just fmt` (Dune/OCaml, not `midnite fmt`), `just build`, `just test`, the library examples and the new formatter checks. Inspect generated diffs, promote only intentional pages and rerun. Open a PR against `main` with the evidence and migration boundary; don't merge it.
