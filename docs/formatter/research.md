# What to borrow from other formatters

Design study for `midnite fmt` · [Read the Midnite layouts first](visual-guide.md) · [Compiler and CLI design](design.md)

**A common style, a unique layout for each syntax tree, and a line limit are three different promises.** Go mostly makes the first, Elm gives you a way to conduct the rhythm of a page, and Prettier actively tries to undo much of that direction. All three save a great deal of work. We get to choose which decisions Midnite should take away.

## A small reading experiment

I ran the eight tools below in a scratch directory, with no project preferences. I used syntax-equivalent *tasks*, not identical programs or performance benchmarks. Each file included two versions of a filter/map chain, a tiny choice, a deliberately split three-element collection, a comment after the first element, a long call, and, where convenient, a callback. All eight outputs were byte-stable on a second pass on these files. This says nothing about their entire input languages.

| Tool run | Short chain, first typed flat / with a break | Three numbers typed `1,` then `2,3` on the next line | Long call with three computed arguments |
|---|---|---|---|
| elm-format 0.8.8, Elm 0.19 | flat / **all steps vertical** | one per line, leading commas | one 128-character line |
| gleam format 1.19.2 | flat / **all steps vertical** | flat | one argument per line, final comma |
| mix format 1.18.6 | flat / flat in a `def …, do:`; a separate vertical pipe chain stayed vertical | flat | arguments below `send(`, no final comma |
| ocamlformat 0.29.0, default | flat / flat | flat | `send request` together, remaining arguments below |
| Fantomas 7.0.3 | flat / flat, below `=` | flat | `send` alone, then each argument |
| gofmt, Go 1.27.4 | single-line nested calls / retained a break after the outer `(` | kept the split | one line, over 130 characters |
| rustfmt 1.10.0, edition 2024 | flat / flat method chain | flat | arguments below `send(`, final comma |
| Prettier 3.6.2, Babel | flat / flat method chain | flat array | arguments below `send(`, final comma |

The short chain in Elm was `users |> List.filter active |> List.map label`; the second input broke **only before the first pipe**. The list in Elm was `[1,` then `2, 3]`. The long RHS was `send request (findPrimaryAddress request.account) (lookupDeliveryWindow request.preferences) (defaultOptions request.source)`. I adjusted names, delimiters, field access, and labels to the host languages. None of the tools needed definitions of these names. Commands: `elm-format --stdin --elm-version 0.19`, `gleam format --stdin`, `mix format -`, `ocamlformat --enable-outside-detected-project --impl -`, `fantomas Sample.fsx --out Result.fsx`, `gofmt`, `rustfmt --edition 2024 --emit stdout`, `prettier --parser babel`.

### Look where your eye goes

Actual elm-format output, including the spaces between definitions:

```elm
short users =
    users |> List.filter active |> List.map label


split users =
    users
        |> List.filter active
        |> List.map label


pick ready =
    if ready then
        1

    else
        0
```

Actual Gleam output:

```gleam
pub fn short(users) {
  users |> list.filter(active) |> list.map(label)
}

fn split(users) {
  users
  |> list.filter(active)
  |> list.map(label)
}

fn pick(ready) {
  case ready {
    True -> 1
    False -> 0
  }
}
```

In Elm I can find the next definition without reading the current one. In Gleam I can follow the data down a single column. Neither benefit depends on trailing commas, currying or the implementation language. Conversely, Elm's four-space step plus whitespace application does **not** tell us how to place the `(` of a Midnite call with `~expected` and a callback.

### The same words can become a different comment

I marked the first item of a pair with “retry once”. The punctuation was appropriate to each language. These are actual outputs:

```elm
notice =
    [ 1 -- retry once
    , 2
    ]
```

```gleam
fn notice() {
  [
    1,
    // retry once
    2,
  ]
}
```

```elixir
  # retry once
  def notice(), do: [1, 2]
```

```rust
const NOTICE: [i32; 2] = [
    1, // retry once
    2,
];
```

The Gleam and Elixir inputs put the comment **after the comma**, on the line of `1`. No text was lost, yet I could now read a note on `2` or on the whole function. Not a useful trade for Midnite. Neither counting nor comparing the text of comments in order detects this change. A formatter needs to know the token gap **and** whether the comment was trailing. In particular, a leading-comma style must make an exception for `1, # …` or have a carefully justified rule for crossing punctuation.

### Stable isn't the same as reversible

I formatted a short value, added an 82-character string as one more field or element, formatted again, then deleted just the new line and formatted once more.

| Tool | Start | After deleting the addition |
|---|---|---|
| Prettier | `const obj = { name: true, age: 10 };` | the two original properties **still vertical** |
| Gleam | `["one", "two"]` | the two original words **still vertical**, with the comma after `"two"` |

Prettier saw a newline after `{`; Gleam saw the newly final comma. Both results are idempotent. Neither can tell a deliberate vertical layout from one the formatter itself just created. A rule like “honour any newline” has a real edit-history cost. Choose that cost *per construct*, not as a global switch.

As a counterexample, ocamlformat made `let f = function Small -> 0 | Large -> 1` a single line. Adding a long `Label x` arm broke **both old arms** onto new lines too. Reversibility is good, but it doesn't make all edits small. Giving each alternative its own line and fitting its answer independently avoids this particular cliff.

### What does a failing check mean?

I also tried each tool's non-writing check on the original sample, its formatted version and the original followed by a line containing just `(`. All eight left the input file alone in all three cases, and returned 0 for the clean file. The other two statuses and the report for an unformatted file varied:

| Check | Needs formatting | Broken syntax | Report for a difference |
|---|---:|---:|---|
| `elm-format --validate` | 1 | 1 | JSON on stdout, including version in the message |
| `gleam format --check` | 1 | 1 | Paths on stderr |
| `mix format --check-formatted` | 1 | 1 | Paths and changes on stderr |
| `ocamlformat --check` | 1 | 1 | Silent in this trial |
| `fantomas --check` | 99 | 1 | Path and “needs formatting” on stdout |
| `gofmt -l` | 0 | 2 | Paths on stdout; a list, not a failing check |
| `rustfmt --check` | 1 | 1 | Diff on stdout |
| `prettier --check` | 1 | 2 | Progress on stdout, paths and advice on stderr |

Same versions and language flags as above, using files with the appropriate extensions. `ocamlformat` was again enabled outside a project. I'd take the path list, distinguish a cleanly detected difference from a tool or input error, and keep source output for editors completely separate from progress messages. No need to guess whether the caller is human by looking for a terminal.

## Design evidence

These are observations from the tools, source and documentation, plus my assessment. Issue threads illustrate disagreements, not vote counts or surveys. Links to code point to the inspected versions or revisions; some of the design discussions describe earlier implementations.

### Elm — make the page recognisable before the words

- [Goals and CLI](https://github.com/avh4/elm-format/tree/0.8.8), [lists](https://github.com/avh4/elm-format/blob/0.8.8/Style%20Guide/Lists.md), [imports](https://github.com/avh4/elm-format/blob/0.8.8/Style%20Guide/Imports.md). One style, not a menu. Fixed positions for names, `=`, alternatives and opening punctuation make scanning vertically cheap. The leading comma makes the next element *start* in a known place. A short definition pays the same vertical entry fee as a long one. The running version printed `[ 1, 2, 3 ]` for a flat list even though the small-list example in that guide shows `[1, 2, 3]`.
- [Expression parser](https://github.com/avh4/elm-format/blob/0.8.8/elm-format-lib/src/Parse/Expression.hs), [boxes](https://github.com/avh4/elm-format/blob/0.8.8/elm-format-lib/src/Box.hs#L60-L81), [group layout](https://github.com/avh4/elm-format/blob/0.8.8/elm-format-lib/src/ElmFormat/Render/ElmStructure.hs#L251-L284), [rendering](https://github.com/avh4/elm-format/blob/0.8.8/elm-format-lib/src/ElmFormat/Render/Box.hs). The parser records selected breaks. `SingleLine`, `Stack` and `MustBreak` (notably line comments) are already shaped pieces. A group can use a row if the children are single and it isn't forced open; otherwise it prefixes and stacks. This is not a global page-width search. My one-line import and export lists were sorted; a vertically typed header stayed vertical and was sorted too.
- [Two or four spaces?](https://github.com/avh4/elm-format/issues/158), [one-line ifs](https://github.com/avh4/elm-format/issues/209), [multi-line-only pipes](https://github.com/avh4/elm-format/issues/447), [maximum length](https://github.com/avh4/elm-format/issues/324). The competing arguments are about seeing the outline versus losing local context, especially in callbacks; also about who wraps generated code. The maintainer tried different indents on real programs. So should we.
- In a follow-up I gave elm-format the equivalent of `Support.Table.row` and `each`, including the nested `case` in the local `walk`. Each pattern stayed next to its answer, with one empty line between arms at **both** levels. There were two empty lines between functions. Even a tiny local `original = now ()` split after `=`. These are separable decisions: [the revised Midnite layouts](visual-guide.md#reading-in-paragraphs) keep the two empty lines between top-level definitions, use `|` to separate arms and leave a short binding intact.
- I also tried mixed names. With no `@docs` groups, elm-format put `A`, `Thing`, `X`, `Y(..)`, `Zebra` before the values, and `map`, `map12`, `map2` in that order. `@docs` supplied a different order for the names it listed. Repeated exports were merged.
- **Take** the stable outline, the left edge, the hierarchy of blank lines and the default ordering of module exports. **Don't take** import sorting, deduplication, Markdown rewriting or the assumption an author has already wrapped long text. In Midnite a repeated export deserves a diagnostic and doc examples are executable.

### Gleam — the closest call sites

- [CLI and check/write paths](https://github.com/gleam-lang/gleam/blob/v1.19.2/compiler-cli/src/format.rs), [formatter](https://github.com/gleam-lang/gleam/blob/v1.19.2/format/src/lib.rs#L26-L75), [pipelines](https://github.com/gleam-lang/gleam/blob/v1.19.2/format/src/lib.rs#L2070-L2119), [document forms](https://github.com/gleam-lang/gleam/blob/v1.19.2/pretty-arena/src/lib.rs#L395-L499). A single style: two spaces, 80 target, compiler parser, untyped tree plus `ModuleExtra` (separate comment kinds, blank lines, newlines and trailing commas). Arena-backed groups with strict/flexible breaks, nesting, forced breaks and premeasured grapheme lengths. The CLI collects differences before writing. Imports can sort within groups separated by comments/space.
- The [pipeline discussion](https://github.com/gleam-lang/gleam/issues/1622#issuecomment-1314131799) matches the split/flat result. Four short pipes in one input also stayed inline. A short list with newlines **around both brackets** still collapsed; adding a trailing comma kept it open. The [multiline concatenation discussion](https://github.com/gleam-lang/gleam/issues/2478) shows why a broken parent should not indiscriminately break all children.
- **Take** the separation of parser facts and display decisions, independently fitting stages and compact calls. **Don't take** a trailing-comma signal Midnite cannot write, or comment relocation as the price of canonicalising punctuation.

### Elixir — a little author control, specified concretely

- [Mix task](https://github.com/elixir-lang/elixir/blob/v1.18.6/lib/mix/lib/mix/tasks/format.ex), [Code's formatting contract](https://github.com/elixir-lang/elixir/blob/v1.18.6/lib/elixir/lib/code.ex#L709-L1001), [operator rules](https://github.com/elixir-lang/elixir/blob/v1.18.6/lib/elixir/lib/code/formatter.ex#L17-L70), [Inspect.Algebra](https://github.com/elixir-lang/elixir/blob/v1.18.6/lib/elixir/lib/inspect/algebra.ex#L168-L243). `.formatter.exs` covers inputs, DSLs and plugins as well as options. Quoted forms with metadata and comments become a document; strict breaks move together, flexible ones reconsider. The default 98 is an aim. Breaks around **both** brackets kept my tiny list and call vertical; the partially split list collapsed. A last block argument can stay alongside the call head. The docs explicitly describe moving trailing comments and limits at operators.
- [Column alignment debate](https://github.com/elixir-lang/elixir/issues/6647). People like to scan a table of values; one longer name costs a change on every row. **Take** stable indentation, a well-defined deliberate-break signal if needed, and separation of migrations from formatting. **Leave** project evaluation, name-specific rules and changes to comment placement out.

### OCaml — adopt the checks before the options

- [FAQ](https://github.com/ocaml-ppx/ocamlformat/blob/0.29.0/doc/faq.mld), [formatting driver](https://github.com/ocaml-ppx/ocamlformat/blob/0.29.0/lib/Translation_unit.ml#L250-L374), [comment placement](https://github.com/ocaml-ppx/ocamlformat/blob/0.29.0/lib/Cmts.ml#L267-L304), [release testing](https://github.com/ocaml-ppx/ocamlformat/blob/0.29.0/HACKING.md). Source-aware, extended syntax, location tree, formatter boxes. It checks changed output by reparsing, comparing normalised standard ASTs, checking comments and iterating towards stability with a limit. Profiles, individual settings, local suppression and version pinning exist; the FAQ recommends versioned defaults over customisation.
- [Always breaking cases](https://github.com/ocaml-ppx/ocamlformat/issues/12) captures the tension between filling a margin and small diffs. **Take** the independent checks, corpus comparisons across releases and version discipline. Don't rely on repeated passes to make a rule converge. The formatter version can simply be the Midnite version.

### F# — build just the missing representation

- [Fantomas transformation](https://github.com/fsprojects/fantomas/blob/v7.0.3/docs/docs/contributors/Transforming.md), [trivia](https://github.com/fsprojects/fantomas/blob/v7.0.3/src/Fantomas.Core/Trivia.fs), [layout fallback](https://github.com/fsprojects/fantomas/blob/v7.0.3/src/Fantomas.Core/Context.fs#L595-L650), [settings](https://github.com/fsprojects/fantomas/blob/v7.0.3/docs/docs/end-users/Configuration.fsx). F# compiler syntax → a formatting tree called Oak → attached trivia → writer events. A short rendering can be attempted with a fallback; page width is not the only budget. `.editorconfig` can set per-construct widths or item counts. A later [indentation rationale](https://github.com/fsprojects/fantomas/blob/401a79d400563b26edb435ca94a22820ab0bbbfd/docs/docs/end-users/RuleOfMultitudes.md) favours multiples of a step over a column determined by a name. F# also has offside constraints Midnite doesn't have.
- [Bracket styles](https://github.com/fsprojects/fantomas/issues/1408) went from a rejected request to a documented alternative; [preserving blank lines](https://github.com/fsprojects/fantomas/issues/2198) exposes real disagreement over grouping. **Take** explicit homes for comments before printing and a limited set of good short/long shapes. Don't copy the whole language into a parallel tree or publish a matrix of thresholds without evidence.

### Go — one house style doesn't require a ruler

- [Effective Go](https://go.dev/doc/effective_go#formatting), [gofmt command](https://pkg.go.dev/cmd/gofmt), [Griessmer's talk](https://go.dev/talks/2015/gofmt-en.slide), [expression lists](https://go.dev/src/go/printer/nodes.go), [printer](https://go.dev/src/go/printer/printer.go). AST and positions guide token/whitespace output, comments are interspersed by position, and a tabwriter handles alignment. Tabs for indentation, spaces for alignment, no universal wrap column. `gofmt` itself normally writes stdout, with `-w`, `-l` and `-d` for different jobs. An existing break between list entries survived even where the whole list would have fit easily.
- The talk reports both the initial dislike of a common style and the later value of having one. It also calls out the cost of unattached comments, especially for transformations. **Take** the low social cost of a single default, not the need to hand-break a long call or align a table of neighbouring names. Do not conflate formatting and `-s`/`-r` transformations.

### Rust — local rules and deliberate evolution

- [Early design argument](https://github.com/rust-lang/rustfmt/blob/79acf688f6ac68105a16cfe65d50a9db9274e460/Design.md#operate-on-the-ast), [shapes](https://github.com/rust-lang/rustfmt/blob/79acf688f6ac68105a16cfe65d50a9db9274e460/src/shape.rs#L155-L210), [gap comments](https://github.com/rust-lang/rustfmt/blob/79acf688f6ac68105a16cfe65d50a9db9274e460/src/comment.rs#L154-L230), [configuration](https://github.com/rust-lang/rustfmt/blob/79acf688f6ac68105a16cfe65d50a9db9274e460/Configurations.md#use_small_heuristics). AST rewrites with available width, indent and offset, syntax-specific choices, source spans to fill gaps. A default 100-column page does not mean a 99-column call stays flat: the small-construct heuristics include separate call, chain and `if` budgets. Style edition and syntax edition can be distinguished.
- [Mixed match-arm layouts](https://github.com/rust-lang/rustfmt/issues/3995) show why individually good decisions can make a poor page. **Take** explicit review of style changes and test whole tables of branches. Resist invisible thresholds for every syntax node.

### Prettier — a document, not a specification for beauty

- [Wadler, §2](https://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf), [Prettier's overview](https://github.com/prettier/prettier/blob/3.6.2/docs/technical-details.md), [commands](https://github.com/prettier/prettier/blob/3.6.2/commands.md), [printer](https://github.com/prettier/prettier/blob/3.6.2/src/document/printer.js#L369-L439), [attachment](https://github.com/prettier/prettier/blob/3.6.2/src/main/comments/attach.js#L150-L236). `group` adds a flat alternative to a document. Breaks can flatten into a space or nothing. Nested groups reconsider when their parent breaks. Prettier tests fit with the upcoming commands, supports additional expanded forms, and handles line suffixes separately. Comments distinguish preceding, following and enclosing nodes. Syntax printers decide where alternatives exist; the engine cannot decide whether a three-line pipe is beautiful.
- [Option philosophy](https://github.com/prettier/prettier/blob/3.6.2/docs/option-philosophy.md), [rationale on reversibility](https://github.com/prettier/prettier/blob/3.6.2/docs/rationale.md#multi-line-objects), [method chain dispute](https://github.com/prettier/prettier/issues/7884). Users value not having to choose, but losing an intentional break can make a workflow harder to read. Existing options are sticky public API. **Take** the algebra and the question “what happens if I undo that edit?” Don't copy a whole plugin system, an 80-column default by inheritance, or an unbounded search for the best layout.

## What this evidence can and can't decide

It favours one formatter without style settings, explicit structural breaks, a secondary width budget, and much stronger fidelity than “all the comments appear somewhere”. It cannot tell us whether a two-space Midnite handler is legible, whether `send` and `(` should ever separate, or how much of a test should fit in a glance. Those are [questions for actual Midnite pages](visual-guide.md).
