(** The Markdown and metadata of a doc comment. *)

open Common

val parse :
  on:[ `Module | `Declaration ] ->
  location:Location.t ->
  string Ast.located list ->
  Ast.doc
(** [parse ~on ~location lines] reads an attached doc comment. Modules and
    declarations can give their history; only declarations can give their
    stability. The first and last lines must already have text. A code block
    stands between lines of at least three backticks or tildes and closes with
    at least as many of the same mark. Only outside blocks can a line start a
    tag. A deprecation has a version and a message and cannot precede the name's
    introduction.

    Raises {!Diagnostics.Error} on an unclosed block, an applied type outside
    backticks, or a misplaced, unknown, repeated or invalid tag. *)

val text : Ast.doc -> string
(** The body as written, with line breaks but without the tags at the end. *)

val summary : Ast.doc -> string
(** The first paragraph of prose, on one line. Neither code blocks nor tags are
    part of a summary. *)
