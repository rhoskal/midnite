(** The Markdown and metadata of a doc comment. *)

open Common

val parse : location:Location.t -> string Ast.located list -> Ast.doc
(** [parse ~location lines] reads the lines of an attached doc comment. The
    first and last lines must already have text. A code block stands between
    lines of at least three backticks or tildes and closes with at least as many
    of the same mark. Only outside blocks can a line start a tag.

    Raises {!Diagnostics.Error} on an unclosed block, an applied type outside
    backticks, or a misplaced, unknown, repeated or invalid tag. *)

val in_module : module_doc:Ast.doc option -> Ast.doc -> Ast.doc
(** A declaration without its own stability uses the module's. The version
    belongs only to the name that was introduced in it. *)

val text : Ast.doc -> string
(** The body as written, with line breaks but without the tags at the end. *)

val summary : Ast.doc -> string
(** The first paragraph of prose, on one line. Neither code blocks nor tags are
    part of a summary. *)
