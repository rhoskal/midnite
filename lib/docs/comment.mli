(** Presentation shared by the reference and editor documentation. *)

val markdown : ?example_language:string -> Frontend.Ast.doc -> string
(** Show deprecation advice before the body, stability and version after it.
    Introduce each example block in a tagged comment. [example_language] labels
    the examples for an editor, including those in untagged comments. An
    explicit label always wins. *)

val plain_text : Frontend.Ast.doc -> string
(** Preserve the author's fences and text, adding metadata without markup. *)
