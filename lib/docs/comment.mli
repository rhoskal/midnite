(** Presentation shared by the reference and editor documentation. *)

val markdown : ?example_language:string -> Frontend.Ast.doc -> string
(** Introduce each example block in a tagged comment and show its metadata after
    the body. [example_language] labels the examples for an editor, including
    those in untagged comments. An explicit label always wins. *)

val plain_text : Frontend.Ast.doc -> string
(** Preserve the author's fences and text, adding metadata without markup. *)
