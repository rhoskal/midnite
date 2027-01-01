(** Presentation shared by the reference and editor documentation. *)

type t
(** A source comment, a summary of the stability of public declarations, or
    both. Counts are derived, never tags in the source. *)

val of_doc : Frontend.Ast.doc option -> t option
(** A declaration's own comment. *)

val of_page : Reference.page -> t option
(** The module comment and counts for the entries on the page. Omit counts when
    none of the entries specifies stability. *)

val of_module : Semantics.Type_checker.checked -> t option
(** Like {!of_page} for the editor, without building a reference page. *)

val source : t -> Frontend.Ast.doc option
(** The original comment, if any, including its tags and source locations. *)

val markdown : ?example_language:string -> t -> string
(** Show deprecation advice before the body, stability and version after it.
    Introduce each example block in a tagged comment. [example_language] labels
    the examples for an editor, including those in untagged comments. An
    explicit label always wins. *)

val plain_text : t -> string
(** Preserve the author's fences and text, adding metadata without markup. *)
