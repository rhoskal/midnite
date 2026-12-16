(** A reference written as Markdown.

    A doc comment is Markdown already, so a page is the text of the doc comments
    as it was written, under the declarations that they document. *)

val page : Reference.page -> string
(** [page page] is the page of a module: its name, its doc comment, a list of
    what it exposes with the summary of each, and then each declaration with its
    doc comment below it. *)

val index : title:string -> Reference.page list -> string
(** [index ~title pages] is the list of the modules under the heading [title],
    each a link to its page with the summary of its doc comment. *)

val files : title:string -> Reference.page list -> (string * string) list
(** [files ~title pages] is every file of the reference, by its name and with
    its text: the index first, and then a page for each module. *)
