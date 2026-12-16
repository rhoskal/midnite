(** A reference written as HTML.

    Each page is a whole document with its own small style sheet, so the files
    can be opened as they are, and none of them needs another. The Markdown of a
    doc comment is read as CommonMark defines it. HTML that is written in a doc
    comment is left out, since a reference can be of code that its reader did
    not write.

    A piece of code between backticks that is exactly a name of the reference
    becomes a link to it: see {!Reference.target}. *)

val page : title:string -> Reference.page list -> Reference.page -> string
(** [page ~title pages page] is the page of a module of the reference [pages]:
    its name, its doc comment, a list of what it exposes with the summary of
    each, and then each declaration with its doc comment below it. [title] is
    what the index is called, for the link that leads back to it. *)

val index : title:string -> Reference.page list -> string
(** [index ~title pages] is the list of the modules under the heading [title],
    each a link to its page with the summary of its doc comment. *)

val files : title:string -> Reference.page list -> (string * string) list
(** [files ~title pages] is every file of the reference, by its name and with
    its text: the index first, and then a page for each module. *)
