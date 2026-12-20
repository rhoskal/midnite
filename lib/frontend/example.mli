(** The examples in a doc comment.

    An example is a line of Midnite that says something true about what its doc
    comment documents: an expression of type [Bool] that is [True]. The examples
    of a doc comment are in the code blocks that say nothing about what they
    hold, one to a line. A line that starts with a blank goes on with the
    example above it. Empty lines are ignored except inside multiline strings. A
    block that says what it holds, as [```midnite] does, has no examples.

    The lines of a block are read without the indentation of the line that opens
    it, as Markdown reads them. *)

open Common

type t = {
  lines : string Ast.located list;
      (** Its lines as they are written: the one it starts on, and each that
          goes on with it. Each has the location of its text in the file. *)
  location : Location.t;  (** From its first character to its last. *)
}
(** An example. *)

val of_doc : Ast.doc -> (t list, Diagnostics.t) result
(** [of_doc doc] is the examples of a doc comment, in the order they are
    written. An error is a line that would go on with an example where its block
    has none above it. *)

val text : t -> string
(** [text example] is an example on one line: its lines without the blanks
    around them, with a space between each two. *)

val parse : t -> (Ast.expr, Diagnostics.t) result
(** [parse example] reads an example as one expression. Every location in it,
    and the one of an error, is a place in the file that the doc comment is in,
    so a mistake in an example is reported where it is written. *)
