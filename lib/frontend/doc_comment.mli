(** What a doc comment holds.

    The text of a doc comment is Markdown, and the compiler reads little of it:
    where its summary ends, and where its code blocks are. A code block stands
    between two lines of three backticks, or of three [~], at any indentation.
    The first of the two can be longer and can say what the block holds, as in
    [```midnite], and the second is at least as long as the first and says
    nothing. Everything outside the code blocks is prose. *)

open Common

(** A stretch of a doc comment. *)
type part =
  | Prose of string Ast.located list
      (** Lines of text, of which at least one is there. *)
  | Code of {
      fence : string Ast.located;  (** The line that opens the block. *)
      info : string;
          (** What that line says after its backticks, such as ["midnite"], and
              [""] where it says nothing. *)
      lines : string Ast.located list;
          (** The lines between the two fences, as they are written. *)
      closed : bool;
          (** Whether a line closes the block before the doc comment ends. *)
    }  (** A code block. *)

val parts : Ast.doc -> part list
(** [parts doc] is the prose and the code blocks of a doc comment, in order.
    Every line of the comment is in one of them, but the lines that open and
    close a block. *)

val text : Ast.doc -> string
(** [text doc] is the Markdown of a doc comment: its lines, with a line break
    between each two. *)

val summary : Ast.doc -> string
(** [summary doc] is the first paragraph of a doc comment on one line: its lines
    up to the first empty one, with a space between each two. *)

val tag : string Ast.located -> (string * Location.t) option
(** [tag line] is the tag that a line of prose starts with, such as ["@since"],
    and where it is: an [@] and a name that starts with a lowercase letter. A
    doc comment has no tags, and such a line is kept free for them. *)

val bare_type : string Ast.located list -> string Ast.located option
(** [bare_type lines] is the first type with its arguments that the [lines] of
    prose hold outside a code span, as it is written, such as ["List<a>"], and
    where it is. Markdown takes the [<a>] of one for HTML, so the type has to be
    code. A code span stands between two runs of as many backticks, which can be
    on different lines; a type is a capitalised name, with its module where it
    has one, and directly after it a [<] and what a type starts with. *)
