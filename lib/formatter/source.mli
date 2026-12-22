(** The concrete parts of a successful parse, in the order they were written. *)

open Frontend

type comment =
  | Plain of string
  | Docs of { align : bool; lines : string list }
      (** Documentation lines start at [##] when they can align with the
          declaration. Otherwise they include their original margins. *)

type note = { blank : bool; text : comment }
(** A standalone comment or a whole doc block. [blank] records an empty line
    above it. *)

type item = {
  token : Token.token;
  leading : note list;
  separated : bool;
  trailing : string option;
}
(** [separated] records a blank immediately before the token, after any notes.
    Trailing comments belong to the token on their own line. *)

type t = private {
  program : Ast.program;
  items : item array;
  newline : string;
  inserted_bar : bool;
}

val parse : filename:string -> string -> (t, Common.Diagnostics.t) result
(** Retain every token through EOF. Complete the optional first bar of each sum
    type, keeping comments before the first constructor before its bar. *)

val same_spelling : t -> t -> bool
(** Compare token bytes, order, comment gaps and roles, and documentation
    including protected margins. The second source must actually contain any
    required initial bars. *)
