(** A measured layout. A group fits on one line or gives its nested groups
    independent decisions at their new positions. *)

type t

val width : int
(** Target in source characters, including indentation. *)

val flat_width : t -> int
(** Width without breaks, saturated at [width + 1] for overflow or a forced
    break. *)

val empty : t

val text : string -> t
(** A token or comment. Interior lines, if any, are verbatim. *)

val block : align:bool -> string list -> t
(** Whole lines split at LF, followed by a required break. With [align], indent
    each line at the current nesting; otherwise keep its own margin. *)

val trailing : string -> t
(** A suffix with its own line ending. Its length never forces a break in the
    code that precedes it. *)

val space : t

val lines : int -> t
(** Require at least this many line breaks before the next text. *)

val ( ^^ ) : t -> t -> t
val nest : int -> t -> t
val group : t -> t

val choose : flat:t -> broken:t -> t
(** Decide with the surrounding group. Outside a group, use [broken]. *)

val at_margin : int -> fits:t -> otherwise:t -> t
(** Choose between layouts with the same flat spelling and first break, based on
    the space needed on a fresh line at the current indentation. *)

val render : newline:string -> t -> string
(** Lay out a whole file, terminating nonempty output with [newline]. *)
