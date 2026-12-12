(** Source locations.

    Every token and AST node carries a location so that diagnostics can point at
    the exact piece of source they are about.

    Locations track both:
    - raw byte offsets ([span]) for precise slicing of the source buffer
    - human-readable positions ([position]) for user-facing messages *)

type span = { start : int; stop : int }
(** Raw byte offsets in the source buffer.

    [start] is inclusive and [stop] is exclusive. *)

type position = { line : int; column : int }
(** Human-readable source position.

    Both [line] and [column] are 1-based. A column is a character, not a byte:
    text that is not ASCII, which a string or a comment can hold, moves what
    follows it by one column for each character. *)

type t = { filename : string; span : span; position : position }
(** Full source location for a syntactic element.

    Includes:
    - [filename]: the source file
    - [span]: byte offsets within the source
    - [position]: starting line/column for display *)

val merge : t -> t -> t
(** [merge first last] is the location that starts where [first] starts and ends
    where [last] ends. *)

val to_string : t -> string
(** [to_string location] formats a location as [file:line:column]. *)
