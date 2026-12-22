(** Compiler diagnostics.

    Every phase of the compiler (lexing, parsing, type checking, code
    generation) reports problems as a [t]: a message attached to a source
    location, with an optional hint about how to fix it.

    Phases raise [Error] internally and convert it to a [result] at their public
    entry points with [catch]. *)

type t = { location : Location.t; message : string; hint : string option }
(** A single problem found in the source. *)

exception Error of t
(** Raised by [fail]. Phases catch it at their entry points with [catch]. *)

val fail : ?hint:string -> Location.t -> string -> 'a
(** [fail ?hint location message] aborts the current phase with a diagnostic. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [catch f] runs [f], turning a raised [Error] into [Error diagnostic]. *)

val render : ?label:string -> source:string -> t -> string
(** [render ~source diagnostic] formats a diagnostic for the terminal: the
    location, [label] (default ["error"]) and message, the offending source line
    with the relevant part underlined, and the hint if there is one. The
    underline is placed and measured in characters, as a column is, so it stays
    under its text when the line holds text that is not ASCII. A character that
    a terminal draws two columns wide still moves it.

    [source] must be the full text of the file the diagnostic points into. *)
