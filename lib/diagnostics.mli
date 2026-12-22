(** Compiler diagnostics.

    Every phase of the compiler (lexing, parsing, type checking, code
    generation) reports problems as a [t]: a message attached to a source
    location, with any related locations that explain the problem and an
    optional hint about how to fix it.

    Phases raise [Error] internally and convert it to a [result] at their public
    entry points with [catch]. *)

type related = { location : Location.t; message : string }
(** Another place in the source that explains the problem, such as the signature
    that rules out a call. *)

type t = {
  location : Location.t;
  message : string;
  related : related list;
  hint : string option;
}
(** A single problem. [location] is where to report it. [related] is in
    explanation order, not necessarily source order. *)

exception Error of t
(** Raised by [fail]. Phases catch it at their entry points with [catch]. *)

val related : Location.t -> string -> related
(** [related location message] labels a related location. *)

val fail : ?related:related list -> ?hint:string -> Location.t -> string -> 'a
(** [fail ?related ?hint location message] aborts the current phase with a
    diagnostic. [related] defaults to the empty list. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [catch f] runs [f], turning a raised [Error] into [Error diagnostic]. *)

val map_messages : (string -> string) -> t -> t
(** Reword the message, related labels and hint without changing locations. *)

val render_with :
  ?label:string -> source:(string -> string option) -> t -> string
(** [render_with ?label ~source diagnostic] formats a diagnostic for the
    terminal. [label] defaults to ["error"]. [source filename] supplies the full
    text for each location. If unavailable, its position and message still
    appear. Each underline covers only the first line of the span and counts
    characters, like a column. A character that a terminal draws two columns
    wide still moves it. *)

val render : ?label:string -> source:string -> t -> string
(** Like {!render_with} when only the source of the primary file is available.
*)
