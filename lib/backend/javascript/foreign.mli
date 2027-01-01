(** Inline implementations of the standard library's foreign functions. A
    reference as a value wraps the same call in a function. *)

val implemented : string list
(** The foreign functions implemented here, by module and name, as in
    [Float.round]. *)

val call :
  Runtime.t * Common.Location.t ->
  Semantics.Core.binding ->
  Js.expr list ->
  Js.expr
(** Compile a call to a foreign binding at this site. Arguments include the
    caller's handlers when the binding requires them. *)
