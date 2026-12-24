(** Checked examples shared by the layout tests and native drivers. *)

val definition :
  path:string -> source:string -> string -> Semantics.Ordered.definition
(** Lower a named top-level function. *)

type chain = Last | Sum | Rolling | Taper | Holes

val chain : chain -> int -> Semantics.Ordered.definition
(** Generate a chain of [n] calls, returning the last answer, summing all of
    them or using the last two. [Taper] follows the sum with another [n] calls.
    [Holes] keeps the even answers from [2 * n] calls while consuming the odd
    ones in [n] more calls. *)
