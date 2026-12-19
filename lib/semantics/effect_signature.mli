(** Writing a projected invocation contract as [uses] and [fits]. *)

open Requirements

val describe :
  fresh:(rest:bool -> group) ->
  inputs:variable list ->
  outputs:variable list ->
  parameters:(variable * group) list ->
  limits:(group * group list) list ->
  (variable * bounds) list ->
  (variable * group list) list * (group * group list) list
(** Return the [uses] of each inferred arrow and all the [fits] bounds of the
    signature. An invariant occurrence belongs to both [inputs] and [outputs].
    [parameters] and [limits] give the variables and bounds that the author
    already wrote. [fresh] supplies a new parameter, with [rest] set for what
    still needs to be passed on after some groups are covered. *)
