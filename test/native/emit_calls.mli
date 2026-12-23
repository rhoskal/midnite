(** The straight-line subset used by the native callback experiments. *)

val emit : Semantics.Ordered.definition -> unit
(** Write a C entry, local functions and their resumption points. The drivers in
    this directory provide the storage and the responses to callbacks. *)
