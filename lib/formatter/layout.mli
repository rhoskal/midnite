(** Lay out the written parts of a successful parse, using the tree to decide
    their roles. *)

val print : Source.t -> string
(** Consume the concrete source in order and render one whole file. *)
