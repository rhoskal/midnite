(** Local checks for partial arithmetic operators, after inference. *)

open Frontend

val check : Core.t -> values:Ast.decl list -> functions:Ast.decl list -> unit
(** Check initializers in dependency order, then functions with the facts
    established about those constants. A use must be safe at every numeric
    representation its type admits. Report an unverified operand without
    changing the inferred types, requirements or evidence. *)
