(** Local checks for partial arithmetic operators, after inference. *)

open Frontend

type constant
(** A known sign of an exact number, keyed by its defining binding. *)

type facts
(** Facts established by the top-level initializers of one file. *)

val check :
  Core.t ->
  imports:constant list ->
  values:Ast.decl list ->
  functions:Ast.decl list ->
  facts
(** Check initializers in dependency order starting with the imported constants,
    then check functions with the resulting facts. A use must be safe at every
    numeric representation its type admits. Report an unverified operand without
    changing the inferred types, requirements or evidence. *)

val constant : facts -> Core.binding -> constant option
(** The sign a client can rely on if this binding is exposed. *)
