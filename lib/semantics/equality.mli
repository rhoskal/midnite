(** The structural [Eq] implementations of a file. Each constructor compares
    just its own fields, using their selected implementations, not their
    storage. Recursive references are ordinary calls to implementations. *)

open Frontend

type branch = { tag : string; parts : Evidence.argument list }

type t = {
  instance : Evidence.instance;
  parameters : int list;
  branches : branch list;
}

type pending

val declare :
  scheme:(string -> Types.t) ->
  Evidence.instances ->
  Ast.type_decl list ->
  Evidence.instances * pending
(** Add the eligible structural types to the available instances. [scheme] gives
    a constructor's fields and result with shared type parameters. *)

val bindings : pending -> string list
(** The generated providers, for ordering top-level initializers. *)

val resolve : pending -> mention:(string -> string -> unit) -> t list
(** Resolve the fields after all the instances have been declared. *)
