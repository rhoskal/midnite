(** The structural [Eq] implementations of a file. Check the tags first. For
    matching constructors, follow the branch for that tag, consuming fields in
    declaration order with their selected comparisons. *)

open Frontend

type fields =
  | Same  (** No fields. *)
  | Check of Evidence.argument * fields
      (** Stop on a mismatch; otherwise continue with the next field. *)
  | Tail of Evidence.argument
      (** Return the last comparison without keeping a caller. The next
          implementation may come from a type parameter or another file. *)
  | Recur  (** Repeat this comparison with the same evidence. *)

type branch = { tag : string; fields : fields }

type t = {
  instance : Evidence.instance;
  parameters : int list;
  branches : branch list;
}

val iter_evidence : (Evidence.argument -> unit) -> t -> unit
(** Visit each field's evidence, except for [Recur] which needs none. *)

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
