(** Structural equality compares like constructors field by field, using the
    equality of each field's type. A type argument need not itself be a field.
*)

open Frontend

type blocked = {
  head : string;
  constructor : string;
  missing : Types.need;
  lacking : Types.t;
}
(** A field of [constructor] prevents equality on [head]. Even if all the
    parameters meet every constraint, [lacking] cannot supply [missing]. *)

val derive :
  scheme:(string -> Types.t) ->
  Evidence.instances ->
  Ast.type_decl list ->
  Evidence.instance list * blocked list
(** [derive ~scheme instances declarations] infers the least prerequisites for
    structural equality on a file's mutually recursive declarations. [scheme]
    gives each constructor's type. [instances] already contains the imported and
    explicit rules, none of which are re-derived. Returns the available
    implementations in declaration order, and failures before their users. *)
