(** Structural equality compares like constructors field by field, using the
    equality of each field's type. A type argument need not itself be a field.
*)

open Frontend

type blocked = {
  head : string;
  constructor : string;
  field : int;  (** Zero-based field index in the constructor. *)
  missing : Types.need;
  lacking : Types.t;
}
(** A field of [constructor] prevents equality on [head]. With the given
    parameters, [lacking] cannot supply [missing]. *)

type 'a provider = private {
  instance : Evidence.instance;
  parameters : int list;
  branches : (string * 'a) list;
}
(** A structural provider, with its implicit parameters in calling order and one
    branch per constructor. The branch requests become field comparisons after
    inference. *)

type fields =
  | Same  (** No fields. *)
  | Check of Evidence.argument * fields  (** Stop at the first mismatch. *)
  | Tail of Evidence.argument  (** Delegate the answer to this comparison. *)
  | Recur  (** Same provider with the same evidence on the last field. *)

type t = fields provider
(** A resolved structural equality implementation. *)

val derive :
  scheme:(string -> Types.t) ->
  evidence:Evidence.pending ->
  Evidence.instances ->
  Ast.type_decl list ->
  Evidence.use provider list * blocked list
(** [derive ~scheme ~evidence instances declarations] infers the least
    prerequisites for structural equality on a file's mutually recursive
    declarations. [scheme] gives each constructor's type. [instances] already
    contains the imported and explicit rules, none of which are re-derived.
    Returns the available implementations in declaration order, and failures
    before their users. *)

val check :
  scheme:(string -> Types.t) ->
  evidence:Evidence.pending ->
  Evidence.instances ->
  Ast.type_decl ->
  Evidence.instance ->
  arguments:Types.t list ->
  (Evidence.use provider, blocked) result
(** Check a requested structural implementation on its rigid [arguments], after
    all rules are available. The written prerequisites are fixed, even at
    recursive uses. *)

val resolve : Evidence.t -> Evidence.use provider -> t
(** Fill each branch from the same evidence as a written comparison. *)
