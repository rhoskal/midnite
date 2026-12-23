(** Resolved bindings and calls of a checked file. The original syntax still
    gives the structure of the program. Look up a source node once when lowering
    it; keep the binding, not a name or a source span, afterwards. *)

open Common
open Frontend

type id = private { owner : string option; index : int }
(** A binding within a program. Imports, including aliases, keep the defining
    module's identity. The index is local to that file, not a source offset. *)

type kind =
  | Value  (** Including a parameter or a function held in a value. *)
  | Function
  | Foreign of int  (** Arity before adding handlers. *)
  | Operation of { group : string; slot : int }
      (** Full group name and position in the declaring group. *)

type suspension = Immediate | May_suspend

type invocation = private { handlers : bool; suspension : suspension }
(** Whether to supply the caller's handlers and whether the caller can have to
    wait. Neither says that a call cannot fail, or anything about the cost of
    evaluating the callee and arguments. *)

type binding = private {
  id : id;
  name : string;
  location : Location.t;
  kind : kind;
  invocation : invocation;
  parameters : int list;  (** Implicit evidence parameters. *)
}

type reference = private {
  binding : binding;
  evidence : Evidence.argument list;
}
(** A use can select fresh evidence even when referring to the enclosing
    function. *)

type target = Named of reference | Constructor | Computed
type t

val binding : t -> string Ast.located -> binding
(** A declaration, parameter or pattern variable by its original name token. *)

val reference : t -> Ast.expr -> reference
(** A [Var] or [QualifiedVar], including the operation named by a handler. *)

val callee : t -> Ast.expr -> target * invocation
(** Pass the callee, not the entire call. A call through a computed value or a
    parameter is conservative. For a named [fun], use the contract of the
    definition, never just the requirements of one instantiation. *)

(** {1 During checking} *)

(** An import already has a checked definition. For names within this file,
    recursion and forward references can precede the final definition. *)
type source = Local of string Ast.located | Imported of binding

type pending

val create : unit -> pending
(** Start recording a file or an individual documentation example. *)

val define : pending -> string Ast.located -> kind -> unit
(** Record a binding once, not the temporary assumptions made for recursion. *)

val refer : pending -> Ast.expr -> source -> unit
(** Keep the resolution from the checker's lexical environment. *)

val finish :
  owner:string option ->
  pure:string Ast.located list ->
  evidence:Evidence.t ->
  pending list ->
  t
(** Resolve uses after the requirements of captured values and all evidence have
    settled. The examples of one module form one synthetic file. *)
