(** Declarations in one source file. No imports are loaded and no types are
    required. *)

open Common
open Frontend

type kind =
  | Module
  | Type
  | Constructor
  | Field
  | Effect
  | Constraint
  | Operation
  | Implementation
  | Function
  | Value

type symbol = {
  name : string Ast.located;  (** The name alone, including any dots or [?]. *)
  kind : kind;
  location : Location.t;  (** The entire declaration. *)
  children : symbol list;
}

val of_program : Ast.program -> symbol list
(** In source order. Types contain their constructors and named fields, groups
    their members and top-level definitions their local helper functions. *)

val parse : filename:string -> string -> symbol list option
(** [None] if the source doesn't parse. *)
