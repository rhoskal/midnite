(** Source identities for checking refactorings. Modules are identified by their
    headers, declarations by their tokens, never by their spelling. *)

open Common
open Semantics

type site = {
  at : Location.t;
  name : string;
  definition : Location.t;
  shorthand : Location.t option;
      (** A second binding at the same token: the label of a field or argument.
      *)
}

type permission =
  | Editable
  | Fixed
  | Package_api
      (** Project-local refactoring can't check callers of a package API. *)

type declaration = {
  clients : Module_id.t option;
      (** A change must also be checked in clients of this module. *)
  permission : permission;
}

type t

val collect :
  physical:(Location.t -> Location.t) -> Type_checker.checked list -> t
(** Include the declarations themselves and distinguish an import alias from the
    module it refers to. [physical] maps library spans to real files. *)

val find : t -> path:string -> offset:int -> site option
val declaration : t -> Location.t -> declaration option

val mentions : t -> Location.t -> site list
(** All uses and the definition, in file and source order. *)

val preserved : t -> t -> definition:Location.t -> name:string -> bool
(** After a rename, every use, edited or not, must still refer to its original
    declaration. A shorthand may have become an explicit assignment. *)
