(** The importable surface of a local package. Inputs are checked declarations
    under their defining names, not syntax, documentation or runtime layouts. *)

open Common

type signature = {
  name : string;
  at : Location.t;
  scheme : Effects.scheme;
  labels : (int * string) list;
      (** Positions and names of named arguments or constructor fields. *)
}

type declaration =
  | Value of signature
  | Data of {
      name : string;
      arity : int;
      equality : bool;
      constructors : signature list option;
          (** [None] for an opaque type, even if its representation is known. *)
    }
  | Effect of string * string list
  | Constraint of string * string
  | Implementation of Evidence.instance

val check :
  package:string ->
  module_name:string ->
  internal:(string -> string option) ->
  declaration list ->
  unit
(** Reject a public signature mentioning an internal module. [internal] maps the
    defining module key to its declared name if internal. Raises
    [Diagnostics.Error] at the declaration, including for inferred signatures.
*)

type t
(** A checked snapshot for comparing two local trees with the same compiler. No
    source locations, variable identities or implementation bodies remain. *)

val package :
  id:Package_id.t ->
  covariant:(string -> int -> bool) ->
  representation:(string -> Types.t list) ->
  dependency:(string -> declaration list option) ->
  (string * declaration list) list ->
  t
(** Freeze the checked exports of each module. [covariant] is the same
    invocation variance rule used by the checker, under program-wide names.
    [representation] gives the constructor types of a non-standard type, for
    local equality review only. Reports never display private representations.
    [dependency] supplies the checked exports of a dependency module, or [None]
    for standard and root modules. Follow references through public signatures,
    without adding these modules to the package's own exports. *)

val id : t -> Package_id.t
(** The package this contract describes. Not proof of origin. *)

val name : t -> string
(** The full package name, including its authority when assigned. *)

val modules : t -> string list
(** Every exposed module, including one with no importable values. *)

type impact = Breaking | Review | Addition
type change = { impact : impact; message : string }

val changes : previous:t -> current:t -> (change list, string) result
(** Compare snapshots of the same package, including its authority. [Breaking]
    identifies a source incompatibility, [Review] a changed contract without a
    compatibility judgement. A change elsewhere in a module supplying a public
    type, effect or constraint can require [Review] without breaking the
    package's own API. An empty list is not a promise about behaviour or version
    selection. *)
