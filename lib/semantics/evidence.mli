(** Resolving a constraint to a pure function. Each type constructor has at most
    one implementation of a given constraint. Looking up an implementation can
    only ask about immediate type arguments, so resolution terminates even for a
    recursive type. *)

open Common

type instance = {
  head : string;
  declared_at : Location.t;
      (** The target type in the [implement] declaration. *)
  need : Types.need;
  parameters : Types.need list list;
  provider : string;
  from_module : string option;
}
(** [implement Show for Box<a> where a : Show = show_box] has head [Box], need
    [Show] and one parameter needing [Show]. [provider] names the binding of the
    implementation, not the function used to define it. [from_module] is [None]
    for the current file. *)

val rename : (string -> string) -> instance -> instance
(** Change the names of the type and constraints when crossing a module
    boundary. *)

val head : Types.t -> string * Types.t list
(** The name and arguments of a resolved named or primitive type, used as the
    implementation key both at a declaration and at a use. *)

type instances
(** All declared and derived implementations available to a file. *)

val empty : instances
val add : instances -> instance -> instances

val find : instances -> Types.need -> string -> instance option
(** The implementation for a constraint and type constructor, if declared. *)

val requirements : instances -> Types.requirements
(** The requirements used both in ordinary unification and at comparisons. *)

val runtime : ('a * Types.need) list -> ('a * Types.need) list
(** In calling order. [Comparable] supplies the order followed by equality. *)

type primitive = Integer | Real | Character | Text | Boolean | Byte_sequence

type argument =
  | Primitive  (** The built-in ordering of numbers, characters and strings. *)
  | Equal of primitive  (** Value equality at a built-in type. *)
  | Elements of argument  (** List equality using this element comparison. *)
  | Bound of int
      (** A parameter of an enclosing function or a local binding. *)
  | Let of (int * argument) list * argument
      (** Shared prerequisites, in dependency order, and the resulting argument.
      *)
  | Provided of {
      from_module : string option;
      provider : string;
      arguments : argument list;
    }  (** A declared implementation, with evidence for its own constraints. *)

type t
(** Evidence selected after inference. *)

type use
(** One use within a check, independent of its diagnostic location. *)

val none : use
(** A use known not to require evidence, such as a handler head. *)

val arguments : t -> use -> argument list
(** The implicit arguments supplied at this use. *)

type pending
(** Evidence to resolve once inference has settled the types in a file. *)

val create : unit -> pending
(** Start a file. *)

type scope

val scope : unit -> scope
(** Start a function or implementation. A recursive use can refer to this scope
    before we know the function's constraints. *)

val bind : pending -> scope -> (Types.t * Types.need) list -> int list
(** Bind the generalized constraints and return the implicit parameters in
    order. *)

type request =
  | Use of (Types.t * Types.need) list
  | Recursive of {
      definition : scope;
      annotate : Types.t -> (Location.t * string) option;
    }
      (** The needs of a function in an unfinished group are not yet known. If
          the caller cannot supply one, [annotate] locates the argument whose
          type would settle the variable. *)
  | Comparison of Types.t * Types.need

val ask :
  pending ->
  enclosing:scope list ->
  inside:string list ->
  Location.t ->
  request ->
  use
(** Remember a use, the scopes in which it can find evidence, and the names of
    the enclosing declarations, innermost first. Keep the result at the use
    until {!resolve}. *)

val resolve : pending -> instances -> mention:(string -> string -> unit) -> t
(** Supply all implicit arguments. [mention owner provider] records the same
    initialization dependency as an explicit use of [provider] by [owner]. *)
