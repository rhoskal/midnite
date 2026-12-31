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
(** The declared and derived implementations in scope, indexed by type. *)

val empty : instances
(** No implementations besides the built-ins. *)

val add : instances -> instance -> instances
(** Add an implementation after checking uniqueness. *)

val find : instances -> Types.need -> string -> instance option
(** The implementation for a constraint and type constructor, if present. *)

val inputs : instance -> 'a list -> ('a * Types.need) list
(** Apply the prerequisites to the actual arguments of the type, in order. *)

val requirements : instances -> Types.requirements
(** The rules used in unification, comparisons and structural derivation. *)

type primitive =
  | Integer
  | Fraction
  | Real
  | Character
  | Text
  | Boolean
  | Byte_sequence
      (** The primitive types with a built-in equality operation. *)

type argument =
  | Primitive
      (** The shared ordering of integers, floats, characters and strings. *)
  | Rational_order  (** Exact comparison of ratios, not of their components. *)
  | Equal of primitive  (** Equality at a known primitive type. *)
  | Elements of argument  (** List equality given the element equality. *)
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

val runtime : ('a * Types.need) list -> ('a * Types.need) list
(** Expand each promised constraint to the operations a caller must supply, in
    argument order. Used at both definitions and calls. *)

val bind : pending -> scope -> (Types.t * Types.need) list -> int list
(** Bind the generalized constraints and return the implicit parameters in
    {!runtime} order. *)

type request =
  | Use of (Types.t * Types.need) list
  | Recursive of scope
  | Comparison of Types.t * Types.need
      (** Instantiation of a function, a call within an unfinished group, or a
          comparison operator. An unfinished function's needs are not yet known.
      *)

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
