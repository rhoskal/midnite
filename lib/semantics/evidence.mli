(** Resolving a constraint to an implementation. Each type constructor has at
    most one implementation of a given constraint. Looking up an implementation
    can only ask about immediate type arguments, so resolution terminates even
    for a recursive type. *)

open Common

type instance = {
  head : string;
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
(** The implementations available in one file, indexed by type constructor. *)

val empty : inspectable:Types.need -> instances
(** Start a file with its spelling of the standard [Debug.Inspectable]. *)

val inspectable : instances -> Types.need
(** The standard constraint, not a same-named user constraint. *)

val add : instances -> instance -> instances
(** Register an imported, explicit or automatic implementation. *)

val find : instances -> Types.need -> string -> instance option
(** The implementation for a constraint and type constructor, if declared. *)

val requirements :
  has_equality:(string -> bool) -> instances -> Types.requirements
(** The requirements used both in ordinary unification and at comparisons. *)

(** How to display an indivisible value. A closure is never called. *)
type literal = Integer | Real | Text | Character | Boolean | Closure

type argument =
  | Primitive  (** The built-in ordering of numbers, characters and strings. *)
  | Inspect of literal  (** Display a value of a built-in type. *)
  | Elements of argument  (** Display a list with this element printer. *)
  | Bound of int
      (** A parameter of an enclosing function or a local binding. *)
  | Let of (int * argument) list * argument
      (** Shared prerequisites, in dependency order, and the resulting argument.
      *)
  | Provided of {
      from_module : string option;
      provider : string;
      arguments : argument list;
    }  (** A named implementation, with evidence for its own constraints. *)

type t = {
  parameters : (Location.t * int list) list;
  arguments : (Location.t * argument list) list;
}
(** Implicit parameters by the location of the function name at its definition,
    and implicit arguments by the location of each use or relational operator.
    In [implement ... = f], the location of [f] has both: the parameters of the
    implementation and the arguments to pass to [f]. Structural equality needs
    no argument on the JavaScript backend. *)

type pending
(** Evidence to resolve once inference has settled the types in a file. *)

val create : unit -> pending
(** Start a file. *)

val bind : pending -> Location.t -> (Types.t * Types.need) list -> unit
(** Bind evidence for the variables generalized by this function. *)

type request =
  | Use of (Types.t * Types.need) list
  | Recursive of Location.t
  | Ordering of Types.t
      (** Instantiation of a function, a call within an unfinished group, or a
          relational operator. An unfinished function's needs are not yet known.
      *)

val ask :
  pending ->
  enclosing:Location.t list ->
  inside:string list ->
  Location.t ->
  request ->
  unit
(** Remember a use, the function scopes in which it can find evidence, and the
    names of the enclosing declarations, innermost first. *)

val resolve : pending -> instances -> mention:(string -> string -> unit) -> t
(** Supply all implicit arguments. [mention owner provider] records the same
    initialization dependency as an explicit use of [provider] by [owner]. *)
