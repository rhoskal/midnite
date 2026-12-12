(** Types as inference sees them.

    While a declaration is being checked, the type of an expression can be
    partly unknown. An unknown part is a {e variable}, and inference solves
    variables by {!unify}ing the types that have to be the same: the type of an
    argument with the type of the parameter it is passed to, the two branches of
    an [if], and so on. Solving a variable changes every type that mentions it.

    A [fun] is generic in the variables that are still unsolved when its
    definition has been checked: {!generalize} turns them into quantified
    variables, and {!instantiate} gives each use of the function fresh variables
    in their place. Whether a variable belongs to the declaration being
    generalized is tracked with levels. A declaration that can be generic is
    checked one level deeper than its surroundings, a variable carries the level
    of the outermost declaration that can see it, and the variables above the
    surrounding level are the ones nothing outside can reach.

    Nothing here knows about syntax or wording; {!Type_checker} walks the
    program and reports what goes wrong. *)

type t =
  | Int
  | Float
  | Named of string * t list
      (** A type that a [type] declaration introduces, with the types it is
          applied to: [Shape], [Option(Int)]. [Bool] is one of these. Two of
          them are the same when they have the same name and the same arguments;
          what the declaration says is {!Type_checker}'s business. *)
  | Function of t list * t
      (** The parameter types, then the result type. Nothing is curried, so two
          function types only match when they take the same number of
          parameters. *)
  | Variable of variable ref

(** What is known about a type variable. *)
and variable =
  | Unsolved of int
      (** Nothing yet. The number is its level: the depth of the outermost
          declaration that can see it. *)
  | Solved of t  (** Inference found what the variable stands for. *)
  | Rigid of string * int
      (** A type variable written in the signature of a [fun] that is still
          being checked, by name, with the level of that [fun]. It stands for
          any type, so it matches nothing but itself. *)
  | Quantified of string option
      (** A variable of a finished generic function, with its name if it was
          written in the signature. It is never unified: every use of the
          function replaces it with a fresh variable. *)

val bool : t
(** The type of [True] and [False]: [Named ("Bool", [])]. *)

val fresh : level:int -> t
(** [fresh ~level] is a new unsolved variable. *)

val quantified : string -> t
(** [quantified name] is a new quantified variable called [name]: a parameter of
    a declared type, as it appears in the types of its constructors. *)

val rigid : level:int -> string -> t
(** [rigid ~level name] is a new rigid variable called [name]. *)

val resolve : t -> t
(** [resolve ty] is [ty] as far as it is known: a solved variable is replaced by
    what it stands for. Only the outermost constructor is looked at, so the
    parameters and the result of a function type, and the arguments of a named
    type, may still be solved variables. *)

(** Why two types cannot be the same. *)
type failure =
  | Mismatch  (** They differ. *)
  | Infinite of t * t
      (** They could only be the same if the variable, given first, stood for
          the type given second, which contains that variable. *)

val unify : t -> t -> (unit, failure) result
(** [unify expected actual] makes the two types the same by solving the unsolved
    variables in them. When that cannot be done, every variable is left as it
    was before the call, so both types can still be shown as they were. *)

val generalize : level:int -> t -> unit
(** [generalize ~level ty] turns every unsolved or rigid variable of [ty] that
    lives deeper than [level] into a quantified one. [level] is the level of the
    surroundings of the declaration whose type [ty] is. *)

val instantiate : level:int -> t -> t
(** [instantiate ~level ty] is [ty] with each quantified variable replaced by a
    fresh variable at [level]. A type without quantified variables comes back
    unchanged. *)

val unsolved : t -> t list
(** [unsolved ty] is the unsolved variables of [ty], in the order they first
    appear. *)

val printer : t list -> t -> string
(** [printer types] writes a type as it appears in source, such as
    ["(a) -> Int"]. A variable that was written in a signature keeps its name.
    The others are called [a], [b] and so on, in the order they first appear in
    [types], and one variable gets one name in everything the printer writes. *)
