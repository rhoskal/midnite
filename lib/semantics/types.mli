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

    A variable can carry a {e need}: what the function it belongs to does with
    values of that type, and so what a type must be able to do to stand in for
    it. The language reference calls a need a constraint, which is a keyword of
    OCaml. A need travels with its variable. {!generalize} keeps it,
    {!instantiate} hands it to the fresh variable, and {!unify} only solves a
    variable as a type that meets its need.

    Nothing here knows about syntax or wording; {!Type_checker} walks the
    program and reports what goes wrong. *)

(** What can be asked of a type that is not known. *)
type need =
  | Eq
      (** Two of its values can be tested for being equal. Every type has this
          except a function type and a type that holds a function. *)
  | Comparable
      (** Its values have an order. [Int], [Float], [Char] and [String] have
          one, and nothing else does: not a [Bool], and not a list. A type with
          an order has [Eq] as well. *)

type row = { id : Requirements.variable; level : int }
(** A requirement to be inferred. Like an ordinary variable it lives at the
    level of the declaration it belongs to. *)

type invocation =
  | Uses of Requirements.group list * Common.Location.t option
      (** A written allowance, or a known requirement such as that of an
          operation. Keep the promise's location for a diagnostic. *)
  | Row of row
      (** What calling this function requires, still being inferred. *)

val pure : invocation
(** An invocation needing nothing. *)

val uses : string list -> string
(** The [ uses …] of a signature, including the space, or the empty string. *)

type binder = { spelling : string; declared_by : string option }
(** A written variable and the function that introduced it, or [None] for a
    parameter of a declared type. *)

type t =
  | Int
  | Float
  | String
  | Char  (** One character: a Unicode scalar value. *)
  | Named of string * t list
      (** A type that has a name and is applied to types: one that a [type]
          declaration introduces, such as [Shape] or [Option<Int>], or a list,
          [List<Int>]. [Bool] is one of these. Two of them are the same when
          they have the same name and the same arguments; what the type is made
          of is {!Type_checker}'s business. *)
  | Function of t list * invocation * t
      (** The parameters, the requirement of this invocation and the result. The
          requirement is not part of ordinary unification. Two function types
          only match when they take the same number of parameters. *)
  | Variable of variable ref

(** What is known about a type variable. *)
and variable =
  | Unsolved of int * need option
      (** Nothing yet, except what it needs to be able to do. The number is its
          level: the depth of the outermost declaration that can see it. *)
  | Solved of int * t
      (** Its level and its ordinary shape. Two variables can have the same
          shape before either is known to contain a function. *)
  | Separate of t
      (** The same shape with this occurrence's own invocation requirements. *)
  | Rigid of binder * int * need option
      (** A type variable written in the signature of a [fun] that is still
          being checked, by name, with the level of that [fun] and the need the
          signature states for it. It stands for any type that meets the need,
          so it matches nothing but itself. *)
  | Quantified of binder option * need option
      (** A variable of a finished generic function, with its name if it was
          written in the signature, and what the function needs of it. It is
          never unified: every use of the function replaces it with a fresh
          variable. *)

val bool : t
(** The type of [True] and [False]: [Named ("Bool", [])]. *)

val list : t -> t
(** [list element] is the type of a list of [element]s:
    [Named ("List", [ element ])]. *)

val fresh : level:int -> t
(** [fresh ~level] is a new unsolved variable, with no need. *)

val quantified : string -> t
(** [quantified name] is a new quantified variable called [name], with no need:
    a parameter of a declared type, as it appears in the types of its
    constructors. *)

val rigid : level:int -> owner:string -> string -> t
(** [rigid ~level ~owner name] is a new rigid variable called [name] introduced
    by [owner], with no need until {!add_need} states one. *)

val covers : need option -> need -> bool
(** [covers held need] is whether a type that is known to meet [held] meets
    [need] as well: [Comparable] covers [Eq], and each need covers itself. *)

val resolve : t -> t
(** [resolve ty] is [ty] as far as it is known: a solved variable is replaced by
    what it stands for. Only the outermost constructor is looked at, so the
    parameters and the result of a function type, and the arguments of a named
    type, may still be solved variables. *)

val distinct : level:int -> t -> t
(** [distinct ~level ty] has the same ordinary type as [ty], but can have
    different invocation requirements. *)

val expose : fresh:(level:int -> invocation) -> t -> t
(** Like {!resolve}, but when a shape is known, give its arrows their own
    requirements, once per occurrence. Keeps an as yet unknown occurrence
    intact, so a future arrow can have its own requirement too. *)

val rename : (string -> string) -> t -> t
(** [rename name ty] is [ty] with each named type and effect group called what
    [name] makes of its name. Two files can know one type under two names, and
    this is how a type goes from one to the other. The variables of [ty] are
    kept as they are, not copied, so the result is generic in the same
    variables. *)

(** Why two types cannot be the same. *)
type failure =
  | Mismatch  (** They differ. *)
  | Infinite of t * t
      (** They could only be the same if the variable, given first, stood for
          the type given second, which contains that variable. *)
  | Unmet of { need : need; needed_by : t; lacking : t }
      (** They could only be the same if the variable [needed_by], which has
          [need], stood for a type that does not meet it. [lacking] is the part
          of that type which is to blame: a function type, a declared type, or a
          rigid variable whose signature does not state the need. *)

val unify : has_equality:(string -> bool) -> t -> t -> (unit, failure) result
(** [unify ~has_equality expected actual] makes the two types the same by
    solving the unsolved variables in them. A variable that has a need is only
    solved as a type that meets it, and what is still unknown in that type takes
    the need on. [has_equality name] says whether the declared type [name] can
    be tested for being equal, given that the types it is applied to can. When
    the two types cannot be made the same, every variable is left as it was
    before the call, so both types can still be shown as they were. *)

val generalize : level:int -> t -> unit
(** [generalize ~level ty] turns every unsolved or rigid variable of [ty] that
    lives deeper than [level] into a quantified one with the same need. [level]
    is the level of the surroundings of the declaration whose type [ty] is. *)

val hold : level:int -> t -> unit
(** [hold ~level ty] moves every unsolved variable of [ty] that lives deeper
    than [level] up to [level], so that {!generalize} leaves it alone for a
    declaration whose surroundings are at [level]. It is for a type that such a
    declaration cannot be generic in, because something further out has yet to
    say what it is. *)

val instantiate : level:int -> t -> t * (t * need) list
(** [instantiate ~level ty] is [ty] with each quantified variable replaced by a
    fresh variable at [level] that has the same need. It comes with the fresh
    variables that have one, in the order they first appear in [ty]: each is
    something the use of [ty] asks of a type. *)

val instance :
  level:int -> invocation:(invocation -> invocation) -> t -> t * (t * need) list
(** [instance ~level] gives one substitution for one use of a generic function.
    Apply it as in {!instantiate}, giving each arrow its requirements with
    [invocation]. Where the ordinary type is needed before all the arrows are
    known, apply it again to the finished signature to keep the same ordinary
    variables. *)

val unsolved : t -> t list
(** [unsolved ty] is the unsolved variables of [ty], in the order they first
    appear. *)

val needs : t -> (t * need) list
(** [needs ty] is the variables of [ty] that have a need, each with it, in the
    order they first appear. *)

val add_need : t -> need -> unit
(** [add_need variable need] makes sure that [variable] has [need], or a need
    that covers it. For an unsolved variable, that is something found out about
    it; for a rigid one, something its signature states. *)

val printer : ?owner:string -> ?avoid:(string -> bool) -> t list -> t -> string
(** [printer types] writes a type as it appears in source, such as
    ["(a) -> Int"]. A variable that was written in a signature keeps its name.
    With [owner], keep only the names written on that function, not on others
    checked with it. The others are called [a], [b] and so on, in the order they
    first appear in [types], and one variable gets one name in everything the
    printer writes. [avoid] rules out fresh names that would mean something else
    if copied into this signature. *)
