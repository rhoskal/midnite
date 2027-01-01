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

    A variable can carry several {e needs}: what the function it belongs to does
    with values of that type, and so what a type must be able to do to stand in
    for it. The language reference calls a need a constraint, which is a keyword
    of OCaml. A need travels with its variable. {!generalize} keeps it,
    {!instantiate} hands it to the fresh variable, and {!unify} only solves a
    variable as a type that meets its need.

    Nothing here knows about syntax or wording; {!Type_checker} walks the
    program and reports what goes wrong. *)

(** What can be asked of a type that is not known. *)
type need =
  | Eq  (** Its values support equality and inequality tests. *)
  | Comparable
      (** Its values have an order. A type with an order has [Eq] as well. *)
  | Custom of string  (** A constraint declared in Midnite, by name. *)

val constraint_name : need -> string
(** The name of a built-in or declared constraint in a signature. *)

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

type supply
(** A file's supply of ordinary type variables. *)

val supply : unit -> supply
(** Start numbering variables for one check. *)

type domain =
  | Any
  | Number
  | Fractional
      (** [Number] permits [Int], [Dec] or [Float]; [Fractional] excludes [Int].
          Unlike a constraint, this choice is settled before generalization. *)

type number_scope = { depth : int; mutable closed : bool }
(** A definition that can settle numeric choices. [depth] counts both local
    values and function groups. A closed definition no longer delays choices,
    even for variables that remain in scope through a monomorphic value. *)

type parameter = private {
  number : int;
  needs : need list;
  default_at : number_scope option;
  domain : domain;
  rank : int;
}
(** The identity and constraints of an ordinary variable. Moving a variable to
    another level or quantifying it keeps its number. Each instantiation gets a
    fresh number in the caller's file. While open, [default_at] is the outermost
    definition whose parameters, numbers or pending reads depend on this
    variable. *)

type t =
  | Int
  | Dec  (** A signed 128-bit count of units of 10⁻¹⁸. *)
  | Float
  | String
  | Char  (** One character: a Unicode scalar value. *)
  | Bytes  (** An immutable sequence of octets, not necessarily text. *)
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
  | Unsolved of int * parameter
      (** Nothing yet, except what it needs to be able to do. The number is its
          level: the depth of the outermost declaration that can see it. *)
  | Solved of int * t
      (** Its level and its ordinary shape. Two variables can have the same
          shape before either is known to contain a function. *)
  | Separate of t
      (** The same shape with this occurrence's own invocation requirements. *)
  | Rigid of binder * int * parameter
      (** A type variable written in the signature of a [fun] that is still
          being checked, by name, with the level of that [fun] and the need the
          signature states for it. It stands for any type that meets the need,
          so it matches nothing but itself. *)
  | Quantified of binder option * parameter
      (** A variable of a finished generic function, with its name if it was
          written in the signature, and what the function needs of it. It is
          never unified: every use of the function replaces it with a fresh
          variable. *)

val bool : t
(** The type of [True] and [False]: [Named ("Bool", [])]. *)

val list : t -> t
(** [list element] is the type of a list of [element]s:
    [Named ("List", [ element ])]. *)

val fresh :
  ?default_at:number_scope -> ?domain:domain -> supply -> level:int -> t
(** [fresh supply ~level] is a new unsolved variable, with no need. *)

val quantified : supply -> string -> t
(** [quantified supply name] is a new quantified variable called [name], with no
    need: a parameter of a declared type, as it appears in the types of its
    constructors. *)

val rigid : supply -> level:int -> owner:string -> string -> t
(** [rigid supply ~level ~owner name] is a new rigid variable called [name]
    introduced by [owner], with no need until {!add_need} states one. *)

val operations : need -> need list
(** The operation itself followed by the others it promises on the same type. In
    particular [Comparable] promises an order and an independent equality. *)

val covers : need list -> need -> bool
(** [covers held need] is whether a type that is known to meet [held] meets
    [need] as well: [Comparable] covers [Eq], and each need covers itself. *)

val resolve : t -> t
(** [resolve ty] is [ty] as far as it is known: a solved variable is replaced by
    what it stands for. Only the outermost constructor is looked at, so the
    parameters and the result of a function type, and the arguments of a named
    type, may still be solved variables. *)

val numeric_default : t -> t option
(** The fallback for an unsolved number, if any. Does not solve it. *)

val preview : t -> t
(** Like {!resolve}, but show an undecided number as its default. Only for
    diagnostics, never to choose the type of an expression. *)

val fully_known : ?defaults:bool -> t -> bool
(** No unsolved variables or inferred invocation rows remain, including inside
    nested functions. Rigid and quantified variables count as known. For
    diagnostics, [~defaults:true] counts defaultable numbers as known too. *)

val distinct : level:int -> t -> t
(** [distinct ~level ty] has the same ordinary type as [ty], but can have
    different invocation requirements. *)

val expose : fresh:(level:int -> invocation) -> t -> t
(** Like {!resolve}, but when a shape is known, give its arrows their own
    requirements, once per occurrence. Keeps an as yet unknown occurrence
    intact, so a future arrow can have its own requirement too. *)

val rename : (string -> string) -> t -> t
(** [rename name ty] is [ty] with each named type and effect group called what
    [name] makes of its name. The same applies to declared constraints on
    quantified variables, preserving sharing and the order of the needs. *)

val rename_need : (string -> string) -> need -> need
(** Like {!rename}, for a single constraint. *)

val specialize : t -> at:t -> t
(** Replace the single variable in a constraint's signature by [at]. *)

val constructor_fields : arguments:t list -> t -> t list
(** Specialize a constructor's fields at the arguments of its result type.
    Neither the constructor scheme nor the supplied arguments are changed. *)

type step = { operation : need; head : string; index : int; requires : need }
(** [operation] for [head] requires [requires] on the argument at [index]
    (zero-based). The path names rules, not private fields or function bodies.
*)

type missing = { missing : need; lacking : t; via : step list }
(** [lacking] cannot supply [missing]. [via] records the prerequisites leading
    there, outermost first, e.g. [Encodable] on [Box<Bool>] may need [Printable]
    on [Bool] through argument 0 of [Box]. *)

type unmet = { need : need; needed_by : t; cause : missing }
(** [needed_by] is the variable with the original [need]. *)

(** Why two types cannot be the same. *)
type failure =
  | Mismatch  (** They differ. *)
  | Infinite of t * t
      (** They could only be the same if the variable, given first, stood for
          the type given second, which contains that variable. *)
  | Unmet of unmet  (** A type does not meet a variable's constraints. *)

type requirements = need -> t -> need list list option
(** For a non-variable, [None] if it cannot meet the need, otherwise one list of
    prerequisites for each immediate argument, in parameter order. *)

val memoize_needs : ((t * need -> 'a) -> t * need -> 'a) -> t * need -> 'a
(** [reduce visit (ty, need)] can use [visit] on the immediate arguments of
    [ty]. Each occurrence shares the answers for its arguments across all
    operations. Visits to the same variable share answers across the entire
    traversal. Do not unify during the traversal. *)

val outstanding :
  requirements:requirements -> need -> t -> ((t * need) list, missing) result
(** The needs remaining on unsolved variables, or the first unmet prerequisite
    and the path to it. Does not solve any variables. *)

val unify :
  ?on_change:(int -> unit) ->
  requirements:requirements ->
  t ->
  t ->
  (unit, failure) result
(** [unify ~requirements expected actual] makes the two types the same by
    solving the unsolved variables in them. A variable is only solved as a type
    that meets all its needs, passing on the outstanding ones. When the two
    types cannot be made the same, every variable is left as it was before the
    call, so both types can still be shown as they were.

    On success, [on_change] receives the original number of each variable
    solved, linked to another, moved to an outer level or restricted in its
    numeric domain. It may receive the same number more than once. *)

val can_unify : requirements:requirements -> t -> t -> bool
(** Whether {!unify} would succeed. Leaves both types unchanged even on success,
    so checking a suggested call can't affect the reported types. *)

val generalize : level:int -> t -> unit
(** [generalize ~level ty] turns every unsolved or rigid variable of [ty] that
    lives deeper than [level] into a quantified one with the same needs. [level]
    is the level of the surroundings of the declaration whose type [ty] is. *)

val hold : ?default_at:number_scope -> level:int -> t -> unit
(** [hold ~level ty] moves every unsolved variable of [ty] that lives deeper
    than [level] up to [level], so that {!generalize} leaves it alone for a
    declaration whose surroundings are at [level]. It is for a type that such a
    declaration cannot be generic in, because something further out has yet to
    say what it is. [default_at] also keeps any numeric choices in [ty] open
    until that definition closes. *)

val instantiate : supply -> level:int -> t -> t * (t * need) list
(** [instantiate supply ~level ty] is [ty] with each quantified variable
    replaced by a fresh variable at [level] with the same needs. It comes with
    each fresh variable paired with each of its needs, in the order the
    variables first appear in [ty]. *)

val instance :
  supply ->
  level:int ->
  invocation:(invocation -> invocation) ->
  t ->
  t * (t * need) list
(** [instance supply ~level] gives one substitution for one use of a generic
    function. Apply it as in {!instantiate}, giving each arrow its requirements
    with [invocation]. Where the ordinary type is needed before all the arrows
    are known, apply it again to the finished signature to keep the same
    ordinary variables. *)

val unsolved : t -> t list
(** [unsolved ty] is the unsolved variables of [ty], in the order they first
    appear. *)

val needs : ?above:int -> t -> (t * need) list
(** The variables with each of their needs, in the order they first appear. With
    [above], only variables about to be generalized at that level. *)

val instance_needs :
  requirements:requirements -> (t * need) list -> (t * need) list
(** Reduce the needs of one checked use, as returned by {!instantiate}, to the
    needs on its remaining variables. Unlike {!needs}, this doesn't include
    other constraints the caller imposes on those variables. *)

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

val example : default:t -> t -> string
(** Print an example with [default] in place of unsolved variables. This does
    not solve them or check that [default] satisfies their constraints. *)
