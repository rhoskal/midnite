(** What an invocation can require, independently of its parameter and result
    types. A variable stands for a set of groups, not a single group. The
    invocation that computes a function and the invocation of the function it
    returns have separate variables. *)

type group =
  | Group of string  (** A nominal group, under the name this file uses. *)
  | Parameter of string * string
      (** The name of a rigid effect variable and the function that introduced
          it. It stands for any set satisfying that function's [fits] bounds. *)

val name : group -> string
(** The spelling of a group or parameter in a signature. *)

val rename : (string -> string) -> group -> group
(** Change the spelling of a nominal group across a module boundary. A parameter
    belongs to the function that introduced it and keeps its name. *)

type variable = int
(** Local to one collection of conditions. *)

(** Conditions on invocations. Groups are identified by name. ['a] records where
    a requirement or promise came from, for a diagnostic. *)
type 'a condition =
  | Requires of variable * group * 'a  (** The invocation needs this group. *)
  | At_most of variable * group list * 'a
      (** Only these groups are allowed. The empty list promises purity. *)
  | Flow of { source : variable; except : group list; target : variable }
      (** Every group needed at [source], apart from [except], is needed at
          [target]. An ordinary call passes on everything. To fit a callback
          into an allowance [Clock.Read, e], only the groups other than
          [Clock.Read] have to fit into [e]. *)

type 'a conflict = { group : group; required_at : 'a; limited_at : 'a }
(** A required group that a promise rules out. *)

type bounds = {
  required : group list;  (** The least set the invocation needs. *)
  allowed : group list option;
      (** Its upper bound, or [None] if it can take any groups. *)
  passes_to : (variable * group list) list;
      (** Every other visible invocation it reaches, each with the groups
          allowed here that need not pass to it. *)
}
(** All three conditions hold together. Lists of groups are in name order. *)

val project :
  keep:variable list ->
  'a condition list ->
  ((variable * bounds) list, 'a conflict) result
(** [project ~keep conditions] checks all of [conditions], then gives the bounds
    on just the variables in [keep], in that order. An assignment to them meets
    the bounds exactly when some assignment to the other variables meets all the
    original conditions. A caller can bring groups that do not occur in
    [conditions]. *)

val implied : 'a condition list -> variable -> group list
(** Propagate the [Requires] along [Flow] paths, including to variables hidden
    by projection. This ignores [At_most]: use it only in the absence of upper
    bounds or to display already checked types, never to check a promise. *)

val paths : 'a condition list -> variable -> variable -> group list option
(** [paths conditions source] follows [Flow]s from [source] once. For each
    target it gives the groups stopped on every path, or [None] when there is no
    path. *)

type assumptions
(** The consequences of the [fits] bounds a signature states. *)

val assume : (group * group list) list -> assumptions
(** Each left side is a parameter. Each right side has at most one parameter,
    with any number of nominal groups. *)

val uncovered : assumptions -> group -> group list -> group list option
(** [uncovered given p allowance] gives the groups that some legal choice of [p]
    can require outside [allowance]. [Some []] means the promise always holds,
    [None] that even a fresh group can escape. The allowance to check can
    include several parameters, as in a result's [uses e, h]. *)

val capture :
  assumptions ->
  local:(group -> bool) ->
  group ->
  except:group list ->
  group list option
(** What a capture must cover for all instantiations of a local parameter, apart
    from [except]. Use a bound in terms of an enclosing parameter when it gives
    the maximum; otherwise require a uniform finite allowance. [None] if neither
    is available. *)
