(** Directional checks on the arrows of ordinary types. A scope covers one
    declaration or one group of mutually recursive functions. *)

open Common

type limit = {
  parameter : Requirements.group;
  allowance : Requirements.group list;
  at : Location.t;
}
(** A [where e fits (Time, rest)] bound, with the location of the promise. *)

type scope

val assume : scope -> limit list -> unit
(** Check the definition for every choice satisfying these written bounds. They
    stay in scope through nested definitions. *)

val create :
  variables:Types.supply -> covariant:(string -> int -> bool) -> scope
(** The root of a file. [covariant name i] says whether requirements can grow
    through argument [i] of the named type, counting from zero. *)

val enter : scope -> scope
(** Start a group. Requirements of captured values still belong to the
    surrounding scope. *)

val fresh : scope -> Types.invocation
(** An invocation whose requirements are to be inferred. *)

val expose : scope -> Types.t -> Types.t
(** {!Types.expose} in this scope. *)

val level : scope -> int
(** The declaration level. A field read that waited for an enclosing declaration
    still belongs to the scope of the read. *)

val fits : scope -> Location.t -> actual:Types.t -> expected:Types.t -> unit
(** After successful ordinary unification, remember which way the value travels.
    Its type may not yet be known to contain a function. *)

val call :
  scope -> Location.t -> Types.invocation -> inside:Types.invocation -> unit
(** Pass the requirements of this invocation to the enclosing body. *)

val handling :
  scope ->
  Location.t ->
  groups:string list ->
  inside:Types.invocation ->
  Types.invocation
(** A fresh invocation for the target of a [handle], in the same scope. Only its
    immediate requirements, less [groups], pass to [inside]. The answers are
    checked in [inside] itself. *)

type scheme
(** The ordinary type together with the bounds and paths among its arrows. *)

val plain : Types.t -> scheme
(** A type without generalized requirements. *)

val declared : owner:string -> limits:limit list -> Types.t -> scheme
(** A complete signature whose written effect variables can already be
    instantiated at recursive calls. *)

val typ : scheme -> Types.t
(** The type as checked, before giving names to inferred requirements. *)

val groups : scheme -> string list
(** The nominal groups in a contract, including those in nested function types,
    bounds and masks. Used when checking module visibility. *)

val rename : (string -> string) -> scheme -> scheme
(** Rename types, constraints and groups for another file as in {!Types.rename},
    including the groups in the projected bounds and paths. *)

val instantiate :
  scope -> Location.t -> scheme -> Types.t * (Types.t * Types.need) list
(** Fresh ordinary variables and requirements for one use. A captured variable
    stays shared between all uses. *)

val client_bounds :
  at:Location.t ->
  covariant:(string -> int -> bool) ->
  scheme ->
  Requirements.bounds list
(** The invocation contract of a public binding, as seen by a client. Arrows are
    numbered from zero, outermost first, then parameters and result in order.
    Bounds and paths refer to those numbers, not to inference variables or the
    spellings supplied by {!describe}. *)

type definition = {
  name : string Frontend.Ast.located;
  params : Frontend.Ast.param list;
  typ : Types.t;
}
(** A definition to check. Keep the source parameters so a diagnostic can point
    at a callback whose requirements need an annotation. *)

val close : parent:scope -> scope -> definition list -> scheme list
(** Settle the requirements of a group of functions after the ordinary types,
    including field reads, are known. For a local function, this can be as late
    as the end of the enclosing top-level declaration. Check even the parts that
    no caller sees. *)

val initialize :
  parent:scope ->
  hint:(Requirements.group -> string) ->
  scope ->
  string Frontend.Ast.located ->
  Types.t ->
  (scheme, Types.t) result
(** Check that initializing a top-level value is pure. [hint] suggests how to
    supply a missing group. If the definition leaves a callback's requirements
    undecided, [Error example] gives a possible annotation with the least
    required groups. Only [Ok] supplies a scheme to bind. *)

val pure_locals : scope -> string Frontend.Ast.located list
(** After closing all declarations in a file, the name tokens of local functions
    whose own invocation is known to need no groups at any use. *)

val describe :
  scope:scope ->
  avoid:(string -> bool) ->
  show:(Types.t -> string) ->
  scheme ->
  Types.t * (string * string list) list
(** Name invocation requirements and give their [fits] bounds for signatures and
    documentation. Skip the names of local variables ([avoid]) and those that
    [show] gives to ordinary type variables. The checker uses the projection
    itself, never the printed form. *)

val observed :
  scope ->
  (Requirements.variable -> Requirements.group list)
  * (Location.t -> (string * string list) list)
(** After describing a file's signatures, the requirements of individual arrows
    and the [fits] bounds at each instantiation or local definition, in the same
    vocabulary as those signatures. These are for inspecting a checked use, not
    for checking callers or specializing a generic implementation. *)
