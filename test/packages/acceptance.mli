(** A local, single-host release authority for the package experiments. No
    transport, signature verification or installed compiler commands. *)

open Selection

type t

type policy =
  | Advise
  | Require_major
      (** Record the findings, or refuse a checked breaking change between two
          versions of the same major. Neither proves a dependency interval safe.
      *)

type principal = { account : string; key : string }
(** An already authenticated publisher and a non-secret credential identifier.
    Both come from the authority, not from a submission. *)

val local :
  directory:string ->
  staging:string ->
  language:string ->
  library:(string * string) list ->
  policy:policy ->
  t
(** Use a protected append-only directory and a private staging directory for
    this writer on the same filesystem. The authority supplies its installed
    language epoch and standard modules, not the submitter. Fingerprint the
    checker and the actual library used to compile the snapshot. *)

type submission = {
  owner : Scope.id;
  version : version;
  requires : requirement list;
  sources : files;
}
(** Explicit production inventory and intervals. The authority computes the
    digest, selects the graph and chooses the baseline. *)

type interval = Added | Removed | Narrowed | Widened | Shifted
type advice = Patch | Minor | Review | Major

type comparison = private {
  earlier : version;
  later : version;
  api : Semantics.Contract.change list;
  requirements : (Scope.id * interval) list;
  pins : (Scope.id * version option * version option) list;
  advice : advice;
}
(** Compare the checked surface, declared requirements and actual dependency
    versions separately. A graph change alone isn't proof of an API break. *)

type environment = private {
  language : string;
  checker : string;
  library : string;
}

type receipt = private {
  sequence : int;
  publisher : principal;
  release : release;
  graph : lock;
  environment : environment;
  comparisons : comparison list;
}
(** Evidence from the successful commit, including the original production
    graph. Compare from the highest lower version, then to the next version
    already accepted in the same major, if any. A maintenance release never
    rewrites an existing comparison. *)

type outcome = Accepted of receipt | Already_accepted of receipt

type error =
  | Unauthorized
  | Version_taken
  | Invalid of string
  | Resolution of Selection.error
  | Check of Common.Diagnostics.t
  | Major_required of comparison
  | Environment_unavailable of environment
  | Not_found
  | Damaged_history
  | Storage of string

val assign :
  t ->
  authority:string ->
  scope:string ->
  principal option ->
  (unit, error) result
(** Trusted administrator operation. Replace or revoke the scope's publisher.
    Neither action frees a version or changes an existing receipt. *)

val access :
  t -> from:Scope.id -> target:Scope.id -> bool -> (unit, error) result
(** Trusted administrator operation. Override the default (same authority only)
    for this exact directed edge. *)

val accept :
  ?staged:(unit -> unit) ->
  t ->
  publisher:principal ->
  submission ->
  (outcome, error) result
(** Check permission even for identical retries. Commit at most one binding per
    owner and version. If another writer wins the next slot, reconsider the
    whole operation against the new history. [staged] is a test barrier before
    the atomic commit, not a publisher hook. *)

val replay :
  t -> Scope.id -> version -> (receipt * Semantics.Contract.t, error) result
(** Recheck the retained sources and exact graph under current access policy.
    Never resolve again, consult a checkout or execute package code. *)

type sample = private {
  selection : lock;
  checked : (Semantics.Contract.change list, Common.Diagnostics.t) result;
}
(** Either the changes from the accepted contract for these exact pins, or the
    located compiler error under them. *)

type survey = private {
  through : int;
  baseline : receipt;
  samples : sample list;
}

val survey : budget:int -> t -> Scope.id -> version -> (survey, error) result
(** Read-only range trial for one accepted release. Check all feasible graphs in
    a single prefix of the journal ending at [through], including the original
    graph. No partial report on missing permissions, environment or search
    budget. Never apply a different selection to the stored receipt. *)
