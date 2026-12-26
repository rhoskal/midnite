(** Offline experiment: one release per authority and scoped name for the whole
    program. No paths, version requirement syntax or network access. *)

open Scope

type version = int * int * int
(** Stable numeric releases with a positive major version only. *)

type requirement = { target : id; since : version; before : version }
(** Inclusive lower bound, exclusive upper bound. *)

type project = {
  root : id;
  dependencies : requirement list;
  test_dependencies : requirement list;
}
(** The mutable entry project. Select once for production and the root's tests
    together. Dependencies never introduce their own test requirements. All
    identities in this trial must have an explicit authority. *)

type files = (string * string) list
(** Small fixture inventories: relative names and their original bytes, not
    paths to read or instructions for unpacking an archive. *)

val digest : files -> string
(** BLAKE2b-256 commitment to names and bytes, independent of listing order. *)

type release = {
  package : id;
  version : version;
  requires : requirement list;
  digest : string;
}

type policy = { allow : from:id -> id -> bool; approved : release -> bool }
(** Supplied independently of the index, lock and cache. [allow] guards each
    edge, even to an already selected dependency. [approved] stands in for
    independently verified metadata binding the entire release, including its
    requirements and contents, to an authorised publisher. *)

type lock = { project : project; releases : release list }
(** A proposed selection, not evidence that any release is trusted. *)

type request = { via : (id * version) list; need : requirement }

type error =
  | Denied of { from : id; dependency : id }
  | Unavailable of id
  | Invalid_metadata of id
  | Unapproved of id * version
  | Conflict of { root : id; target : id; requests : request list }
  | Cycle of id
  | Budget_exhausted
  | Stale_project
  | Missing_pin of id
  | Extra_pin of id
  | Duplicate_pin of id
  | Cache_miss of id * version
  | Changed_contents of id * version

val stable : version -> bool
(** A positive major and non-negative minor and patch components. *)

val valid : requirement -> bool
(** A named authority and a nonempty interval between stable versions. *)

val accepts : requirement -> version -> bool
(** Whether the version lies in the declared half-open interval. *)

val name : id -> string
(** Authority and scoped name, not a URL. *)

val number : version -> string
(** The three decimal components of a stable version. *)

val explain : error -> string
(** A conflict shows the importing paths and their requirements for one failed
    assignment. It isn't a proof of minimality. *)

val select :
  policy:policy ->
  lookup:(id -> release list option) ->
  project ->
  (lock, error) result
(** An explicit fresh selection against a finite catalogue. [None] means the
    source is unavailable, not an empty list of releases. Try direct requests
    before indirect ones, newest first. Backtrack on version conflicts and
    cycles, never on policy or input failures. *)

val enumerate :
  budget:int ->
  policy:policy ->
  lookup:(id -> release list option) ->
  project ->
  (lock list, error) result
(** Every feasible graph in {!select} order for a small, fixed catalogue. Count
    attempted assignments, including those leading to dead ends. No solutions is
    a resolution error; exhaustion, denied access or unavailable inputs never
    return partial results as if they were exhaustive. *)

val replay :
  ?tests:bool ->
  policy:policy ->
  read:(id -> version -> files option) ->
  project ->
  lock ->
  ((release * files) list, error) result
(** Check the entire lock against the current project and policy before reading
    any cache entry, with no index or alternate versions. Return the verified
    production files, plus test-only files if [tests] is true. The compiler need
    not reopen a mutable cache. *)
