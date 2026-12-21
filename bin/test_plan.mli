(** Discovery and compilation for [midnite test]. Each suite is an entry in its
    own right. Discovery never joins unrelated entries into one program. *)

open Semantics

type filter =
  | Every
  | Contains of string
  | Exact of string
      (** A case-sensitive match on the fully qualified test name. *)

type selection =
  | All
  | Examples
  | Named of filter
      (** Run everything, documentation examples only, or just matching named
          tests. *)

type 'a batch = { cases : 'a array; compiled : Backend.Codegen.checks }
(** The runner numbers results from zero in each batch, indexing [cases]. *)

type t = {
  suites : Type_checker.test batch list;
  examples : Type_checker.example batch list;
  single : string option;
      (** The subject of an examples-only report for an explicit file or the
          standard library. A directory is never a single file. *)
}
(** Every selected entry and example has passed checking and compilation before
    any runner is started. *)

val discover : selection -> string -> (t, string) result
(** [discover selection path] selects a project, subtree or entry. A source
    entry also selects companions of the modules in its import graph. A suite
    selects only its own tests. Shared examples run once. An exact name narrows
    suite discovery by module path; a substring uses the header of each
    discovered suite. An explicit file is always checked. *)

val list_tests : filter -> string -> (string list, string) result
(** The fully qualified names selected by [discover (Named filter)], in run
    order. Type check the selected suites but generate no JavaScript. *)

val library : unit -> (t, string) result
(** The executable examples of the embedded standard library. *)
