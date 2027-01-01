(** Discovery and checking for [midnite test]. Each suite is an entry in its own
    right. Discovery never joins unrelated entries into one program. *)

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

type ('suite, 'examples) t = private {
  suites : 'suite list;  (** In module name order. *)
  examples : 'examples list;  (** In order of first discovery. *)
  single : string option;
      (** The subject of an examples-only report for an explicit file or the
          standard library. A directory is never a single file. *)
}
(** All selected entries and examples have passed checking. *)

val discover :
  prepare_suite:(Checked.program -> Checked.test list -> 'suite) ->
  prepare_examples:(Checked.program -> Checked.examples list -> 'examples) ->
  selection ->
  string ->
  (('suite, 'examples) t, string) result
(** [discover selection path] selects a project, subtree or entry. A source
    entry also selects companions of the modules in its import graph. A suite
    selects only its own tests. Shared examples run once. An exact name narrows
    suite discovery by module path; a substring uses the header of each
    discovered suite. An explicit file is always checked.

    Each preparation function receives one checked program and a non-empty
    selection from it. Keep only what the caller needs from each program. Wait
    for the complete plan before reporting or running any cases. *)

val list_tests : filter -> string -> (string list, string) result
(** The fully qualified names selected by [discover (Named filter)], in run
    order. Check the selected suites without generating code. *)

val library :
  prepare_examples:(Checked.program -> Checked.examples list -> 'examples) ->
  (('suite, 'examples) t, string) result
(** The executable examples of the embedded standard library. *)
