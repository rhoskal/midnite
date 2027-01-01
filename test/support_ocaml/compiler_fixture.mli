(** In-memory programs for compiler tests. Files are path/source pairs, entry
    last. The real loader follows imports, and the real standard library is used
    unless a test supplies another. *)

open Common
open Frontend
open Semantics

val get : ('a, Diagnostics.t) result -> 'a
(** Fail the test at the unexpected diagnostic. *)

val load_files :
  library:(string * string) list ->
  (string * string) list ->
  (Loader.file list, Diagnostics.t) result
(** Load without checking, for tests that transform the syntax. *)

val check_files :
  ?library:(string * string) list ->
  ?runs:bool ->
  (string * string) list ->
  (Checked.program, Diagnostics.t) result
(** Load and check, preserving diagnostics from either stage. *)

val checked_program :
  ?library:(string * string) list ->
  ?runs:bool ->
  (string * string) list ->
  Checked.program
(** Like {!check_files}, expecting success. *)

val checked_context :
  ?library:(string * string) list ->
  (string * string) list ->
  Type_checker.context
(** Check a program and retain the interfaces for documentation examples. *)

val with_bool : string -> (string * string) list
(** Extend the library with a module under the reserved but unused name [Bool],
    for testing library-only features such as foreign declarations. *)
