(** Check one Midnite entry and its imports, including unsaved sources. *)

open Common
open Frontend
open Semantics

type error =
  | Input of string  (** The entry could not be read. *)
  | Diagnostic of Diagnostics.t
      (** A problem loading or checking the program. An unreadable import is
          reported at the import, as for any other loader diagnostic. *)

type t = private {
  entry : string;
  result : (Type_checker.program, error) result;
  reads : string list;
      (** File paths requested, starting with the entry. Includes unsaved files
          and failed reads, but not the embedded library. *)
  listings : string list;
      (** Directories consulted, including those where an import was missing. *)
  source : string -> string option;
      (** Look up a location's filename in the captured sources or the supplied
          standard library. Unreadable and unrelated user files have no text.
          Never consults the backing files again. *)
}
(** One check. Sources and lookups are retained even when the check fails. *)

val check :
  library:(string * string) list ->
  files:Loader.files ->
  unsaved:(string * string) list ->
  entry:string ->
  t
(** [check ~library ~files ~unsaved ~entry] loads and type checks [entry]
    without requiring a runnable program. [library] maps standard module names
    to source text. [unsaved] maps file paths to text, taking precedence over
    [files] even for empty files and paths that do not yet exist.

    Use the same spelling for paths throughout: absolute or relative to the same
    directory, with exact case and no aliases such as [..]. Paths are not
    resolved through the file system. *)

val lint : t -> (Lint.finding list, error) result
(** Lint just the checked entry, not its imports. If checking failed, return the
    original error instead of lint findings. *)
