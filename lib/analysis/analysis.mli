(** Check one Midnite entry and its imports, including unsaved sources. *)

open Common
open Frontend
open Semantics

type library_sources
(** The physical sources of the standard modules known to this compiler. *)

val library_sources :
  library:(string * string) list ->
  files:Loader.files ->
  directory:string ->
  (library_sources, string) result
(** Require all the modules of [library] under [directory], with their exact
    names. Dots in a standard module name are part of its filename. *)

val in_library : library_sources -> string -> bool
(** True only for a known module or its optional generated table, directly in
    the configured directory. *)

type error =
  | Input of { path : string; message : string }
      (** The entry or one of the files that make up the library could not be
          read. *)
  | Diagnostic of Diagnostics.t
      (** A problem loading or checking the program. An unreadable import is
          reported at the import, as for any other loader diagnostic. *)

type t = private {
  entry : string;  (** The file checked, or the standard library directory. *)
  library_sources : library_sources option;
  result : (Type_checker.program, error) result;
  reads : string list;
      (** File paths requested, in order. Includes unsaved files and failed
          reads, but not the embedded library. *)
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

val check_library :
  sources:library_sources ->
  files:Loader.files ->
  unsaved:(string * string) list ->
  t
(** Check the library as a single program, including the types of its doc
    examples. Nothing is run. The same unsaved overlay applies to modules and
    their optional [.nite.inc] files. This never changes what {!check} uses. *)

val location : t -> Location.t -> Location.t
(** Translate a compiler location back to a physical library source or table for
    {!check_library}. For ordinary programs, embedded library locations stay
    synthetic and their documentation remains available in [result]. *)

val lint : t -> (Lint.finding list, error) result
(** Lint just the checked entry, not its imports. For {!check_library}, lint the
    standard modules, not their synthetic client. If checking failed, return the
    original error instead of lint findings. *)

module Assist = Assist

val assist :
  sources:library_sources option ->
  library:(string * string) list ->
  files:Loader.files ->
  unsaved:(string * string) list ->
  path:string ->
  offset:int ->
  Assist.t option
(** Names and call signatures at a byte offset, including in an unfinished
    expression. Use the current overlay and the compiler's normal import rules.
    Only a member of [sources] uses the library under development. This separate
    query never changes a check or its diagnostics. *)

module Refactor = Refactor

val refactor :
  sources:library_sources option ->
  library:(string * string) list ->
  files:Loader.files ->
  unsaved:(string * string) list ->
  path:string ->
  project:(string -> (string list, string) result) ->
  cancelled:(unit -> bool) ->
  (Refactor.t -> 'a option) ->
  'a option
(** Run a query on checked inputs only. Share the current overlay and captured
    disk reads with any check of proposed edits. [project root] must list the
    sources and tests under a project root or say why it cannot. It is called
    only when other clients may use the name. Nothing is written. *)

module Outline = Outline

type occurrence = {
  location : Location.t;  (** Just the name, in the physical source. *)
  definition : Location.t;  (** Where the binding itself is declared. *)
  declaration : string;  (** The checked signature at this occurrence. *)
  doc : string option;  (** The Markdown of its doc comment, without [##]. *)
}

val occurrences : t -> occurrence list
(** The checked entry's declarations and resolved uses. Embedded definitions
    have synthetic paths but still provide signatures and docs. Retains neither
    the program nor its source buffers. A failed check has no occurrences. *)

val resolve : occurrence list -> path:string -> offset:int -> occurrence option
(** Look up the name covering the byte [offset] in [path]. *)
