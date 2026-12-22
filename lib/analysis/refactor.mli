(** Queries that require checked source. Unlike completion, never repair the
    input or infer an edit from a diagnostic message. *)

open Common
open Semantics

type t
(** One request against a fixed set of source texts. *)

type edit = { at : Location.t; text : string }
(** A replacement in the original file, using byte offsets. *)

type fix = { finding : Lint.finding; title : string; edits : edit list }

val fixes : t -> Location.span -> fix list
(** Fixes for current lint findings intersecting a selection or caret. *)

val references :
  t -> offset:int -> include_declaration:bool -> Location.t list option
(** Distinct, source-ordered mentions of the selected binding in checked files.
*)

val prepare : t -> offset:int -> Location.t option
(** The selected identifier if it denotes an editable binding. The actual rename
    must still validate the new spelling and every affected entry. *)

val rename : t -> offset:int -> name:string -> (edit list, string) result option
(** Check all the replacements together, including clients of an exported
    declaration. Return no partial edits on failure. *)

val source : t -> string -> string option
(** The original source of a returned location. *)

type checked = {
  files : Type_checker.checked list;
  physical : Location.t -> Location.t;
  examples : (Type_checker.checked list, string) result;
}

val inspect :
  path:string ->
  source:(string -> string option) ->
  project:(string -> string list * string option) ->
  load:(changes:(string * string) list -> string -> (checked, string) result) ->
  (t -> 'a option) ->
  'a option
(** Build a query from a current check. [load] checks an entry with the given
    source replacements. [project] takes a source or test root and returns
    candidate paths and, for an incomplete search, the reason. Use
    [Analysis.refactor] to supply both with the same overlay. *)
