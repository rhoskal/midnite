(** Names and call signatures at one cursor in the current source. *)

open Common
open Frontend

type kind = Module | Type | Constructor | Function | Value | Parameter | Field

type item = {
  name : string;
  kind : kind;
  detail : string option;
  doc : Docs.Comment.t option;
  insert : string;
}
(** A candidate in the vocabulary of this file. [insert] is plain Midnite
    source, including [~] and, where needed, the assignment for a named
    argument. *)

type completion = { replace : Location.span; items : item list }
(** Replace the name, not its qualifier. Offsets are bytes of the original
    source, even when the call or name is unfinished. *)

type signature = {
  label : string;
  parameters : string list;
  active : int option;
  doc : Docs.Comment.t option;
}
(** One direct call. [active] counts from zero and includes the argument
    supplied by a pipe. It is [None] when no parameter remains. Each parameter
    is a substring of [label]. *)

type t = { completion : completion option; signature : signature option }

val inspect :
  library:(string * string) list ->
  entry:[ `File of Loader.files | `Standard ] ->
  filename:string ->
  source:string ->
  offset:int ->
  start:int ->
  t option
(** Inspect the source at [offset] relative to [start] (zero except for a
    generated table). [entry] selects the import rules of {!Loader.load_parsed}.
    Use [Analysis.assist] for physical files. *)
