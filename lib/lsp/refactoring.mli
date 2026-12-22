(** Translate checked locations and all-or-nothing, versioned edits. *)

open Lsp.Types

val versioned : ClientCapabilities.t -> bool
(** Whether the client supports versioned document changes. *)

val quick_fixes : ClientCapabilities.t -> bool
(** Whether a quick fix can be sent as a literal action with a versioned edit.
*)

val references :
  include_declaration:bool ->
  offset:int ->
  Analysis.Refactor.t ->
  Location.t list option
(** Only real source locations, never paths inside the compiler. *)

val prepare : offset:int -> Analysis.Refactor.t -> PrepareRenameResult.t option
(** Select the exact token for an editable name. *)

val rename :
  documents:Documents.t ->
  name:string ->
  offset:int ->
  Analysis.Refactor.t ->
  (WorkspaceEdit.t, string) result option
(** Return one checked edit or the reason the rename cannot be performed. *)

val actions :
  documents:Documents.t ->
  selection:Common.Location.span ->
  Analysis.Refactor.t ->
  CodeActionResult.t
(** Compute fixes from the current check, not from client-supplied diagnostics.
*)
