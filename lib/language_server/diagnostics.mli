(** Push compiler diagnostics and lint warnings to one language client. *)

type findings
(** One entry's contribution, possibly on other files. No checked program or
    sources are retained. *)

val findings :
  client:Lsp.Types.ClientCapabilities.t -> Editor.Analysis.t -> findings
(** Convert spans using the sources captured by this check. *)

val has_warning : findings -> path:string -> range:Lsp.Types.Range.t -> bool
(** Whether a selection touches a warning for this source. *)

val warning :
  Lsp.Types.Range.t -> Semantics.Lint.finding -> Lsp.Types.Diagnostic.t
(** Present the same structured finding on a publication and a quick fix. *)

type t
(** The last nonempty publications by client URI. *)

val empty : t

val publish :
  client:Lsp.Types.ClientCapabilities.t ->
  documents:Documents.t ->
  findings list ->
  t ->
  t * Jsonrpc.Notification.t list
(** Merge all current contributions. Return only the changed publications,
    including empty lists for resolved problems. *)
