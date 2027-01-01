(** Scheduling and reuse of whole-entry diagnostics in one LSP session. *)

type t

val create : ?sources:Editor.Analysis.library_sources -> unit -> t
(** Start with no publications. When supplied, [sources] selects one additional
    entry for the library while any of its source files are open. *)

val document :
  documents:Documents.t -> Documents.event * Documents.document -> t -> t
(** Invalidate an entry and callers after accepting a buffer event. Supply the
    documents after synchronization, including after a close. *)

val watched : documents:Documents.t -> Lsp.Types.FileEvent.t list -> t -> t
(** Invalidate entries affected by external file changes, unless shadowed by
    open documents. Creation and deletion can also affect directory lookups. *)

val may_fix : t -> path:string -> range:Lsp.Types.Range.t -> bool
(** Skip automatic code-action requests when a current check proves there are no
    warnings here. Never use this test as evidence for an edit. *)

type resolution = {
  occurrence : Editor.Analysis.occurrence;
  target : Lsp.Types.Location.t option;
}
(** The name or literal, and its definition if it has one with a file URI. *)

val resolve :
  t -> path:string -> offset:int -> [ `Resolved of resolution option | `Pending ]
(** An answer from the current check only. [`Pending] means this entry is
    scheduled and the caller can wait for the current generation to finish. *)

type job
type plan = Idle | Debounce of job | Ready of job

val next : t -> plan
(** At most one pending batch. Wait for a typing pause on [Debounce]; another
    input replaces this plan even if the old job has already started. *)

val current : t -> job -> bool
(** Whether every input still belongs to the scheduled generation. *)

type completion

val run :
  library:(string * string) list ->
  files:Frontend.Loader.files ->
  client:Lsp.Types.ClientCapabilities.t ->
  cancelled:(unit -> bool) ->
  job ->
  completion option
(** Run outside the protocol loop. Stop between entries if superseded. *)

val finish :
  client:Lsp.Types.ClientCapabilities.t ->
  t ->
  completion ->
  t * Jsonrpc.Notification.t list
(** Accept the entire batch or nothing. An obsolete completion cannot publish,
    clear, replace newer work or change the recorded dependencies. *)
