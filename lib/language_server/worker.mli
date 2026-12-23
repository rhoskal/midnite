(** One background checker per initialized session. The protocol domain owns
    document synchronization and interactive requests. *)

type t

val with_worker :
  ?sources:Editor.Analysis.library_sources ->
  library:(string * string) list ->
  files:Frontend.Loader.files ->
  project:(string -> (string list, string) result) ->
  client:Lsp.Types.ClientCapabilities.t ->
  publish:(Jsonrpc.Notification.t -> unit) ->
  on_failure:(exn -> unit) ->
  (t -> 'a) ->
  'a
(** Run the session, cancelling and joining the checker on every exit path.
    [publish] and [on_failure] run on the worker domain. Serialize publications
    with other output. Report an unexpected exception immediately, not at join.
*)

val document :
  t -> documents:Documents.t -> Documents.event * Documents.document -> unit
(** Report a synchronized buffer event. *)

val watched : t -> documents:Documents.t -> Lsp.Types.FileEvent.t list -> unit
(** Report a batch of disk changes. *)

val query :
  t ->
  id:Jsonrpc.Id.t ->
  path:string ->
  offset:int ->
  ([ `Cancelled | `Resolved of Checks.resolution option ] -> unit) ->
  unit
(** Answer immediately or once the scheduled check completes. The callback can
    run on either domain. A superseding edit gives an empty answer. *)

val assist :
  t ->
  documents:Documents.t ->
  id:Jsonrpc.Id.t ->
  path:string ->
  offset:int ->
  ([ `Cancelled | `Resolved of Editor.Assist.t option ] -> unit) ->
  unit
(** Inspect a possibly incomplete expression on the checker domain using the
    synchronized buffers. Supersession and cancellation are as for {!query}. *)

val refactor :
  ?warning:Lsp.Types.Range.t ->
  t ->
  documents:Documents.t ->
  id:Jsonrpc.Id.t ->
  path:string ->
  offset:int ->
  run:(Editor.Refactor.t -> 'a option) ->
  ([ `Cancelled | `Resolved of 'a option ] -> unit) ->
  unit
(** Inspect only the current checked source on the worker. [run] must not use
    the document text zippers, which belong to the protocol domain. Supply
    [warning] for a quick fix to skip requests on known clean ranges. *)

val cancel_query : t -> Jsonrpc.Id.t -> unit
(** Cancel a waiting request without cancelling the shared check. *)

val cancel : t -> unit
(** Stop scheduling and publishing before replying to shutdown. *)
