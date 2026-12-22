(** One background checker per initialized session. The protocol domain owns
    document synchronization and interactive requests. *)

type t

val with_worker :
  ?sources:Analysis.library_sources ->
  library:(string * string) list ->
  files:Frontend.Loader.files ->
  client:Lsp.Types.ClientCapabilities.t ->
  publish:(Jsonrpc.Notification.t -> unit) ->
  (t -> 'a) ->
  'a
(** Run the session, cancelling and joining the checker on every exit path.
    [publish] runs on the worker domain; serialize it with other output. *)

val document :
  t -> documents:Documents.t -> Documents.event * Documents.document -> unit
(** Report a synchronized buffer event. *)

val watched : t -> documents:Documents.t -> Lsp.Types.FileEvent.t list -> unit
(** Report a batch of disk changes. *)

val cancel : t -> unit
(** Stop scheduling and publishing before replying to shutdown. *)
