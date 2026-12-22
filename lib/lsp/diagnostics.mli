(** Push compiler diagnostics and lint warnings to one language client. *)

type t
(** The last nonempty publications by client URI. No source text is retained. *)

val empty : t

val refresh :
  library:(string * string) list ->
  files:Frontend.Loader.files ->
  client:Lsp.Types.ClientCapabilities.t ->
  documents:Documents.t ->
  t ->
  t * Jsonrpc.Notification.t list
(** Check the open Midnite entries against the same set of unsaved sources.
    Return the new publications and just the notifications needed to replace the
    previous ones, including empty lists for resolved problems. *)
