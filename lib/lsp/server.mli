(** A single language server session over a pair of byte streams. *)

type termination =
  | Normal  (** The client shut down the server or closed its input. *)
  | Exit_without_shutdown  (** The protocol requires exit status 1. *)

val run :
  library:(string * string) list ->
  files:Frontend.Loader.files ->
  input:in_channel ->
  output:out_channel ->
  (termination, string) result
(** Synchronize documents until exit or EOF. Hover and definition requests can
    wait for the current check without delaying document symbols or formatting.
    One background domain checks programs using [library] and [files] and is
    joined before returning. The [standardLibrarySources] initialization option
    selects a separate library source tree for compiler development. Only framed
    JSON-RPC messages go to [output]. The caller owns both channels. *)
