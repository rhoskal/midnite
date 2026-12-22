(** A single language server session over a pair of byte streams. *)

type termination =
  | Normal  (** The client shut down the server or closed its input. *)
  | Exit_without_shutdown  (** The protocol requires exit status 1. *)

val run : input:in_channel -> output:out_channel -> (termination, string) result
(** [run ~input ~output] processes messages in order until exit or EOF. Only
    framed JSON-RPC messages go to [output]. The caller owns both channels. *)
