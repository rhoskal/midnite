(** Blocking LSP framing. Channels remain owned by the caller. *)

val read : in_channel -> Jsonrpc.Packet.t option
(** Read one packet, or [None] at EOF. *)

val write : out_channel -> Jsonrpc.Packet.t -> unit
(** Write one whole packet and flush before waiting for more input. *)
