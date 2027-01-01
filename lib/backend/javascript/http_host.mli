(** Source of the transport and admission control for the managed runner. Kept
    as JavaScript so the host protocol can be tested independently of code
    generation. Never linked into a built Midnite module. *)

val source : string
(** The scoped serving driver and the HTTP/1.1 adapter. *)
