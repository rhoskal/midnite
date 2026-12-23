(** Authority to bind one exact local endpoint, independent of the filesystem
    and of any outbound access. Parsing and authorization do no I/O. *)

type t
(** A canonical numeric IPv4 address and port. *)

val parse : string -> t option
(** [parse "127.0.0.1:8080"] accepts decimal octets and a decimal port from 1 to
    65535. No alternate spellings, wildcards, multicast, names or paths. Only
    [127.0.0.1:0] may request an OS-selected port. *)

val to_string : t -> string
(** The exact spelling accepted by {!parse}. *)

type error = Invalid | Denied

val authorize : t list -> string -> (t, error) result
(** [authorize grants request] returns the endpoint to bind. An ephemeral grant
    never authorizes a request for a specific port, or vice versa. *)
