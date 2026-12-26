(** The logical owner of a package, independent of a checkout, mirror, selected
    version or import spelling. Authority labels distinguish sources; they are
    not endpoints or proof of a publisher's identity. *)

type t = private { authority : string option; scope : string; name : string }
(** [None] is the unnamed local workspace, never a wildcard. *)

val valid_part : string -> bool
(** A lowercase ASCII letter, then lowercase letters, digits or hyphens. *)

val of_string : ?from:t -> string -> t option
(** Parse [scope/name] or [authority:scope/name]. An unqualified request stays
    at the authority of [from], or in the local workspace when omitted. This
    neither searches for an authority nor authorises the request. *)

val scoped : t -> string
(** The [scope/name] declared by a package, regardless of its source. *)

val to_string : t -> string
(** Unambiguous within a workspace or selection. Includes a named authority. *)
