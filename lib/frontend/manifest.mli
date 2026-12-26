(** The TOML values understood by a local package manifest. Otoml decides syntax
    and values. A source index supplies locations for diagnostics. *)

open Common

type t = private {
  key : Location.t;  (** The field name, or the header for a table. *)
  at : Location.t;  (** The value, including quotes for a string. *)
  value : value;
}

and value =
  | Table of (string * t) list
  | Array of t list
  | Text of string
  | Other

val parse : filename:string -> string -> t
(** Parse the original bytes. Invalid syntax, duplicate keys and conversion
    failures raise [Diagnostics.Error] at the manifest, not the importing file.
*)
