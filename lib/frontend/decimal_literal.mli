(** Exact source constants. The spelling determines the value before type
    checking, independently of the backend's floating-point arithmetic. *)

type t = private { negative : bool; digits : string; places : int }
(** The magnitude is [digits] times ten to the power [-places]. No leading zeros
    or redundant fractional zeros; zero is positive with no places. *)

val read : string -> (t, string) result
(** [read spelling] takes the lexer's well-formed unsigned decimal spelling
    (point required, optional lowercase exponent, no separators). Rejects values
    outside the bounds of [Decimal], never rounding them. *)

val negate : t -> t
(** Negate a literal, leaving zero unchanged. *)

val to_string : t -> string
(** Canonical source spelling, always with a point and without an exponent. *)
