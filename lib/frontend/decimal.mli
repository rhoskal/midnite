(** Exact source values of [Dec]. No binary floating-point conversion or
    arbitrary-precision exponentiation is needed to check a literal. *)

type t
(** A signed 128-bit count of ticks of 10⁻¹⁸. *)

val ticks : t -> string
(** Signed decimal digits without leading zeros, suitable for a backend. *)

val to_string : t -> string
(** The value with a decimal point and at least one fractional digit. *)

val of_int : int64 -> t
(** The same whole number. Every [Int] fits. *)

val min_value : t
val max_value : t

type error = Precision | Overflow | Min_magnitude

val literal : mantissa:string -> exponent:string -> (t, error) result
(** [mantissa] is nonnegative with a point between digits, [exponent] is empty
    or digits with an optional leading minus. The lexer has checked the syntax
    and removed underscores. [Min_magnitude] only fits after a prefix minus. *)
