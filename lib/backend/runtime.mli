(** JavaScript helpers that compiled programs rely on.

    A helper exists where JavaScript has no operator with the meaning Midnite
    needs: [Int] operations that must stay whole numbers and must fail rather
    than produce [NaN] or [Infinity], conversions from [Float] to [Int], and the
    test for two values of a declared type being equal. A module only includes
    the helpers it uses.

    Helper names start with [$], which cannot appear in a Midnite name. *)

type helper =
  | Div  (** [$div(a, b)]: [Int] division rounded down; fails on zero. *)
  | Mod  (** [$mod(a, b)]: the remainder that goes with [Div]. *)
  | Pow  (** [$pow(base, exponent)]: fails on a negative exponent. *)
  | To_int
      (** [$int(value)]: a whole [Float] as an [Int]; fails when it is not one,
          as for [NaN], an infinity, or a value too large to be exact. *)
  | Round  (** [$round(value)]: the nearest [Int], halves away from zero. *)
  | Equal
      (** [$equal(a, b)]: whether two values of one type are built the same way,
          all the way down. The type checker only allows it where nothing inside
          is a function. *)

val all : helper list
(** Every helper, in the order they are written to a module. *)

val name : helper -> string
(** [name helper] is the JavaScript name of the function. *)

val requires : helper -> helper list
(** [requires helper] is the other helpers that [helper] calls. *)

val source : helper -> string
(** [source helper] is the JavaScript function declaration. *)
