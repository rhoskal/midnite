(** Literal values after inference. The same resolution applies in a pattern and
    an expression. No backend has to parse a source number. *)

open Frontend

type t =
  | Int of Z.t
  | Rational of Q.t
  | Float of float
  | Generic of {
      parameter : int;
      integer : Z.t option;
      rational : Q.t;
      float : float option;
    }
      (** The representation parameter selects one of the possible values. A
          decimal has no [integer] case. An integer that would round has no
          [float] case. Every literal has an exact [rational] case. *)
  | Char of Uchar.t
  | String of string

val requirement : Ast.number -> Types.need
(** [Numeric] for an ordinary integer, [Exact] for one that cannot be a [Float],
    and [Fractional] for a literal with a decimal point. *)

val number : Ast.number Ast.located -> Evidence.argument -> t
(** Resolve a numeric literal with a known representation or a parameter of the
    enclosing generic function. *)

val negate : t -> t
(** Apply the sign of a numeric literal, preserving floating negative zero. *)

val pattern_key : Types.t -> Ast.number Ast.located -> Q.t
(** A canonical key for coverage, using the resolved type. For a generic pattern
    keep the exact value: two distinct values that round together can still be
    distinguished by an exact instantiation. *)
