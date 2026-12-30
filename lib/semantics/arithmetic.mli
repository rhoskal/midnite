(** A qualified formula composes exact arithmetic with local fallible bindings.
    It gives one [Result], even for a single operand or a negation. *)

type domain = Integer | Decimal | Rational | Wide

open Frontend.Ast

type expansion = private {
  body : expr;
  operators : (expr * expr) list;
      (** Each generated callee paired with the operator expression it stands
          for, for source types and diagnostics. *)
  depth : int;  (** Keeps nested temporary bindings distinct. *)
  int_formula : (string * expr) option;
      (** The qualifier and source of the nearest Int formula, if any. *)
}

val expand :
  enclosing:expansion option -> domain -> string located -> expr -> expansion
(** [expand ~enclosing domain qualifier formula] expands only the connected
    arithmetic operators at the head of [formula]. A call's arguments are
    ordinary expressions, subject to {!check_closed}. An exponent is part of the
    formula only for [Integer]. The returned tree uses each original operand
    once, in source order. *)

val check_closed : expansion -> unit
(** After inference, reject ordinary integer operators written inside an Int
    formula, including those in arguments or exponents of nested formulas. Do
    not inspect the implementations of called functions. *)
