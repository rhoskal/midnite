(** A qualified formula composes exact arithmetic with local fallible bindings.
    It gives one [Result], even for a single operand or a negation. *)

type domain = Decimal | Rational | Wide

open Frontend.Ast

type expansion = private {
  body : expr;
  operators : (expr * expr) list;
      (** Each generated callee paired with the operator expression it stands
          for, for source types and diagnostics. *)
  depth : int;  (** Keeps nested temporary bindings distinct. *)
}

val expand :
  enclosing:expansion option -> domain -> string located -> expr -> expansion
(** [expand ~enclosing domain qualifier formula] expands only the connected
    arithmetic operators at the head of [formula]. A call's arguments and the
    integer exponent of an exact power are ordinary expressions. The returned
    tree uses each original operand once, in source order. *)
