(** A check independent of the layout and token stream. *)

val equal : Frontend.Ast.program -> Frontend.Ast.program -> bool
(** Structural equality of the two parses, disregarding source locations only.
*)
