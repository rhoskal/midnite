(** Formatter for AST expressions *)

val format_expr : Ast.expr -> string
(** [format_expr expr] returns a human-readable string representation of the
    expression. *)
