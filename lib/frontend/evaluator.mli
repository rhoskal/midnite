(** Evaluator / interpreter for the AST.

    This module powers both direct evaluation and the REPL. It evaluates
    expressions down to runtime values and serves as the reference
    implementation for execution. *)

type value = VInt of int64  (** Runtime value of an expression. *)

val eval : Ast.expr -> value
(** [eval expr] evaluates an expression to a runtime [value].

    This is the main entry point of the evaluator. *)

val string_of_value : value -> string
(** [string_of_value v] converts a runtime value to a human-readable string.

    Intended for printing results in the REPL and in tests. *)
