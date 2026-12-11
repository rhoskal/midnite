(** Type checker.

    Checks a parsed program and reports the first problem it finds. For now
    every function must annotate its parameters and its return type, so checking
    works bottom-up: the type of each expression follows from the types of its
    parts, with no inference engine.

    Rules worth knowing:

    - Top-level declarations can refer to each other in any order.
    - Inside a [let] block, each declaration can use the ones above it, and a
      [fun] can call itself.
    - A name cannot be redefined while an earlier definition of it is still in
      scope (no shadowing).
    - Functions are not values yet: a function name can only be called.
    - The built-in functions are in scope everywhere, so their names cannot be
      redefined either.
    - The file must define a value named [main]. *)

open Common
open Frontend

type ty = Int | Float | Bool  (** The types that exist so far. *)

val string_of_ty : ty -> string
(** [string_of_ty ty] is the type as written in source, e.g. ["Int"]. *)

(** The functions that exist without being declared. *)
type builtin =
  | To_float  (** [to_float : (Int) -> Float] *)
  | Round  (** [round : (Float) -> Int], halves away from zero *)
  | Floor  (** [floor : (Float) -> Int], towards negative infinity *)
  | Ceiling  (** [ceiling : (Float) -> Int], towards positive infinity *)
  | Truncate  (** [truncate : (Float) -> Int], towards zero *)

val builtin : string -> builtin option
(** [builtin name] is the built-in function called [name], if there is one. *)

type checked = {
  functions : Ast.decl list;  (** Top-level functions, in source order. *)
  values : Ast.decl list;
      (** Top-level values, ordered so that each one comes after every value its
          definition needs, directly or through the functions it calls. *)
  main_type : ty;  (** The type of [main]. *)
}
(** A program that passed type checking. *)

val check : Ast.program -> (checked, Diagnostics.t) result
(** [check program] type checks a whole file. *)
