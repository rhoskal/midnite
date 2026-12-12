(** Type checker.

    Checks a parsed program and reports the first problem it finds. For now
    every [fun] must annotate its parameters and its return type, so checking
    works bottom-up: the type of each expression follows from the types of its
    parts, with no inference engine.

    The one thing that travels the other way is the type a context expects. It
    gives a type to a parameter that an [fn] leaves unannotated, and it comes
    from the parameter of the function being called, the return type of the
    enclosing [fun], or the annotation of the value being defined. It passes
    through the branches of an [if], the body of a [let] and the body of an
    enclosing [fn], and through nothing else.

    Rules worth knowing:

    - Top-level declarations can refer to each other in any order.
    - Inside a [let] block, each declaration can use the ones above it, and a
      [fun] can call itself.
    - A name cannot be redefined while an earlier definition of it is still in
      scope (no shadowing). That includes the parameters of an [fn].
    - A function is a value: a [fun], an [fn] or a built-in function can be
      passed, returned and bound, and anything of a function type can be called.
    - Two functions cannot be compared with [==] or [/=].
    - A top-level value cannot be defined in terms of itself, and a mention
      inside an [fn] counts.
    - The built-in functions are in scope everywhere, so their names cannot be
      redefined either.
    - The file must define a value named [main], and it cannot be a function. *)

open Common
open Frontend

(** The types that exist so far. *)
type ty =
  | Int
  | Float
  | Bool
  | Function of ty list * ty
      (** The parameter types, then the result type: [(Int, Float) -> Bool]. *)

val string_of_ty : ty -> string
(** [string_of_ty ty] is the type as written in source, e.g. ["Int"] or
    ["(Int) -> Int"]. *)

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
  main_type : ty;  (** The type of [main], which is never a function type. *)
}
(** A program that passed type checking. *)

val check : Ast.program -> (checked, Diagnostics.t) result
(** [check program] type checks a whole file. *)
