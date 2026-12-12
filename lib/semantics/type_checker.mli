(** Type checker.

    Checks a parsed program, works out the type of everything in it and reports
    the first problem it finds. Type annotations are optional: what a program
    leaves out is inferred, with the unification in {!Types}.

    How inference is arranged:

    - A [fun] is generic in whatever its definition leaves open, wherever it is
      declared: [fun identity(x) = x] works for every type. Its type comes from
      its own definition and never from its callers.
    - Nothing else is generic. A value has one type, and so does a parameter
      inside the function it belongs to.
    - A type variable in a signature, such as the [a] in [fun f(x : a) : a], is
      a promise that the function works for every type. The body is checked
      against it and cannot treat it as any type in particular. Only the
      signature of a [fun] introduces a type variable; it stays in scope through
      that function's body.
    - Top-level declarations can refer to each other in any order. They are
      checked after the declarations they mention, and [fun]s that call each
      other are checked together and become generic together. A [fun] whose
      signature leaves nothing out has its type before anything is checked.
    - The definition of a top-level value has to settle its whole type. A local
      value can leave part of it to the rest of the declaration it is in.
    - A comparison has to know what it compares by the end of the declaration it
      is written in: two [Int]s or two [Float]s for [<] and its relatives, two
      values of one type that is not a function type for [==] and [/=]. There
      are no generic comparisons.

    Rules that do not depend on inference:

    - Inside a [let] block, each declaration can use the ones above it, and a
      [fun] can call itself.
    - A name cannot be redefined while an earlier definition of it is still in
      scope (no shadowing). That includes the parameters of an [fn].
    - A function is a value: a [fun], an [fn] or a built-in function can be
      passed, returned and bound, and anything of a function type can be called.
    - A top-level value cannot be defined in terms of itself, and a mention
      inside an [fn] counts.
    - The built-in functions are in scope everywhere, so their names cannot be
      redefined either.
    - The file must define a value named [main], and it cannot be a function. *)

open Common
open Frontend

(** A type, as it is written in source. *)
type ty =
  | Int
  | Float
  | Bool
  | Function of ty list * ty
      (** The parameter types, then the result type: [(Int, Float) -> Bool]. *)
  | Variable of string
      (** A type variable of a generic function, such as the [a] in [(a) -> a].
          It has the name it was given in the signature, or else a letter. *)

val string_of_ty : ty -> string
(** [string_of_ty ty] is the type as written in source, e.g. ["Int"] or
    ["(a) -> Int"]. *)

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
  types : (string * ty) list;
      (** The type of every top-level declaration, in source order. Only the
          type of a [fun] can have variables in it. *)
  main_type : ty;
      (** The type of [main], which is never a function type and has no
          variables. *)
}
(** A program that passed type checking. *)

val check : Ast.program -> (checked, Diagnostics.t) result
(** [check program] type checks a whole file. *)

val signatures : checked -> string list
(** [signatures checked] is every top-level declaration as it would be written
    with all of its annotations, without its definition and in source order:
    ["fun twice(f : (a) -> a, x : a) : a"] for a function and ["main : Int"] for
    a value. *)
