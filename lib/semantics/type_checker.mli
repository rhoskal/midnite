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
    - A comparison works on two values of one type: an [Int] or a [Float] for
      [<] and its relatives, and for [==] and [/=] any type that holds no
      function. Where the type is known by the end of the declaration the
      comparison is written in, that is all there is to it.
    - Where a [fun] leaves that type open, the comparison becomes a constraint
      on a type variable of the function, [Eq] or [Comparable], and every use of
      the function has to give it a type that meets the constraint. A type
      variable that is written in a signature has only the constraint that the
      [where] clause of that signature states.
    - A constraint is always on a type variable that the type of the function
      mentions, so each use decides what it stands for. A comparison, or a use
      of a function with a constraint, whose type nothing settles and no
      function is generic in is an error.

    Types and matching:

    - A [type] declaration introduces a type and its constructors. The types of
      a file can mention each other in any order, and a constructor belongs to
      one type. [Bool] is such a type, declared before the file starts.
    - [List] is another, with two constructors that have no names: the empty
      list, and an element in front of a list. A list literal, [::] and the
      patterns for lists are those constructors under their own syntax, so a
      list is checked, compared and covered the way a declared type is.
    - [String] is not: like [Int] and [Float] it is a type that no declaration
      could describe. A [String] can be tested for being equal and has no order.
    - A constructor is generic in the parameters of its type, like a [fun]: each
      use of [None] or of [Some] gets its own copy of the type.
    - A pattern says what type it matches, so it settles the type of the value
      it takes apart. The names in it are new names, each with one type, and the
      branches of a [match] must all have the type of the first.
    - A [match] has to cover every value, and each branch has to be reachable;
      {!Coverage} decides both.
    - Two values of a declared type can be tested for being equal unless the
      type carries a function, directly or through another type. Two lists can
      be when their elements can, and no list has an order.

    Rules that do not depend on inference:

    - Inside a [let] block, each declaration can use the ones above it, and a
      [fun] can call itself.
    - A name cannot be redefined while an earlier definition of it is still in
      scope (no shadowing). That includes the parameters of an [fn] and the
      names in a pattern. A parameter written [_] names nothing.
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
  | String
  | Named of string * ty list
      (** A declared type with the types it is applied to: [Bool], [Shape],
          [Option(Int)]. A list is one of these: [List(Int)]. *)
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
  | Int_to_string  (** [int_to_string : (Int) -> String], in digits *)
  | Float_to_string
      (** [float_to_string : (Float) -> String], the way a [Float] is printed *)

val builtin : string -> builtin option
(** [builtin name] is the built-in function called [name], if there is one. *)

(** A constraint: what a function asks of a type that it leaves open. *)
type need = Types.need =
  | Eq  (** Two values of the type can be tested for being equal. *)
  | Comparable  (** The values of the type have an order. *)

type type_declaration = {
  name : string;
  parameters : string list;  (** The type variables it takes. *)
  constructors : (string * ty list) list;
      (** Each constructor with the types of its arguments, in the order they
          are declared. A parameter of the type is a [Variable]. *)
  declared_at : Location.t;
}
(** A [type] declaration of the program. *)

type checked = {
  type_declarations : type_declaration list;
      (** The types the program declares, in source order. The built-in [Bool]
          and [List] are not among them. *)
  functions : Ast.decl list;  (** Top-level functions, in source order. *)
  values : Ast.decl list;
      (** Top-level values, ordered so that each one comes after every value its
          definition needs, directly or through the functions it calls. *)
  types : (string * ty) list;
      (** The type of every top-level declaration, in source order. Only the
          type of a [fun] can have variables in it. *)
  constraints : (string * (string * need) list) list;
      (** The top-level functions that ask something of their type variables, in
          source order. Each comes with those variables, by the names they have
          in its type and in the order they first appear there, and with what is
          asked of each. *)
  main_type : ty;
      (** The type of [main], which is never a function type and has no
          variables. *)
  structural_equalities : Location.t list;
      (** The location of every [==] and [/=] expression that compares two
          values of a declared type other than [Bool], two lists, or two values
          of a type that its function leaves open, which can be either when the
          program runs. Those values are equal when they are built the same way,
          which a backend has to work out. *)
}
(** A program that passed type checking. *)

val check : Ast.program -> (checked, Diagnostics.t) result
(** [check program] type checks a whole file. *)

val signatures : checked -> string list
(** [signatures checked] is every top-level declaration as it would be written
    with all of its annotations, without its definition and in source order:
    ["fun twice(f : (a) -> a, x : a) : a"] for a function, ["main : Int"] for a
    value, and a type declaration whole, on one line:
    ["type Option(a) = Some(a) | None"]. A function that has constraints ends
    with them: ["fun max(a : t, b : t) : t where t : Comparable"]. *)
