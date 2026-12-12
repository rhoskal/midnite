(** Type checker.

    Checks a parsed program, works out the type of everything in it and reports
    the first problem it finds. Type annotations are optional: what a program
    leaves out is inferred, with the unification in {!Types}.

    A program is one file or several:

    - The files are checked one at a time, each after the modules it imports. A
      module that has been checked offers the types of what its header exposes
      and nothing else, so no type is ever inferred across two files.
    - [import Shape] makes what [Shape] exposes available as [Shape.area],
      [Shape.Circle] and [Shape.Shape]. A name that the import lists after
      [exposing] is in scope on its own as well, and counts as a top-level name
      of the file: nothing in the file can define it again.
    - A type that a header lists without [(..)] keeps its constructors to its
      own file. Another file can name the type, pass its values along and
      compare them with [==], and can match one only with a name or [_].
    - Everything that a header exposes has to be usable without the rest of the
      file: the type of an exposed value, and the data of an exposed
      constructor, mention no type of the file that the header leaves out.
    - A module does not write its own name in front of its names, and a file
      does not use a module it has not imported.
    - A type is written the way the file being checked would write it,
      everywhere a type or a constructor is shown: [Shape] if the file declares
      it or lists it in an import, and [Shape.Shape] otherwise. So what a
      message shows can be written in that file, and two types never look alike.
    - The [main] of a module belongs to its file: no other module can use it.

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
    - A file without a header must define a value named [main]. A [main] cannot
      be a function, in whatever file it is. *)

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

type import = {
  module_name : string;  (** The module that the file imports. *)
  values : string list;
      (** The values and functions of the module that the file writes without
          the module's name in front: the ones its import lists. *)
  constructors : string list;
      (** The constructors of the module that the file writes that way: those of
          the types its import lists with [(..)]. *)
}
(** An import of a file. *)

type checked = {
  name : string option;
      (** The name of the module, or [None] for a file without a header. *)
  imports : import list;  (** In the order the file writes them. *)
  exposed : string list option;
      (** What the header exposes of the things that exist when the program
          runs: values, functions, and the constructors of the types it lists
          with [(..)]. [None] for a file without a header, of which nothing is
          hidden. *)
  type_declarations : type_declaration list;
      (** The types the file declares, in source order. The built-in [Bool] and
          [List] are not among them. *)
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
  main_type : ty option;
      (** The type of [main], which is never a function type and has no
          variables. A file with a header can do without a [main]; a file
          without one cannot. *)
  structural_equalities : Location.t list;
      (** The location of every [==] and [/=] expression that compares two
          values of a declared type other than [Bool], two lists, or two values
          of a type that its function leaves open, which can be either when the
          program runs. Those values are equal when they are built the same way,
          which a backend has to work out. *)
}
(** A file that passed type checking. Every type in it is named the way the file
    would write it. *)

type printed_type = {
  written : string;  (** The type, as the entry writes it. *)
  type_parameters : string list;  (** The type variables it takes. *)
  built_by : (string * string * ty list) list;
      (** Each of its constructors: the name it has in its own module, which is
          what a value built by it carries when the program runs, then the way
          the entry writes it, and the types of its arguments. A constructor
          that the entry cannot write, because its module keeps it private or is
          not imported there, is written with its module in front. *)
}
(** A declared type of a program, as [midnite run] needs it to print a value. *)

type program = {
  modules : checked list;
      (** The files of the program, each after the modules it imports. The entry
          is the last. *)
  printed : printed_type list;
      (** Every declared type of every file, under the name that the entry has
          for it. No two have the same name. *)
}
(** A program that passed type checking. *)

val check_program :
  ?runs:bool -> Ast.program list -> (program, Diagnostics.t) result
(** [check_program files] type checks a program. [files] are its files, each
    after the modules it imports and the entry last, which is the order
    {!Frontend.Loader.load} returns them in.

    [runs] says that the program is going to be run, and defaults to [false]. An
    entry with a header then has to define a [main] and list it. An entry
    without a header has to define one either way. *)

val check : Ast.program -> (checked, Diagnostics.t) result
(** [check file] type checks a program of one file. *)

val signatures : checked -> string list
(** [signatures checked] is every top-level declaration as it would be written
    with all of its annotations, without its definition and in source order:
    ["fun twice(f : (a) -> a, x : a) : a"] for a function, ["main : Int"] for a
    value, and a type declaration whole, on one line:
    ["type Option(a) = Some(a) | None"]. A function that has constraints ends
    with them: ["fun max(a : t, b : t) : t where t : Comparable"]. *)
