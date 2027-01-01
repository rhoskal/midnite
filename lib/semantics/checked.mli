(** The result of checking, independent of inference state. Signatures use the
    source file's spelling. For execution use {!Core} identities. *)

open Common
open Frontend

(** A type, as it is written in source. *)
type ty =
  | Int
  | Dec
  | Float
  | String
  | Char
  | Bytes
  | Named of string * ty list
      (** A declared type with the types it is applied to: [Bool], [Shape],
          [Option<Int>]. A list is one of these: [List<Int>]. *)
  | Function of ty list * string list * ty
      (** The parameter types, invocation requirements and result type, as in
          [(Int, Float) uses e -> Bool]. An empty list means pure. *)
  | Variable of string
      (** A type variable of a generic function, such as the [a] in [(a) -> a].
          It has the name it was given in the signature, or else a letter. *)

(** A constraint: what a function asks of a type that it leaves open. *)
type need = Types.need =
  | Eq  (** Two values of the type can be tested for being equal. *)
  | Comparable  (** The values of the type have an order. *)
  | Custom of string  (** A constraint declared in Midnite. *)

type constructor_declaration = {
  name : string;
  fields : string list;
      (** The names of its data, in the order they are declared, and none for a
          constructor that does not name its data. *)
  arguments : ty list;
      (** The types of its data, in the order they are declared. A parameter of
          the type is a [Variable]. *)
}
(** A constructor of a [type] declaration. *)

type equality =
  | Derived of (string * need) list
      (** Inferred prerequisites, possibly none. *)
  | Implemented of Ast.implementation
      (** A written promise, with or without a function. *)

type type_declaration = {
  name : string;
  parameters : string list;  (** The type variables it takes. *)
  invariant_parameters : string list;
      (** For these arguments, callback requirements must fit both ways, even
          when the constructors are hidden. *)
  equality : equality option;  (** The type's equality rule, if any. *)
  constructors : constructor_declaration list;
      (** In the order they are declared. *)
  declared_at : Location.t;
}
(** A [type] declaration of the program. *)

type import = {
  module_name : string;
      (** The module that the file imports, by default or because it says so:
          its own name, with its dots if it has any. *)
  called : string;
      (** What the file calls the module, and writes in front of a name of it:
          the name that [as] gives it, and otherwise the module's own. *)
  values : string list;
      (** The values, functions and operations that the file writes without the
          module's name in front. These include the operations of each group its
          import lists with [(..)]. *)
  constructors : string list;
      (** The constructors of the module that the file writes that way: those of
          the types its import lists with [(..)]. *)
}
(** An import of a file. *)

type implementation = {
  declaration : Ast.implementation;
  binding : string;  (** Internal name for the specialized function. *)
  public_on : string option;
}
(** A checked implementation. A public one accompanies the type or constraint
    named by [public_on]; the implementing function can itself be private. *)

type value_type = {
  typ : ty;
  params : Ast.param list option;
      (** The declared parameters of a directly named function or operation. *)
  constraints : (string * need) list;
      (** Constraints on variables left open at this use. *)
  effect_bounds : (string * string list) list;
      (** Bounds on the effect variables of this use. *)
}
(** A binding or a use at the type inferred for it, in the names of this file.
*)

type occurrence = {
  name : string Ast.located;  (** Just the name, without the qualifier. *)
  definition : Location.t;
      (** The declaration token in the defining file, never the import. *)
  shorthand : Location.t option;
      (** In [~x] or a named field written as [Box(x)], the declaration of the
          label in addition to the binding of [x] itself. *)
  value : value_type option;
      (** The type at this use after inference, for a term or a binding. *)
}
(** A resolved name. The definition location identifies the same binding across
    uses, including when an import gives the module another name. *)

type file = {
  occurrences : occurrence list;
      (** Resolved names when requested by the editor, empty otherwise. *)
  syntax : Ast.program option;
      (** The input with its original declaration and import sites. Only the
          synthetic file made from doc examples has no syntax of its own. *)
  name : string option;
      (** The name of the module, or [None] for a file without a header. *)
  standard : bool;  (** Whether it is a file of the standard library. *)
  imports : import list;
      (** One for each module, the ones the file has by default first and then
          in the order the file writes them. *)
  exposed : string list option;
      (** The values and functions a header exposes, including the constructors
          and functions of the types, groups and constraints it lists with
          [(..)]. [None] for a file without a header, of which nothing is
          hidden. *)
  listed : Ast.exposed list option;
      (** What the header lists, types, constraints and groups included, as it
          writes it and in its order. [None] for a file without a header. *)
  module_doc : Ast.doc option;
      (** The doc comment of the module, which stands above its header. A file
          without a header has none. *)
  docs : (string * Ast.doc) list;
      (** The doc comment of every top-level declaration that has one, by the
          name it declares and in source order: types, effect groups,
          operations, constraints, foreign functions, functions and values,
          exposed or not. No type depends on a doc comment; it is here so that
          whoever has the program has the doc of every name in it, a name of the
          standard library included. *)
  type_declarations : type_declaration list;
      (** The types the file declares, in source order. The built-in [Bool] and
          [List] are not among them. *)
  effect_declarations : Ast.effect_decl list;
      (** The effect groups of this file. Each operation in a group is a
          function with a complete signature, but no implementation. *)
  capabilities : Ast.capability list;
      (** The constraints declared by this file. Each member is a function with
          a constraint on its one type variable. *)
  implementations : implementation list;
      (** The implementations declared by this file, in source order. *)
  equalities : Equality.t list;
      (** Field comparisons for each type with structural equality. *)
  core : Core.t;
      (** Resolved bindings, types, evidence, field positions and invocation
          contracts, independent of the editor's optional [occurrences]. *)
  foreign : Ast.foreign_decl list;
      (** The foreign functions the file declares, in source order. A backend
          supplies every one of them. *)
  functions : Ast.decl list;  (** Top-level functions, in source order. *)
  values : Ast.decl list;
      (** Top-level values, ordered so that each one comes after every value its
          definition needs, directly or through the functions it calls. *)
  bindings : (string * value_type) list;
      (** Every function, operation, constraint member, foreign function and
          value declared here, in source order. A signature names its type
          variables and effect parameters consistently across all its clauses.
      *)
}
(** A file that passed type checking. *)

val main_type : file -> ty option
(** The type of [main], if declared. It is concrete and never a function. *)

val providers : file -> (implementation * string Ast.located) list
(** The implementations supplied by named functions. All field-based
    implementations, requested or automatic, are in [file.equalities]. *)

type printed_constructor = {
  carried : string;
      (** The name it has in its own module, which is what a value built by it
          carries when the program runs. *)
  written : string;
      (** The way the entry writes it. A constructor that the entry cannot
          write, because its module keeps it private or is not imported there,
          is written with its module in front, under the name that the entry
          calls the module if it imports it. *)
  fields : string list;
      (** The names of its data, and none for a constructor that does not name
          its data. *)
  arguments : ty list;  (** The types of its data. *)
}
(** A constructor of a declared type, as [midnite run] needs it to print a
    value. *)

type test_display =
  | By_name  (** The representation is private to another module. *)
  | As_a_whole
      (** Visible here, but a field difference needn't imply inequality. *)
  | By_parts  (** Test diagnostics may identify a differing part. *)

type printed_type = {
  written : string;  (** The type, as the entry writes it. *)
  test_display : test_display;  (** How to report a failing equality test. *)
  type_parameters : string list;  (** The type variables it takes. *)
  built_by : printed_constructor list;  (** Each of its constructors. *)
}
(** A declared type of a program, as [midnite run] needs it to print a value. *)

type action = {
  main_at : Location.t;  (** Where the entry defines [main]. *)
  requires : (string * string) list;
      (** Each effect group the action needs, by its full name for the host and
          as the entry writes it for diagnostics. *)
}
(** What the host has to supply to run a command-line program. *)

type test = {
  suite : string;  (** The module that declares the test. *)
  runs : string;  (** The function to call, without arguments. *)
  written_at : Location.t;  (** Where the test returns its check. *)
  payload : ty;  (** The concrete type of the values in a [Test.Different]. *)
}
(** A checked test function. Like a documentation example it is pure; unlike an
    example it belongs to an ordinary module with its own imports. *)

val test_names : Ast.header -> string Ast.located list
(** The test names to check in a suite, in header order. Only values listed
    directly count, not types, effect groups, constraints or their members.
    Discovery uses the same names to narrow a search before checking. *)

val test_id : test -> string
(** The fully qualified Midnite name, for selection and diagnostics. *)

type program = {
  dependencies : file list;
      (** All imported modules, each after its own imports. *)
  entry : file;  (** The file the client asked to check. *)
  tests : test list;
      (** The tests of a suite entry, in header order. Empty for other entries.
          Importing a module never registers its tests. *)
  action : action option;
      (** [Some] only for a [main] of the entry whose type is the standard
          [Cli.Program] of an action returning [Cli.Exit]. A pure action has an
          empty list of requirements, not [None]. *)
  printed : printed_type list;
      (** Every declared type of every file, under the name that the entry has
          for it. No two have the same name. *)
}
(** A program that passed type checking. *)

val files : program -> file list
(** All files in dependency order, including the entry. *)

type example_check =
  | Is_true of string  (** Call the named function and check its [Bool]. *)
  | Are_equal of {
      left : string;
      right : string;
      equal : string;
      compared : ty;
    }
      (** For a top-level [==], call [left] and [right] once, in order. Use
          [equal] to compare the results at their common type [compared]. *)

type example = {
  written_at : Location.t;  (** Where it is written, in its doc comment. *)
  check : example_check;  (** What to evaluate in the file of examples. *)
}
(** An example of a doc comment that passed type checking. *)

type examples = {
  of_module : string;  (** The module whose doc comments they are in. *)
  file : file;
      (** The examples as a file of the program, for the backend to compile like
          any other: a script that nobody wrote, with the imports of an example
          and with the functions that each {!example} names. Such a name has a
          [$] in it, which no name of a program has. A module with no examples
          gives a file with nothing in it. *)
  each : example list;  (** The examples, in the order they were given. *)
  printed : printed_type list;
      (** Every declared type of the program, under the name that an example of
          this module has for it. *)
}
(** The examples of the doc comments of a module, once they passed type
    checking. *)
