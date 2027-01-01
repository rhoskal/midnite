open Common
open Frontend

type ty =
  | Int
  | Dec
  | Float
  | String
  | Char
  | Bytes
  | Named of string * ty list
  | Function of ty list * string list * ty
  | Variable of string

type constructor_declaration = {
  name : string;
  fields : string list;
  arguments : ty list;
}

type equality =
  | Derived of (string * Types.need) list
  | Implemented of Ast.implementation

type type_declaration = {
  name : string;
  parameters : string list;
  invariant_parameters : string list;
  equality : equality option;
  constructors : constructor_declaration list;
  declared_at : Location.t;
}

type need = Types.need = Eq | Comparable | Custom of string

type import = {
  module_name : string;
  called : string;
  values : string list;
  constructors : string list;
}

type implementation = {
  declaration : Ast.implementation;
  binding : string;
  public_on : string option;
}

type value_type = {
  typ : ty;
  params : Ast.param list option;
  constraints : (string * need) list;
  effect_bounds : (string * string list) list;
}

type occurrence = {
  name : string Ast.located;
  definition : Location.t;
  shorthand : Location.t option;
  value : value_type option;
}

type file = {
  occurrences : occurrence list;
  syntax : Ast.program option;
  name : string option;
  standard : bool;
  imports : import list;
  exposed : string list option;
  listed : Ast.exposed list option;
  module_doc : Ast.doc option;
  docs : (string * Ast.doc) list;
  type_declarations : type_declaration list;
  effect_declarations : Ast.effect_decl list;
  capabilities : Ast.capability list;
  implementations : implementation list;
  equalities : Equality.t list;
  core : Core.t;
  foreign : Ast.foreign_decl list;
  functions : Ast.decl list;
  values : Ast.decl list;
  bindings : (string * value_type) list;
}

let main_type file =
  Option.map (fun v -> v.typ) (List.assoc_opt "main" file.bindings)

let providers (checked : file) =
  List.filter_map
    (fun impl ->
      Option.map (fun name -> (impl, name)) impl.declaration.provider)
    checked.implementations

type printed_constructor = {
  carried : string;
  written : string;
  fields : string list;
  arguments : ty list;
}

type test_display = By_name | As_a_whole | By_parts

type printed_type = {
  written : string;
  test_display : test_display;
  type_parameters : string list;
  built_by : printed_constructor list;
}

type action = { main_at : Location.t; requires : (string * string) list }

type test = {
  suite : string;
  runs : string;
  written_at : Location.t;
  payload : ty;
}

(* A check can mention a type declared by the suite itself. Its name belongs
   in the public interface, but only directly listed values are tests. *)
let test_names (header : Ast.header) =
  List.filter_map
    (function Ast.ExposedValue name -> Some name | ExposedUpper _ -> None)
    header.exposing

let test_id test = test.suite ^ "." ^ test.runs

type program = {
  dependencies : file list;
  entry : file;
  tests : test list;
  action : action option;
  printed : printed_type list;
}

let files program = program.dependencies @ [ program.entry ]

type example_check =
  | Is_true of string
  | Are_equal of {
      left : string;
      right : string;
      equal : string;
      compared : ty;
    }

type example = { written_at : Location.t; check : example_check }

type examples = {
  of_module : string;
  file : file;
  each : example list;
  printed : printed_type list;
}
