open Common

type 'a located = { location : Location.t; node : 'a }
type stability = Stable | Experimental
type deprecation = { version : string; message : string }
type doc_code = Examples | Display of string

type doc_part =
  | Prose of string located list
  | Code of {
      fence : string located;
      indentation : int;
      kind : doc_code;
      lines : string located list;
      closing : string located;
    }

type doc = {
  parts : doc_part list;
  stability : stability located option;
  since : string located option;
  deprecated : deprecation located option;
  location : Location.t;
}

type unary_op = Negate | Not

type binary_op =
  | Add
  | Sub
  | Mul
  | Div
  | IntDiv
  | Mod
  | Pow
  | Eq
  | NotEq
  | Lt
  | LtEq
  | Gt
  | GtEq
  | And
  | Or
  | Concat
  | Cons
  | Append

type qualified = { qualifier : string located; name : string located }

type constraint_name =
  | Constraint of string located
  | QualifiedConstraint of qualified

type requirement =
  | Group of string located
  | QualifiedGroup of qualified
  | EffectVariable of string located

type type_expr_node =
  | TypeName of string located * type_expr list
  | TypeQualified of qualified * type_expr list
  | TypeVariable of string
  | TypeFunction of type_expr list * requirement list * type_expr

and type_expr = type_expr_node located

type pattern_node =
  | PatternWildcard
  | PatternName of string located
  | PatternInt of int64
  | PatternString of string
  | PatternChar of Uchar.t
  | PatternPrefix of string * pattern
  | PatternList of pattern list
  | PatternCons of pattern * pattern
  | PatternConstructor of string located * pattern_argument list
  | PatternQualified of qualified * pattern_argument list

and pattern = pattern_node located

and pattern_argument =
  | PatternPositional of pattern
  | PatternField of string located * pattern

type expr_node =
  | Int of int64
  | Dec of Decimal.t
  | Float of float
  | String of string
  | Char of Uchar.t
  | List of expr list
  | Var of string located
  | Constructor of string located
  | QualifiedVar of qualified
  | QualifiedConstructor of qualified
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Call of expr * argument list
  | Pipe of {
      value : expr;
      callee : expr;
      arguments : argument list;
      call : Location.t;
    }
  | Access of expr * string located
  | Update of { constructor : expr; from : expr; changes : argument list }
  | If of expr * expr * expr
  | Let of local list * expr
  | Lambda of param list * expr
  | Match of { keyword : Location.t; subject : expr; branches : branch list }
  | Handle of {
      keyword : Location.t;
      target : expr;
      state : (string located * expr) option;
      branches : handler_branch list;
    }

and expr = expr_node located

and argument =
  | Positional of expr
  | Field of string located * expr
  | Named of string located * expr

and branch = { pattern : pattern; body : expr }

and handler_branch = {
  operation : expr;
  params : string located list;
  answer : expr;
}

and local =
  | Declared of decl
  | TakenApart of { pattern : pattern; body : expr }
  | Fallible of { pattern : pattern; arrow : Location.t; body : expr }

and decl_node =
  | Value of {
      doc : doc option;
      name : string located;
      annotation : type_expr option;
      body : expr;
    }
  | Function of {
      doc : doc option;
      name : string located;
      params : param list;
      uses : requirement list;
      return_type : type_expr option;
      constraints : constraint_decl list;
      body : expr;
    }

and decl = decl_node located

and constraint_decl =
  | TypeConstraint of {
      variable : string located;
      constraint_name : constraint_name;
    }
  | Fits of { variable : string located; allowance : requirement list located }

and param = {
  name : string located;
  annotation : type_expr option;
  named : bool;
}

type field_decl = { name : string located option; field_type : type_expr }

type constructor_decl = {
  name : string located;
  fields : field_decl list;
  location : Location.t;
}

type type_decl = {
  doc : doc option;
  name : string located;
  params : string located list;
  constructors : constructor_decl list;
  location : Location.t;
}

type exposed =
  | ExposedValue of string located
  | ExposedUpper of {
      name : string located;
      members : bool;
      location : Location.t;
    }

type header = {
  doc : doc option;
  module_name : string located;
  exposing : exposed list;
  location : Location.t;
}

type import = {
  module_name : string located;
  alias : string located option;
  exposing : exposed list;
  by_default : bool;
  location : Location.t;
}

type foreign_decl = {
  doc : doc option;
  keyword : Location.t;
  name : string located;
  params : param list;
  uses : requirement list;
  return_type : type_expr;
  constraints : constraint_decl list;
  location : Location.t;
}

type operation = {
  doc : doc option;
  name : string located;
  params : param list;
  return_type : type_expr;
  location : Location.t;
}

type effect_decl = {
  doc : doc option;
  name : string located;
  operations : operation list;
  location : Location.t;
}

type capability = {
  doc : doc option;
  name : string located;
  parameter : string located;
  member : operation;
  location : Location.t;
}

type implementation = {
  capability : constraint_name;
  target : type_expr;
  constraints : constraint_decl list;
  provider : string located option;
  location : Location.t;
}

type program = {
  header : header option;
  effects : effect_decl list;
  capabilities : capability list;
  implementations : implementation list;
  imports : import list;
  types : type_decl list;
  foreign : foreign_decl list;
  declarations : decl list;
  eof : Location.t;
}

type definition =
  | Type of type_decl
  | Effect of effect_decl
  | Capability of capability
  | Implementation of implementation
  | Foreign of foreign_decl
  | Term of decl

(* The parser preserves order within each kind. Merge those sorted runs,
   keeping the original nodes for lookups in the checked file. *)
let definitions (p : program) =
  let location = function
    | Type d -> d.location
    | Effect d -> d.location
    | Capability d -> d.location
    | Implementation d -> d.location
    | Foreign d -> d.location
    | Term d -> d.location
  in
  let compare a b =
    Int.compare (location a).span.start (location b).span.start
  in
  let add wrap xs rest = List.merge compare (List.map wrap xs) rest in
  []
  |> add (fun t -> Type t) p.types
  |> add (fun e -> Effect e) p.effects
  |> add (fun c -> Capability c) p.capabilities
  |> add (fun i -> Implementation i) p.implementations
  |> add (fun f -> Foreign f) p.foreign
  |> add (fun d -> Term d) p.declarations

let mk location node = { location; node }
let unary_op_symbol op = match op with Negate -> "-" | Not -> "not"

let binary_op_symbol op =
  match op with
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | IntDiv -> "div"
  | Mod -> "mod"
  | Pow -> "^"
  | Eq -> "=="
  | NotEq -> "/="
  | Lt -> "<"
  | LtEq -> "<="
  | Gt -> ">"
  | GtEq -> ">="
  | And -> "and"
  | Or -> "or"
  | Concat -> "<>"
  | Cons -> "::"
  | Append -> "++"

let is_value (decl : decl) =
  match decl.node with Value _ -> true | Function _ -> false

let decl_name (decl : decl) =
  match decl.node with Value { name; _ } | Function { name; _ } -> name

let decl_doc (decl : decl) =
  match decl.node with Value { doc; _ } | Function { doc; _ } -> doc

let decl_body (decl : decl) =
  match decl.node with Value { body; _ } | Function { body; _ } -> body

let local_body (local : local) =
  match local with
  | Declared decl -> decl_body decl
  | TakenApart { body; _ } | Fallible { body; _ } -> body

let argument_value (argument : argument) =
  match argument with
  | Positional value | Field (_, value) | Named (_, value) -> value

let call_arguments ?piped arguments =
  match piped with
  | None -> arguments
  | Some value -> Positional value :: arguments

let call_inputs (expr : expr) =
  let inputs ?piped callee arguments =
    Some (callee, List.map argument_value (call_arguments ?piped arguments))
  in
  match expr.node with
  | Call (callee, arguments) -> inputs callee arguments
  | Pipe { value; callee; arguments; _ } -> inputs ~piped:value callee arguments
  | _ -> None

let pattern_argument_value (argument : pattern_argument) =
  match argument with
  | PatternPositional pattern | PatternField (_, pattern) -> pattern

let field_names (constructor : constructor_decl) =
  List.filter_map
    (fun (field : field_decl) ->
      Option.map (fun (name : string located) -> name.node) field.name)
    constructor.fields

let children (expr : expr) : expr list =
  match expr.node with
  | Int _ | Dec _ | Float _ | String _ | Char _ | Var _ | Constructor _
  | QualifiedVar _ | QualifiedConstructor _ ->
      []
  | List elements -> elements
  | Unary (_, operand) -> [ operand ]
  | Binary (_, left, right) -> [ left; right ]
  | Call (callee, arguments) -> callee :: List.map argument_value arguments
  | Pipe { value; callee; arguments; _ } ->
      value :: callee :: List.map argument_value arguments
  | Access (value, _) -> [ value ]
  | Update { from; changes; _ } -> from :: List.map argument_value changes
  | If (condition, then_branch, else_branch) ->
      [ condition; then_branch; else_branch ]
  | Let (locals, body) -> List.map local_body locals @ [ body ]
  | Lambda (_, body) -> [ body ]
  | Match { subject; branches; _ } ->
      subject :: List.map (fun (branch : branch) -> branch.body) branches
  | Handle { target; state; branches; _ } -> (
      let answers = List.map (fun branch -> branch.answer) branches in
      match state with
      | None -> target :: answers
      | Some (_, initial) -> target :: initial :: answers)

let rec mentions name (expr : expr) =
  match expr.node with
  | Var other -> other.node = name
  | _ -> List.exists (mentions name) (children expr)

let unused = "_"
let is_predicate name = String.ends_with ~suffix:"?" name

let qualified_source (name : qualified) =
  Printf.sprintf "%s.%s" name.qualifier.node name.name.node

let constraint_source = function
  | Constraint name -> name
  | QualifiedConstraint name ->
      mk
        (Location.merge name.qualifier.location name.name.location)
        (qualified_source name)

let exposed_name (item : exposed) =
  match item with ExposedValue name | ExposedUpper { name; _ } -> name

let exposed_source (item : exposed) =
  match item with
  | ExposedValue name | ExposedUpper { name; members = false; _ } -> name.node
  | ExposedUpper { name; members = true; _ } -> name.node ^ "(..)"

(* A name applied to what it takes, the way a call is written. *)
let applied name arguments =
  match arguments with
  | [] -> name
  | _ -> Printf.sprintf "%s(%s)" name (String.concat ", " arguments)

(* A type applied to its arguments, between angle brackets. *)
let applied_type name arguments =
  match arguments with
  | [] -> name
  | _ -> Printf.sprintf "%s<%s>" name (String.concat ", " arguments)

let requirements_source requirements =
  let written = function
    | Group name | EffectVariable name -> name.node
    | QualifiedGroup name -> qualified_source name
  in
  String.concat ", " (List.map written requirements)

let uses_source = function
  | [] -> ""
  | requirements -> " uses " ^ requirements_source requirements

let rec type_expr_source (ty : type_expr) =
  match ty.node with
  | TypeName (name, arguments) ->
      applied_type name.node (List.map type_expr_source arguments)
  | TypeQualified (name, arguments) ->
      applied_type (qualified_source name) (List.map type_expr_source arguments)
  | TypeVariable name -> name
  | TypeFunction (params, uses, result) ->
      Printf.sprintf "(%s)%s -> %s"
        (String.concat ", " (List.map type_expr_source params))
        (uses_source uses) (type_expr_source result)

let rec pattern_source (pattern : pattern) =
  match pattern.node with
  | PatternWildcard -> unused
  | PatternName name -> name.node
  | PatternInt n -> Int64.to_string n
  | PatternString text -> Token.string_literal text
  | PatternChar character -> Token.char_literal character
  | PatternPrefix (text, rest) ->
      Printf.sprintf "%s <> %s"
        (Token.string_literal text)
        (pattern_source rest)
  | PatternConstructor (name, arguments) ->
      applied name.node (List.map pattern_argument_source arguments)
  | PatternQualified (name, arguments) ->
      applied (qualified_source name)
        (List.map pattern_argument_source arguments)
  | PatternList elements ->
      Printf.sprintf "[%s]"
        (String.concat ", " (List.map pattern_source elements))
  | PatternCons (first, rest) ->
      (* [::] groups from the right, so only a first element that is itself
         taken apart with [::] needs parentheses. *)
      let first_source =
        match first.node with
        | PatternCons _ -> Printf.sprintf "(%s)" (pattern_source first)
        | _ -> pattern_source first
      in
      Printf.sprintf "%s :: %s" first_source (pattern_source rest)

and pattern_argument_source (argument : pattern_argument) =
  match argument with
  | PatternPositional pattern -> pattern_source pattern
  | PatternField (name, pattern) ->
      Printf.sprintf "%s = %s" name.node (pattern_source pattern)
