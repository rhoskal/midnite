open Common

type 'a located = { location : Location.t; node : 'a }
type unary_op = Negate | NegateFloat | Not

type binary_op =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | AddFloat
  | SubFloat
  | MulFloat
  | DivFloat
  | Pow
  | PowFloat
  | Eq
  | NotEq
  | Lt
  | LtEq
  | Gt
  | GtEq
  | And
  | Or
  | Xor

type type_expr_node =
  | TypeName of string
  | TypeFunction of type_expr list * type_expr

and type_expr = type_expr_node located

type expr_node =
  | Int of int64
  | Float of float
  | Var of string
  | Constructor of string
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Call of expr * expr list
  | If of expr * expr * expr
  | Let of decl list * expr
  | Lambda of lambda_param list * expr

and expr = expr_node located

and decl_node =
  | Value of {
      name : string located;
      annotation : type_expr option;
      body : expr;
    }
  | Function of {
      name : string located;
      params : param list;
      return_type : type_expr;
      body : expr;
    }

and decl = decl_node located
and param = { name : string located; annotation : type_expr }
and lambda_param = { name : string located; annotation : type_expr option }

type program = { declarations : decl list; eof : Location.t }

let mk location node = { location; node }

let unary_op_symbol op =
  match op with Negate -> "-" | NegateFloat -> "-." | Not -> "not"

let binary_op_symbol op =
  match op with
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "div"
  | Mod -> "mod"
  | AddFloat -> "+."
  | SubFloat -> "-."
  | MulFloat -> "*."
  | DivFloat -> "/."
  | Pow -> "^"
  | PowFloat -> "^."
  | Eq -> "=="
  | NotEq -> "/="
  | Lt -> "<"
  | LtEq -> "<="
  | Gt -> ">"
  | GtEq -> ">="
  | And -> "and"
  | Or -> "or"
  | Xor -> "xor"

let decl_name (decl : decl) =
  match decl.node with Value { name; _ } | Function { name; _ } -> name
