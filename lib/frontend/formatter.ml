open Ast

let precedence expr =
  match expr with
  | Ast.Int _ -> 3
  | Ast.UnaryMinus _ -> 3
  | Ast.Binary (op, _, _) -> (
      match op with Ast.Mul | Ast.Div -> 2 | Ast.Add | Ast.Sub -> 1)

let string_of_binop op =
  match op with
  | Ast.Add -> "+"
  | Ast.Sub -> "-"
  | Ast.Mul -> "*"
  | Ast.Div -> "/"

let format_expr expr =
  let rec go expr parent_prec =
    let current_prec = precedence expr.node in
    let str =
      match expr.node with
      | Ast.Int n -> Int64.to_string n
      | Ast.UnaryMinus e -> "-" ^ go e current_prec
      | Ast.Binary (op, lhs, rhs) ->
          let binop_str = string_of_binop op in
          go lhs current_prec ^ " " ^ binop_str ^ " " ^ go rhs current_prec
    in

    (* Add parentheses if this subexpression has lower precedence than its parent *)
    if current_prec < parent_prec then "(" ^ str ^ ")" else str
  in
  go expr 0
