open Ast

type value = VInt of int64

let rec eval expr =
  match expr.node with
  | Int n -> VInt n
  | Binary (op, lhs, rhs) ->
      let v1 = match eval lhs with VInt x -> x
      and v2 = match eval rhs with VInt x -> x in
      let result =
        match op with
        | Add -> Int64.add v1 v2
        | Sub -> Int64.sub v1 v2
        | Mul -> Int64.mul v1 v2
        | Div ->
            if v2 = 0L then failwith "Division by zero" else Int64.div v1 v2
      in
      VInt result
  | UnaryMinus e ->
      let (VInt v) = eval e in
      VInt (Int64.neg v)

let string_of_value (v : value) : string =
  match v with VInt n -> Int64.to_string n
