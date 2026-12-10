type span = { start : int; stop : int }
type position = { line : int; column : int }
type location = { filename : string; span : span; position : position }
type 'a located = { location : location; node : 'a }

type expr_node =
  | Int of int64
  | Binary of binary_op * expr * expr
  | UnaryMinus of expr

and binary_op = Add | Sub | Mul | Div
and expr = expr_node located

let mk location node = { location; node }
