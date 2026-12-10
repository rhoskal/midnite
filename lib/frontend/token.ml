type token_kind =
  | Int64 of int64
  | Plus
  | Minus
  | Times
  | Div
  | LParen
  | RParen
  | EOF
  | Error of char

type token = { kind : token_kind; lexeme : string; location : Ast.location }

let to_string (tok : token) : string =
  let loc_str =
    Printf.sprintf "%s:%d:%d" tok.location.filename tok.location.position.line
      tok.location.position.column
  in
  match tok.kind with
  | Int64 n ->
      Printf.sprintf "Int64(%s) [%s] @ %s" (Int64.to_string n) tok.lexeme
        loc_str
  | Plus -> Printf.sprintf "Plus [+] @ %s" loc_str
  | Minus -> Printf.sprintf "Minus [-] @ %s" loc_str
  | Times -> Printf.sprintf "Times [*] @ %s" loc_str
  | Div -> Printf.sprintf "Div [/] @ %s" loc_str
  | LParen -> Printf.sprintf "LParen [(] @ %s" loc_str
  | RParen -> Printf.sprintf "RParen [)] @ %s" loc_str
  | EOF -> Printf.sprintf "EOF @ %s" loc_str
  | Error ch -> Printf.sprintf "Error('%c') [%s] @ %s" ch tok.lexeme loc_str
