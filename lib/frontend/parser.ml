open Ast

type error =
  | Unexpected_token of { expected : Token.token_kind; actual : Token.token }

exception Error of error

type t = {
  lexer : Lexer.t;
  mutable current_token : Token.token (* lookahead of 1 *);
}

let create lexer =
  let current_token = Lexer.next_token lexer in
  { lexer; current_token }

let peek parser = parser.current_token
let consume parser = parser.current_token <- Lexer.next_token parser.lexer

let expect parser expected_kind =
  let tok = peek parser in
  match tok.kind with
  | kind when kind == expected_kind ->
      consume parser;
      tok
  | _ ->
      raise
        (Error (Unexpected_token { expected = expected_kind; actual = tok }))

let rec parse_factor parser =
  let tok = peek parser in
  match tok.kind with
  | Token.Minus ->
      let minus_tok = tok in
      consume parser;

      let expr = parse_factor parser in

      let loc =
        {
          minus_tok.location with
          span =
            {
              start = minus_tok.location.span.start;
              stop = expr.location.span.stop;
            };
        }
      in

      Ast.mk loc (Ast.UnaryMinus expr)
  | _ -> parse_primary parser

and parse_term parser =
  let left = parse_factor parser in

  let rec loop left =
    let tok = peek parser in
    match tok.kind with
    | Token.Times | Token.Div ->
        let op =
          match tok.kind with
          | Token.Times -> Ast.Mul
          | Token.Div -> Ast.Div
          | _ -> assert false
        in
        consume parser;

        let right = parse_factor parser in

        let loc =
          {
            left.location with
            span =
              {
                start = left.location.span.start;
                stop = right.location.span.stop;
              };
          }
        in
        loop (Ast.mk loc (Ast.Binary (op, left, right)))
    | _ -> left
  in
  loop left

and parse_expr parser =
  let left = parse_term parser in

  let rec loop left =
    let tok = peek parser in
    match tok.kind with
    | Token.Plus | Token.Minus ->
        let op =
          match tok.kind with
          | Token.Plus -> Ast.Add
          | Token.Minus -> Ast.Sub
          | _ -> assert false
        in
        consume parser;

        let right = parse_term parser in

        let loc =
          {
            left.location with
            span =
              {
                start = left.location.span.start;
                stop = right.location.span.stop;
              };
          }
        in
        loop (Ast.mk loc (Ast.Binary (op, left, right)))
    | _ -> left
  in
  loop left

and parse_primary parser =
  let tok = peek parser in
  match tok.kind with
  | Token.Int64 n ->
      consume parser;
      Ast.mk tok.location (Ast.Int n)
  | Token.LParen ->
      let lparen = tok in
      consume parser;

      let expr = parse_expr parser in
      let rparen = expect parser Token.RParen in

      let loc =
        {
          Ast.filename = lparen.location.filename;
          Ast.span =
            {
              start = lparen.location.span.start;
              stop = rparen.location.span.stop;
            };
          Ast.position = lparen.location.position;
        }
      in

      Ast.mk loc expr.node
  | _ ->
      raise
        (Error (Unexpected_token { expected = Token.Int64 0L; actual = tok }))
