type t = {
  source : string;
  filename : string;
  mutable position : int; (* current byte index *)
  mutable line : int; (* 1-based *)
  mutable column : int; (* 1-based *)
}

let current_location lexer =
  let position = { Ast.line = lexer.line; Ast.column = lexer.column } in
  let span =
    if lexer.position >= String.length lexer.source then
      { Ast.start = lexer.position; Ast.stop = String.length lexer.source }
    else { Ast.start = lexer.position; Ast.stop = lexer.position }
  in
  { Ast.filename = lexer.filename; span; position }

let mk_location lexer start_pos start_col end_pos =
  {
    Ast.filename = lexer.filename;
    Ast.span = { Ast.start = start_pos; Ast.stop = end_pos };
    Ast.position = { Ast.line = lexer.line; Ast.column = start_col };
  }

let create source filename =
  { source; filename; position = 0; line = 1; column = 1 }

let skip_whitespace lexer =
  let len = String.length lexer.source in
  let rec skip () =
    if lexer.position >= len then ()
    else
      match lexer.source.[lexer.position] with
      | ' ' | '\t' | '\r' ->
          lexer.position <- lexer.position + 1;
          lexer.column <- lexer.column + 1;
          skip ()
      | '\n' ->
          lexer.position <- lexer.position + 1;
          lexer.line <- lexer.line + 1;
          lexer.column <- 1;
          skip ()
      | _ -> ()
  in
  skip ()

let next_token lexer =
  skip_whitespace lexer;

  if lexer.position >= String.length lexer.source then
    let location = current_location lexer in
    { kind = Token.EOF; lexeme = ""; Token.location }
  else
    let ch = lexer.source.[lexer.position] in
    match ch with
    | '+' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.Plus; lexeme = "+"; location }
    | '-' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.Minus; lexeme = "-"; location }
    | '*' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.Times; lexeme = "*"; location }
    | '/' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.Div; lexeme = "/"; location }
    | '(' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.LParen; lexeme = "("; location }
    | ')' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        let location = mk_location lexer start_pos start_col lexer.position in
        { kind = Token.RParen; lexeme = ")"; location }
    | '0' .. '9' | '_' ->
        let start_pos = lexer.position in
        let start_col = lexer.column in

        let rec consume_literal () =
          if lexer.position >= String.length lexer.source then ()
          else
            match lexer.source.[lexer.position] with
            | '0' .. '9' | '_' ->
                lexer.position <- lexer.position + 1;
                lexer.column <- lexer.column + 1;
                consume_literal ()
            | _ -> ()
        in
        consume_literal ();

        let lexeme =
          String.sub lexer.source start_pos (lexer.position - start_pos)
        in
        let location = mk_location lexer start_pos start_col lexer.position in

        let is_valid_integer str =
          if
            String.length str = 0
            || String.starts_with ~prefix:"_" str
            || String.ends_with ~suffix:"_" str
          then false
          else
            let rec no_consecutive_underscores idx =
              if idx + 1 >= String.length str then true
              else if str.[idx] = '_' && str.[idx + 1] = '_' then false
              else no_consecutive_underscores (idx + 1)
            in
            (* Must contain at least one actual digit *)
            no_consecutive_underscores 0
            && String.exists (fun c -> c <> '_') str
        in

        if is_valid_integer lexeme then
          let n =
            let buf = Buffer.create (String.length lexeme) in
            String.iter (fun c -> if c <> '_' then Buffer.add_char buf c) lexeme;
            Buffer.contents buf |> Int64.of_string
          in
          { kind = Token.Int64 n; lexeme; location }
        else { kind = Token.Error '_'; lexeme; location }
    | _ ->
        let lexeme = String.make 1 ch in
        let location = current_location lexer in

        lexer.position <- lexer.position + 1;
        lexer.column <- lexer.column + 1;

        { kind = Token.Error ch; lexeme; location }
