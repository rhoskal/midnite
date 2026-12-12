open Common

type t = {
  lexer : Lexer.t;
  mutable current : Token.token; (* lookahead of 1 *)
  mutable previous_line : int; (* line of the last consumed token *)
}

let create lexer =
  { lexer; current = Lexer.next_token lexer; previous_line = 0 }

(* The next token, without consuming it. Invalid input found by the lexer is
   reported as soon as the parser reaches it. *)
let peek parser =
  match parser.current.kind with
  | Token.Error message -> Diagnostics.fail parser.current.location message
  | _ -> parser.current

let advance parser =
  let tok = peek parser in
  parser.previous_line <- tok.location.position.line;
  parser.current <- Lexer.next_token parser.lexer;
  tok

let found (tok : Token.token) = Token.describe tok.kind

(* Consume a token of exactly [kind], or fail saying what was [expected]. *)
let expect ?hint parser kind expected =
  let tok = peek parser in
  if tok.kind = kind then advance parser
  else
    Diagnostics.fail ?hint tok.location
      (Printf.sprintf "expected %s, but found %s" expected (found tok))

(* Binding powers. A binary operator is [(operator, left, right)]: it takes
   over the expression on its left when [left] is at least the power its
   context asked for, and parses its right operand asking for [right]. Giving
   [right] the larger number makes an operator left-associative. *)

let infix_operator (kind : Token.token_kind) =
  match kind with
  | Or -> Some (Ast.Or, 1, 2)
  | Xor -> Some (Ast.Xor, 3, 4)
  | And -> Some (Ast.And, 5, 6)
  | EqualEqual -> Some (Ast.Eq, 9, 10)
  | NotEqual -> Some (Ast.NotEq, 9, 10)
  | Less -> Some (Ast.Lt, 9, 10)
  | LessEqual -> Some (Ast.LtEq, 9, 10)
  | Greater -> Some (Ast.Gt, 9, 10)
  | GreaterEqual -> Some (Ast.GtEq, 9, 10)
  | Plus -> Some (Ast.Add, 11, 12)
  | Minus -> Some (Ast.Sub, 11, 12)
  | PlusDot -> Some (Ast.AddFloat, 11, 12)
  | MinusDot -> Some (Ast.SubFloat, 11, 12)
  | Times -> Some (Ast.Mul, 13, 14)
  | Div -> Some (Ast.Div, 13, 14)
  | Mod -> Some (Ast.Mod, 13, 14)
  | TimesDot -> Some (Ast.MulFloat, 13, 14)
  | DivDot -> Some (Ast.DivFloat, 13, 14)
  | Power -> Some (Ast.Pow, 18, 17)
  | PowerDot -> Some (Ast.PowFloat, 18, 17)
  | _ -> None

let not_power = 7
let negate_power = 15
let call_power = 19

let is_comparison (op : Ast.binary_op) =
  match op with Eq | NotEq | Lt | LtEq | Gt | GtEq -> true | _ -> false

(* The [item]s of a parenthesized list, separated by commas. The opening
   parenthesis has been consumed, and the closing one is left for the caller. *)
let comma_separated parser item =
  if (peek parser).kind = Token.RParen then []
  else
    let rec loop items =
      let next = item parser in
      match (peek parser).kind with
      | Comma ->
          ignore (advance parser);
          loop (next :: items)
      | _ -> List.rev (next :: items)
    in
    loop []

let rec parse_type parser : Ast.type_expr =
  let tok = peek parser in
  (* [Int -> Int], as Elm and OCaml write it. The token is read directly:
     [peek] would report invalid input after the name before this. *)
  let not_a_parameter_list name =
    if parser.current.kind = Token.Arrow then
      Diagnostics.fail tok.location
        ~hint:(Printf.sprintf "write `(%s) -> …`" name)
        "the parameters of a function type go in parentheses"
  in
  match tok.kind with
  | UpperIdent name ->
      ignore (advance parser);
      not_a_parameter_list name;
      Ast.mk tok.location (Ast.TypeName name)
  | LowerIdent name when name.[0] = '_' ->
      (* Kept free, in case [_] comes to mean "infer this part". *)
      Diagnostics.fail tok.location
        ~hint:
          "a type variable starts with a lowercase letter, as in `a`; to have \
           a type inferred, leave the annotation out"
        (Printf.sprintf "expected a type, but found %s" (found tok))
  | LowerIdent name ->
      ignore (advance parser);
      not_a_parameter_list name;
      Ast.mk tok.location (Ast.TypeVariable name)
  | LParen -> (
      ignore (advance parser);
      let params = comma_separated parser parse_type in
      let close =
        expect parser Token.RParen "`,` or `)` in this list of parameter types"
      in
      match (peek parser).kind with
      | Arrow ->
          ignore (advance parser);
          (* The result is a whole type, so [->] groups to the right. *)
          let result = parse_type parser in
          Ast.mk
            (Location.merge tok.location result.location)
            (Ast.TypeFunction (params, result))
      | _ ->
          Diagnostics.fail
            (Location.merge tok.location close.location)
            ~hint:
              (match params with
              | [] ->
                  "a function that takes nothing is written with a result, as \
                   in `() -> Int`"
              | [ _ ] ->
                  "write the type without parentheses, or finish the function \
                   type, as in `(Int) -> Int`"
              | _ ->
                  "finish the function type, as in `(Int, Float) -> Bool`; \
                   there are no tuple types yet")
            "parentheses in a type are only for the parameters of a function, \
             so `->` has to follow them")
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected a type such as `Int`, but found %s"
           (found tok))

let rec parse_expr parser min_power : Ast.expr =
  let left = parse_prefix parser in
  parse_infix parser left min_power ~after_comparison:false

(* Extend [left] with the calls and binary operators that follow it, for as
   long as they bind at least as tightly as [min_power]. [after_comparison] is
   true when [left] is a comparison this loop has just built, which is how
   chains like [a < b < c] are caught. *)
and parse_infix parser (left : Ast.expr) min_power ~after_comparison =
  let tok = peek parser in
  match tok.kind with
  | LParen when call_power >= min_power ->
      ignore (advance parser);
      let arguments = parse_arguments parser in
      let close =
        expect parser Token.RParen "`,` or `)` in this argument list"
      in
      let location = Location.merge left.location close.location in
      let call = Ast.mk location (Ast.Call (left, arguments)) in
      parse_infix parser call min_power ~after_comparison:false
  | kind -> (
      match infix_operator kind with
      | Some (op, left_power, right_power) when left_power >= min_power ->
          if after_comparison && is_comparison op then
            Diagnostics.fail tok.location
              ~hint:
                "compare two things at a time and join the results with `and`, \
                 or add parentheses"
              (Printf.sprintf "`%s` cannot be chained onto another comparison"
                 (Ast.binary_op_symbol op));
          ignore (advance parser);
          let right = parse_expr parser right_power in
          let location = Location.merge left.location right.location in
          let binary = Ast.mk location (Ast.Binary (op, left, right)) in
          parse_infix parser binary min_power
            ~after_comparison:(is_comparison op)
      | _ -> left)

(* The start of an expression: a literal, a name, a parenthesized expression,
   a prefix operator, or a keyword form. *)
and parse_prefix parser : Ast.expr =
  let tok = peek parser in
  (* A prefix operator whose symbol has just been consumed. *)
  let prefix op power =
    let operand = parse_expr parser power in
    let location = Location.merge tok.location operand.location in
    Ast.mk location (Ast.Unary (op, operand))
  in
  match tok.kind with
  | Int n ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Int n)
  | Float f ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Float f)
  | LowerIdent name ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Var name)
  | UpperIdent name ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Constructor name)
  | LParen ->
      ignore (advance parser);
      let inner = parse_expr parser 0 in
      let close = expect parser Token.RParen "`)` to close this `(`" in
      (* Parentheses leave no node behind, but the location covers them. *)
      Ast.mk (Location.merge tok.location close.location) inner.node
  | Minus -> (
      ignore (advance parser);
      (* A minus sign in front of a Float literal can only negate a Float, so
         [-1.5] does not have to be spelled [-.1.5]. Only the operator changes:
         [-2.0 ^. 2.0] still negates the whole power. *)
      match (peek parser).kind with
      | Float _ -> prefix Ast.NegateFloat negate_power
      | _ -> prefix Ast.Negate negate_power)
  | MinusDot ->
      ignore (advance parser);
      prefix Ast.NegateFloat negate_power
  | Not ->
      ignore (advance parser);
      prefix Ast.Not not_power
  | If -> parse_if parser
  | Let -> parse_let parser
  | Fn -> parse_lambda parser
  | Fun ->
      ignore (advance parser);
      Diagnostics.fail tok.location
        ~hint:
          (* The token is read directly: [peek] would report invalid input
             after the [fun] before this error. *)
          (match parser.current.kind with
          | LParen -> "anonymous functions are written with `fn`, not `fun`"
          | _ ->
              "to define a local helper, put the `fun` inside a `let … in` \
               block")
        "`fun` declares a named function, so it cannot appear inside an \
         expression"
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected an expression, but found %s" (found tok))

and parse_arguments parser : Ast.expr list =
  comma_separated parser (fun parser -> parse_expr parser 0)

(* An anonymous function. Like [if] and [let], its body extends as far to the
   right as it can. *)
and parse_lambda parser : Ast.expr =
  let fn_tok = advance parser in
  let tok = peek parser in
  (match tok.kind with
  | LParen -> ignore (advance parser)
  | LowerIdent name ->
      Diagnostics.fail tok.location
        ~hint:(Printf.sprintf "write `fn (%s) -> …`" name)
        "the parameters of an anonymous function go in parentheses"
  | _ ->
      Diagnostics.fail tok.location
        ~hint:"an anonymous function looks like `fn (x) -> x + 1`"
        (Printf.sprintf "expected `(` after `fn`, but found %s" (found tok)));
  let params = comma_separated parser parse_param in
  ignore (expect parser Token.RParen "`,` or `)` in this parameter list");
  let tok = peek parser in
  (match tok.kind with
  | Arrow -> ignore (advance parser)
  | Colon ->
      Diagnostics.fail tok.location
        ~hint:
          "the body decides what it returns; to state the type, declare the \
           function with `fun`"
        "an anonymous function takes no return type"
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf
           "expected `->` after the parameters of this `fn`, but found %s"
           (found tok)));
  let body = parse_expr parser 0 in
  let location = Location.merge fn_tok.location body.location in
  Ast.mk location (Ast.Lambda (params, body))

(* A parameter of a [fun] or of an [fn]. Its type annotation is optional. *)
and parse_param parser : Ast.param =
  let tok = peek parser in
  match tok.kind with
  | LowerIdent name ->
      ignore (advance parser);
      let annotation =
        match (peek parser).kind with
        | Colon ->
            ignore (advance parser);
            Some (parse_type parser)
        | _ -> None
      in
      { name = Ast.mk tok.location name; annotation }
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected a parameter name, but found %s" (found tok))

and parse_if parser : Ast.expr =
  let if_tok = advance parser in
  let condition = parse_expr parser 0 in
  ignore (expect parser Token.Then "`then` after the condition of this `if`");
  let then_branch = parse_expr parser 0 in
  ignore
    (expect parser Token.Else "`else`"
       ~hint:
         "every `if` needs an `else` branch: it is an expression, so it has to \
          produce a value either way");
  let else_branch = parse_expr parser 0 in
  let location = Location.merge if_tok.location else_branch.location in
  Ast.mk location (Ast.If (condition, then_branch, else_branch))

and parse_let parser : Ast.expr =
  let let_tok = advance parser in
  let rec declarations parsed =
    let tok = peek parser in
    match tok.kind with
    | In when parsed = [] ->
        Diagnostics.fail tok.location
          ~hint:"a `let` block looks like `let x = 1 in x + 1`"
          "this `let` block has no bindings"
    | In ->
        ignore (advance parser);
        List.rev parsed
    | LowerIdent _ | Fun -> declarations (parse_declaration parser :: parsed)
    | _ ->
        Diagnostics.fail tok.location
          ~hint:"a `let` block looks like `let x = 1 in x + 1`"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
  in
  let declarations = declarations [] in
  let body = parse_expr parser 0 in
  let location = Location.merge let_tok.location body.location in
  Ast.mk location (Ast.Let (declarations, body))

(* A declaration, at the top level of a file or inside a [let] block. The
   caller has checked that the next token is a lowercase name or [fun]. *)
and parse_declaration parser : Ast.decl =
  match (peek parser).kind with
  | Fun -> parse_function parser
  | _ -> parse_value parser

and parse_value parser : Ast.decl =
  let follows_on_same_line =
    (peek parser).location.position.line = parser.previous_line
  in
  let name_tok = advance parser in
  let name = name_tok.lexeme in
  let annotation =
    match (peek parser).kind with
    | Colon ->
        ignore (advance parser);
        Some (parse_type parser)
    | _ -> None
  in
  let tok = peek parser in
  (match tok.kind with
  | Equals -> ignore (advance parser)
  | LParen when annotation = None ->
      Diagnostics.fail name_tok.location
        ~hint:(Printf.sprintf "write `fun %s(…) : Type = …`" name)
        (Printf.sprintf
           "`%s(` looks like the start of a function, but functions are \
            declared with `fun`"
           name)
  | _ ->
      (* [total = a b] reads as a binding [total = a] followed by a broken
         binding [b]. When [b] sits on the same line as what came before, a
         missing operator is the likelier mistake. *)
      let message =
        Printf.sprintf "expected `=` after `%s`, but found %s" name (found tok)
      in
      if follows_on_same_line then
        Diagnostics.fail name_tok.location message
          ~hint:
            (Printf.sprintf
               "if `%s` was meant to continue the expression before it, an \
                operator or `,` is missing"
               name)
      else Diagnostics.fail tok.location message);
  let body = parse_expr parser 0 in
  (* One way to define a function: a value that is nothing but an [fn] would
     be a second one, and one that cannot call itself. *)
  (match body.node with
  | Lambda _ ->
      Diagnostics.fail name_tok.location
        ~hint:(Printf.sprintf "write `fun %s(…) : Type = …`" name)
        (Printf.sprintf
           "`%s` is defined as an anonymous function, but a function with a \
            name is declared with `fun`"
           name)
  | _ -> ());
  let location = Location.merge name_tok.location body.location in
  Ast.mk location
    (Ast.Value { name = Ast.mk name_tok.location name; annotation; body })

and parse_function parser : Ast.decl =
  let fun_tok = advance parser in
  let name_tok =
    let tok = peek parser in
    match tok.kind with
    | LowerIdent _ -> advance parser
    | UpperIdent _ ->
        Diagnostics.fail tok.location
          "function names start with a lowercase letter"
    | LParen ->
        Diagnostics.fail tok.location
          ~hint:"anonymous functions are written with `fn`, not `fun`"
          "expected a function name after `fun`"
    | _ ->
        Diagnostics.fail tok.location
          (Printf.sprintf "expected a function name after `fun`, but found %s"
             (found tok))
  in
  let name = name_tok.lexeme in
  ignore
    (expect parser Token.LParen
       (Printf.sprintf "`(` after the function name `%s`" name));
  let params = comma_separated parser parse_param in
  ignore (expect parser Token.RParen "`,` or `)` in this parameter list");
  (* [=>] is not a token: the lexer reports it with advice to write [->],
     which is no better where the body of a [fun] should start. The token is
     read directly, before [peek] gives that advice. *)
  let not_a_fat_arrow () =
    match parser.current with
    | { kind = Error _; lexeme = "=>"; location } ->
        Diagnostics.fail location
          ~hint:
            (Printf.sprintf
               "the body of a `fun` follows `=`, as in `fun %s(…) = …`" name)
          (Printf.sprintf "expected `=` before the body of `%s`, but found `=>`"
             name)
    | _ -> ()
  in
  not_a_fat_arrow ();
  let return_type =
    match (peek parser).kind with
    | Colon ->
        ignore (advance parser);
        Some (parse_type parser)
    | _ -> None
  in
  not_a_fat_arrow ();
  let hint =
    (* The return type as Rust, Python and others write it. *)
    match (return_type, (peek parser).kind) with
    | None, Arrow ->
        Some
          (Printf.sprintf
             "a return type is written after `:`, as in `fun %s(…) : Int = …`"
             name)
    | _ -> None
  in
  ignore
    (expect ?hint parser Token.Equals
       (Printf.sprintf "`=` before the body of `%s`" name));
  let body = parse_expr parser 0 in
  let location = Location.merge fun_tok.location body.location in
  Ast.mk location
    (Ast.Function
       { name = Ast.mk name_tok.location name; params; return_type; body })

let program parser : Ast.program =
  let rec loop declarations =
    let tok = peek parser in
    match tok.kind with
    | EOF -> { Ast.declarations = List.rev declarations; eof = tok.location }
    | LowerIdent _ | Fun -> loop (parse_declaration parser :: declarations)
    | Let ->
        Diagnostics.fail tok.location
          ~hint:"write `name = …` or `name : Type = …`"
          "top-level values are written without `let`"
    | _ ->
        Diagnostics.fail tok.location
          ~hint:
            "a file is a list of declarations: `fun name(…) : Type = …` or \
             `name = …`"
          (Printf.sprintf "expected a declaration, but found %s" (found tok))
  in
  loop []

let expression parser : Ast.expr =
  let expr = parse_expr parser 0 in
  ignore (expect parser Token.EOF "the end of the expression");
  expr

let parse_program ~filename source =
  Diagnostics.catch (fun () -> program (create (Lexer.create source filename)))

let parse_expression ~filename source =
  Diagnostics.catch (fun () ->
      expression (create (Lexer.create source filename)))
