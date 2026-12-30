open Common

type written = {
  token : Token.token;
  comments : Lexer.comment list;
  docs : Lexer.doc_line list;
}

type t = {
  lexer : Lexer.t;
  mutable current : Token.token; (* lookahead of 1 *)
  mutable previous_line : int; (* where the previous token ended *)
  mutable bar_is_read : bool;
      (* whether something that is open reads a [|] that follows an
         expression: a [match] or [handle], whose next branch it starts, or a
         list, which says what to write for one *)
  written : written list ref option;
  mutable pending : Lexer.doc_line list;
      (* the lines of doc comments in front of [current], which no
         declaration has taken yet *)
}

let create ?written lexer =
  let current = Lexer.next_token lexer in
  let pending = Lexer.take_docs lexer in
  { lexer; current; previous_line = 0; bar_is_read = false; written; pending }

(* Only the formatter retains tokens. Record the parser's current token, never
   the ones it looks ahead at on copies of the lexer. A doc may be taken by
   the declaration before [read] is called again. *)
let remember parser =
  match parser.written with
  | None -> ()
  | Some previous ->
      let token = parser.current and docs = parser.pending in
      let comments = Lexer.take_comments parser.lexer in
      previous := { token; comments; docs } :: !previous

(* Make the next token of the lexer the current one, with the lines of doc
   comments that stand in front of it. A doc comment belongs to the
   declaration below it, and the code that reads a declaration takes it with
   [take_doc] before it reads the first token. So lines that are still there
   when the token after them is passed stand where nothing takes a doc
   comment, such as inside an expression. *)
let read parser =
  (match parser.pending with
  | (line : Lexer.doc_line) :: _ ->
      Diagnostics.fail line.location
        ~hint:
          "a doc comment documents a module, a type, a function or a top-level \
           value, and stands directly above it; a comment anywhere else starts \
           with one `#`"
        "this doc comment is not above a declaration"
  | [] -> ());
  parser.previous_line <- Lexer.last_token_line parser.lexer;
  parser.current <- Lexer.next_token parser.lexer;
  let lines = Lexer.take_docs parser.lexer in
  (match
     List.find_opt (fun (line : Lexer.doc_line) -> line.after_code) lines
   with
  | Some line ->
      Diagnostics.fail line.location
        ~hint:
          "move it to the line above the declaration it documents, or write \
           one `#` for a comment after code"
        "a doc comment stands on lines of its own"
  | None -> ());
  parser.pending <- lines;
  remember parser

(* Fail with [message] if a doc comment stands in front of the next token,
   which is the start of something that has none. *)
let no_doc parser ~hint message =
  match parser.pending with
  | (line : Lexer.doc_line) :: _ -> Diagnostics.fail line.location ~hint message
  | [] -> ()

(* The doc comment of the declaration that starts at the next token, if one
   stands above it. Its lines follow one another, and the declaration starts
   on the line after the last. *)
let take_doc parser : Ast.doc option =
  match parser.pending with
  | [] -> None
  | first :: _ as pending ->
      parser.pending <- [];
      let line_of (line : Lexer.doc_line) = line.location.position.line in
      let rec directly_above = function
        | [] -> true
        | [ last ] -> line_of last + 1 = parser.current.location.position.line
        | line :: (next :: _ as rest) ->
            line_of line + 1 = line_of next && directly_above rest
      in
      if not (directly_above pending) then
        Diagnostics.fail first.location
          ~hint:
            "no empty line and no `#` comment comes between a doc comment and \
             what it documents; remove the line after this one, or start its \
             lines with one `#`"
          "this doc comment is not directly above a declaration";
      (* The text of a line starts after its [##] and one space. *)
      let located (line : Lexer.doc_line) : string Ast.located =
        if line.text = "" then Ast.mk line.location ""
        else
          Ast.mk
            {
              line.location with
              span =
                { line.location.span with start = line.location.span.start + 3 };
              position =
                {
                  line.location.position with
                  column = line.location.position.column + 3;
                };
            }
            line.text
      in
      let lines = List.map located pending in
      let last = List.nth pending (List.length pending - 1) in
      let doc : Ast.doc =
        { lines; location = Location.merge first.location last.location }
      in
      if List.for_all (fun (line : Lexer.doc_line) -> line.text = "") pending
      then
        Diagnostics.fail first.location
          ~hint:
            "the first line of a doc comment is a sentence that sums up what \
             it documents"
          "this doc comment has no text";
      if first.text = "" then
        Diagnostics.fail first.location
          ~hint:
            "the first paragraph of a doc comment is its summary; remove the \
             empty line"
          "a doc comment starts with text, and the first line of this one is \
           empty";
      if last.text = "" then
        Diagnostics.fail last.location ~hint:"remove the empty line"
          "a doc comment ends with text, and the last line of this one is empty";
      List.iter
        (fun (part : Doc_comment.part) ->
          match part with
          | Prose lines ->
              List.iter
                (fun line ->
                  match Doc_comment.tag line with
                  | Some (tag, location) ->
                      Diagnostics.fail location
                        ~hint:
                          "a line that starts with `@` and a name is kept for \
                           them; say it in a sentence, or put another word \
                           first"
                        (Printf.sprintf
                           "`%s` starts a line of this doc comment, and a doc \
                            comment has no tags yet"
                           tag)
                  | None -> ())
                lines;
              Option.iter
                (fun (ty : string Ast.located) ->
                  Diagnostics.fail ty.location
                    ~hint:
                      "Markdown takes a `<` and what follows it for HTML, \
                       which a page of the reference leaves out; put backticks \
                       around the type"
                    (Printf.sprintf
                       "the type `%s` in this doc comment is not between \
                        backticks"
                       ty.node))
                (Doc_comment.bare_type lines)
          | Code { fence; closed = false; _ } ->
              Diagnostics.fail fence.location
                ~hint:
                  "a code block in a doc comment ends with a line of three \
                   backticks"
                "the code block that starts on this line is not closed"
          | Code _ -> ())
        (Doc_comment.parts doc);
      Some doc

(* Parse with [read] where a [|] that follows an expression [is_read] by what
   is open around it, or is not: between parentheses nothing reads one,
   whatever is open outside them. The parser stops at its first error, so
   nothing is put back when [read] fails. *)
let where_a_bar parser ~is_read read =
  let outside = parser.bar_is_read in
  parser.bar_is_read <- is_read;
  let result = read () in
  parser.bar_is_read <- outside;
  result

(* What to say about a [..] that is not the [(..)] of an exposing list. *)
let not_a_range =
  "`..` is not an operator in Midnite; write `List.range(~from = 1, ~through = \
   5)` for the numbers from 1 to 5"

(* The next token, without consuming it. Invalid input found by the lexer is
   reported as soon as the parser reaches it. So are a [.], a [..] and the
   magnitude of the smallest [Int]: the code for the places they belong
   reads the token directly instead of asking for it here. *)
let peek parser =
  match parser.current.kind with
  | Token.Error message | Token.MinIntMagnitude message ->
      Diagnostics.fail parser.current.location message
  | Token.Dot ->
      Diagnostics.fail parser.current.location "unexpected character `.`"
  | Token.DotDot -> Diagnostics.fail parser.current.location not_a_range
  | _ -> parser.current

(* Only after a prefix minus, in an expression or a pattern, can the
   digits of 2^63 give an [Int]. *)
let after_minus parser =
  match parser.current.kind with
  | MinIntMagnitude _ -> parser.current
  | _ -> peek parser

let advance parser =
  let tok = peek parser in
  read parser;
  tok

let found = Token.describe

(* A [?] ends the name of a function and of nothing else. Fail if [tok], a
   lowercase name, has one: [what] says what it is the name of here, as in "a
   parameter". [hint] makes the hint from the name without its [?], and says
   to leave the [?] out unless the caller has something better to say. *)
let no_question_mark ?hint (tok : Token.token) what =
  let name = tok.lexeme in
  if Ast.is_predicate name then
    let stem = String.sub name 0 (String.length name - 1) in
    Diagnostics.fail tok.location
      ~hint:
        (match hint with
        | Some hint -> hint stem
        | None ->
            Printf.sprintf
              "a `?` says that a function returns a Bool, as in `fun %s(…) = \
               …`; name this one `%s`"
              name stem)
      (Printf.sprintf
         "`%s` is %s, and only the name of a function can end in `?`" name what)

(* Fail if [tok], a type variable, ends in a [?]: [a?], the way Swift and
   Kotlin write the type of a value that may be missing. *)
let no_type_variable_asks (tok : Token.token) =
  no_question_mark tok "a type variable"
    ~hint:
      (Printf.sprintf "the type of a value that may be missing is `Option<%s>`")

(* The token after the next one. It is read from a copy of the lexer, so
   nothing is consumed. *)
let peek_second parser = Lexer.next_token (Lexer.copy parser.lexer)

(* What to say about a brace where other languages build a value with named
   fields. *)
let no_braces =
  "a value with named fields is built by its constructor: after `type Point = \
   Point(x : Int, y : Int)`, write `Point(x = 0, y = 0)`"

(* What to say about a brace where other languages copy a value with some of
   its fields changed. *)
let no_braces_to_copy =
  "a value is copied with some of its fields changed by its constructor, with \
   `..` in front of the value: `Point(..point, x = 1)`"

(* What to say where the type [name] is declared the way other languages
   declare a record. *)
let a_record name =
  Printf.sprintf
    "a record is a type with one constructor whose data has names: write `type \
     %s = %s(…)`, with each field as `name : Type`"
    name name

(* The lexer leaves [<] and [-] apart: [n<-1] is [n < -1]. Only where a
   binding expects its [=] do we look for [<-]. Look ahead even for a split
   one, so the error is about the arrow, not the binding before it. *)
let starts_left_arrow (tok : Token.token) lexer =
  tok.kind = Less && (Lexer.next_token (Lexer.copy lexer)).kind = Minus

let take_left_arrow parser =
  let left = advance parser in
  let dash = advance parser in
  if left.location.span.stop <> dash.location.span.start then
    Diagnostics.fail left.location ~hint:"write `<-`, without a space"
      "the `<` and `-` of a fallible binding belong together";
  Location.merge left.location dash.location

(* Its spelling is enough here. The checker sees to which module declares it. *)
let names_a_success (pattern : Ast.pattern) =
  match pattern.node with
  | PatternConstructor (name, _ :: _) | PatternQualified ({ name; _ }, _ :: _)
    ->
      name.node = "Some" || name.node = "Ok"
  | _ -> false

let needs_success =
  "the pattern before `<-` has to name a success: `Some(…)` or `Ok(…)`"

(* Whether the capitalised name that is the current token starts a binding
   that takes a value apart: a constructor, with its module where it is
   written with one, then what stands between its parentheses, then [=] or
   [<-]. *)
let takes_apart parser =
  let lexer = Lexer.copy parser.lexer in
  let delimiter (tok : Token.token) =
    tok.kind = Equals || starts_left_arrow tok lexer
  in
  let rec after_name () =
    let tok = Lexer.next_token lexer in
    match tok.kind with
    | Dot -> (
        match (Lexer.next_token lexer).kind with
        | UpperIdent _ -> after_name ()
        | _ -> false)
    | LParen -> closed 1
    | _ -> delimiter tok
  and closed depth =
    match (Lexer.next_token lexer).kind with
    | LParen -> closed (depth + 1)
    | RParen ->
        if depth = 1 then delimiter (Lexer.next_token lexer)
        else closed (depth - 1)
    | EOF -> false
    | _ -> closed depth
  in
  after_name ()

(* [effect], [constraint] and [implement] start declarations only in front
   of a name. Recognize a lowercase one too, to report the spelling there. *)
let group_name = function
  | Token.UpperIdent _ | LowerIdent _ -> true
  | _ -> false

(* Whether the lowercase name [name], which is the current token, starts the
   next declaration: [name =], [name :], [effect Group], [foreign type],
   [foreign effect] or [foreign fun]. Otherwise it may be an argument written
   beside what stands before it, the way another language writes it. Read the
   tokens directly: [peek] would report invalid input before this. *)
let starts_a_declaration parser name =
  let lexer = Lexer.copy parser.lexer in
  let next = Lexer.next_token lexer in
  match next.kind with
  | Equals | Colon -> true
  | Fun | Type -> name = "foreign"
  | LowerIdent "effect" when name = "foreign" -> true
  | kind when group_name kind ->
      List.mem name [ "effect"; "constraint"; "implement" ]
  | _ -> starts_left_arrow next lexer (* [x <- …] gets its own error *)

(* The names and numbers written one after another from here on, the way
   arguments are in languages that apply by putting things side by side:
   [Circle 1], [Option a]. With [up_to_binding], a name that starts the next
   declaration ends the list, and so does a pattern that starts the next
   binding of a [let] block. This is only called on the way to an error, so
   the tokens are consumed, and they are read directly: [peek] would report
   invalid input among them before that error. *)
let juxtaposed ~up_to_binding parser =
  let rec loop taken =
    let tok = parser.current in
    let take () =
      read parser;
      loop (tok.lexeme :: taken)
    in
    match tok.kind with
    | UpperIdent _ when up_to_binding && takes_apart parser -> List.rev taken
    | Int _ | Decimal _ | Float64 _ | String _ | Char _ | UpperIdent _ ->
        take ()
    | LowerIdent name when up_to_binding && starts_a_declaration parser name ->
        List.rev taken
    | LowerIdent _ -> take ()
    | _ -> List.rev taken
  in
  loop []

(* Whether the brace that is the current token opens an update as another
   language writes one: [{ point | x = 1 }] in Elm, [{ point with x = 1 }]
   in OCaml and [{ ...point, x: 1 }] in JavaScript. *)
let copies_in_braces parser =
  let lexer = Lexer.copy parser.lexer in
  match Lexer.next_token lexer with
  | { kind = Error _; lexeme = "..."; _ } -> true
  | { kind = LowerIdent _; _ } -> (
      match (Lexer.next_token lexer).kind with Bar | With -> true | _ -> false)
  | _ -> false

(* Whether [tok], the next token, is a name that other languages use as the
   keyword of a match and is meant as one here: [case … of] or [switch … {].
   Both are ordinary names, so this only says yes where no program could be
   meant: an [of] that follows a complete operand without starting a binding,
   or a brace. *)
let reads_as_foreign_match parser (tok : Token.token) =
  let lexer = Lexer.copy parser.lexer in
  let line = tok.location.position.line in
  let rec scan depth ~after_operand =
    let next = Lexer.next_token lexer in
    if next.location.position.line <> line then false
    else
      match next.kind with
      | EOF -> false
      | Error _ when next.lexeme = "{" -> tok.lexeme = "switch"
      | LowerIdent "of" when tok.lexeme = "case" && depth = 0 && after_operand
        -> (
          match (Lexer.next_token lexer).kind with
          | Equals | Colon -> false
          | _ -> true)
      | LParen | LBracket -> scan (depth + 1) ~after_operand:false
      | RParen | RBracket -> depth > 0 && scan (depth - 1) ~after_operand:true
      | (Comma | Equals | Colon) when depth = 0 -> false
      | Int _ | Decimal _ | Float64 _ | String _ | Char _ | LowerIdent _
      | UpperIdent _ | End ->
          scan depth ~after_operand:true
      | _ -> scan depth ~after_operand:false
  in
  scan 0 ~after_operand:false

(* Consume a token of exactly [kind], or fail saying what was [expected]. *)
let expect ?hint parser kind expected =
  let tok = peek parser in
  if tok.kind = kind then advance parser
  else
    Diagnostics.fail ?hint tok.location
      (Printf.sprintf "expected %s, but found %s" expected (found tok))

(* Fail unless [tilde] is right in front of [name_tok], the name [name] that
   it marks. *)
let tilde_touches (tilde : Token.token) (name_tok : Token.token) name =
  if tilde.location.span.stop <> name_tok.location.span.start then
    Diagnostics.fail tilde.location
      ~hint:(Printf.sprintf "write `~%s`" name)
      "a `~` is written right in front of the name it marks"

(* The rest of a name that has a module in front of it, as in [Shape.area] or
   [Geometry.Shape.Circle]. [first] is the capitalised name that has just been
   consumed, and the next token is the [.] after it, which is read directly:
   [peek] reports a [.] anywhere else. The result says whether the name after
   the last dot is capitalised.

   A capitalised name directly in front of a dot is always a module, so every
   name but the last is part of the module's name. *)
let qualified parser (first : Token.token) ~member ~arithmetic =
  let rec rest (path : Token.token list) (last : Token.token) =
    let dot = parser.current in
    read parser;
    let written =
      String.concat "."
        (List.rev_map (fun (tok : Token.token) -> tok.lexeme) (last :: path))
    in
    let qualifier =
      Ast.mk (Location.merge first.location last.location) written
    in
    let next = parser.current in
    let adjacent name =
      if
        last.location.span.stop <> dot.location.span.start
        || dot.location.span.stop <> next.location.span.start
      then
        Diagnostics.fail dot.location
          ~hint:(Printf.sprintf "write `%s.%s`" written name)
          "a name from a module is written without spaces around the dot"
    in
    match (next.kind, arithmetic) with
    | LParen, Some formula ->
        adjacent "(…)";
        formula qualifier
    | (UpperIdent name | LowerIdent name), _ when name <> Ast.unused ->
        adjacent name;
        ignore (advance parser);
        let is_upper =
          match next.kind with UpperIdent _ -> true | _ -> false
        in
        if is_upper && parser.current.kind = Token.Dot then
          rest (last :: path) next
        else member { Ast.qualifier; name = Ast.mk next.location name } is_upper
    | _ ->
        let next = peek parser in
        Diagnostics.fail next.location
          ~hint:
            (Printf.sprintf
               "a dot after a capitalised name joins a module to one of its \
                names, as in `%s.name`"
               written)
          (Printf.sprintf "expected a name after `%s.`, but found %s" written
             (found next))
  in
  rest [] first

let qualified_name parser first =
  qualified parser first ~arithmetic:None ~member:(fun name upper ->
      (name, upper))

(* Binding powers. A binary operator is [(operator, left, right)]: it takes
   over the expression on its left when [left] is at least the power its
   context asked for, and parses its right operand asking for [right]. Giving
   [right] the larger number makes an operator left-associative, and the
   smaller one makes it group from the right, as [^], [::], [++] and [<>]
   do. *)

let infix_operator (kind : Token.token_kind) =
  match kind with
  | Or -> Some (Ast.Or, 1, 2)
  | And -> Some (Ast.And, 5, 6)
  | EqualEqual -> Some (Ast.Eq, 9, 10)
  | NotEqual -> Some (Ast.NotEq, 9, 10)
  | Less -> Some (Ast.Lt, 9, 10)
  | LessEqual -> Some (Ast.LtEq, 9, 10)
  | Greater -> Some (Ast.Gt, 9, 10)
  | GreaterEqual -> Some (Ast.GtEq, 9, 10)
  | ColonColon -> Some (Ast.Cons, 14, 13)
  | PlusPlus -> Some (Ast.Append, 14, 13)
  | LessGreater -> Some (Ast.Concat, 16, 15)
  | Plus -> Some (Ast.Add, 17, 18)
  | Minus -> Some (Ast.Sub, 17, 18)
  | PlusDot -> Some (Ast.AddFloat64, 17, 18)
  | MinusDot -> Some (Ast.SubFloat64, 17, 18)
  | Times -> Some (Ast.Mul, 19, 20)
  | Slash -> Some (Ast.Slash, 19, 20)
  | TimesDot -> Some (Ast.MulFloat64, 19, 20)
  | DivDot -> Some (Ast.DivFloat64, 19, 20)
  | Div -> Some (Ast.Div, 19, 20)
  | Mod -> Some (Ast.Mod, 19, 20)
  | Power -> Some (Ast.Pow, 24, 23)
  | PowerDot -> Some (Ast.PowFloat64, 24, 23)
  | _ -> None

let not_power = 7

(* A [|>] sits between the comparisons and the operators that make a list: it
   takes over a whole [a :: b] or [a + b] on its left, and a comparison takes
   over a whole pipeline. What stands on its right is a call, and it is parsed
   asking for one more than the left power, so pipes group from the left. *)
let pipe_power = 11
let negate_power = 21
let call_power = 25

let is_comparison (op : Ast.binary_op) =
  match op with Eq | NotEq | Lt | LtEq | Gt | GtEq -> true | _ -> false

(* Whether a token of [kind] closes a list between [<] and [>]. A [>] that is
   written right in front of a [=] reaches the parser as the one token [>=];
   see [close_angle]. *)
let closes_angle (kind : Token.token_kind) =
  match kind with Greater | GreaterEqual -> true | _ -> false

(* The [>] that closes a list between [<] and [>], consumed, or a failure that
   says what was [expected]. Whitespace is not significant, so the [>] of
   [numbers : List<Int>= []] closes the list although the lexer read it as
   part of a [>=]: it is taken off that token here, and the [=] is left as the
   next one. Two [>] in a row need nothing, since the lexer leaves them
   apart. *)
let close_angle parser expected : Token.token =
  match parser.current with
  | { kind = GreaterEqual; location; _ } ->
      let one_character (from : int) : Location.t =
        {
          location with
          span =
            {
              start = location.span.start + from;
              stop = location.span.start + from + 1;
            };
          position =
            { location.position with column = location.position.column + from };
        }
      in
      parser.previous_line <- location.position.line;
      parser.current <-
        { kind = Equals; lexeme = "="; location = one_character 1 };
      let angle : Token.token =
        { kind = Greater; lexeme = ">"; location = one_character 0 }
      in
      (match parser.written with
      | None -> ()
      | Some written ->
          (* The comments before [>=] belong to [>], not to [=]. *)
          (match !written with
          | whole :: rest -> written := { whole with token = angle } :: rest
          | [] -> assert false);
          remember parser);
      angle
  | _ -> expect parser Token.Greater expected

(* The [item]s of a list, separated by commas. The token that opens the list
   has been consumed, and the one that closes it, which [closed_by] tells and
   which is a parenthesis unless that is given, is left for the caller. *)
let comma_separated ?(closed_by = fun kind -> kind = Token.RParen) parser item =
  if closed_by (peek parser).kind then []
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

let parse_requirement ~in_bound parser =
  let tok = peek parser in
  match tok.kind with
  | UpperIdent name ->
      ignore (advance parser);
      if parser.current.kind <> Dot then Ast.Group (Ast.mk tok.location name)
      else
        let qualified, upper = qualified_name parser tok in
        if not upper then
          Diagnostics.fail qualified.name.location
            ~hint:
              (if in_bound then
                 "name the group, as in `e fits (File.Read)`, not an operation \
                  of it"
               else
                 "name the group, as in `uses File.Read`, not an operation of \
                  it")
            "the name of an effect group starts with an uppercase letter";
        Ast.QualifiedGroup qualified
  | LowerIdent name when name.[0] <> '_' ->
      no_question_mark tok "an effect variable";
      ignore (advance parser);
      Ast.EffectVariable (Ast.mk tok.location name)
  | _ ->
      Diagnostics.fail tok.location
        ~hint:
          (if in_bound then
             "list what the variable can include, as in `e fits (Time, rest)`"
           else
             "write `uses Read` for a group, or `uses e` to pass on what a \
              callback needs")
        (Printf.sprintf
           "expected an effect group or an effect variable, but found %s"
           (found tok))

(* [uses] has this meaning only after a parameter list, never after a
   result. The colon, equals sign, [where] or arrow ends the whole list. *)
let parse_uses parser =
  let rec loop taken =
    let item = parse_requirement ~in_bound:false parser in
    match parser.current.kind with
    | Comma ->
        ignore (advance parser);
        loop (item :: taken)
    | _ -> List.rev (item :: taken)
  in
  match parser.current.kind with
  | LowerIdent "uses" ->
      ignore (advance parser);
      loop []
  | _ -> []

(* A type. [ends] says that it is the last thing of its declaration, as the
   result of a foreign function is, so that the name which starts the next
   declaration can follow it. Anywhere else a name after a type is an argument
   written the way other languages apply a type. [lenient] says that the type
   is read on the way to an error about arguments in parentheses, so that a
   type inside it that is written the same way is read too: the hint then
   writes the whole type as it should be. *)
let rec parse_type ?(ends = false) ?(lenient = false) parser : Ast.type_expr =
  let tok = peek parser in
  (* [Int -> Int], as Elm and OCaml write it. The token is read directly:
     [peek] would report invalid input after the name before this. *)
  let not_a_parameter_list (ty : Ast.type_expr) =
    if parser.current.kind = Token.LowerIdent "uses" && not ends then
      Diagnostics.fail parser.current.location
        ~hint:
          "write `fun read() uses Read : Int` for a function or `() uses Read \
           -> Int` for its type"
        "`uses` goes after the parameters, not after the result";
    if parser.current.kind = Token.Arrow then
      Diagnostics.fail ty.location
        ~hint:(Printf.sprintf "write `(%s) -> …`" (Ast.type_expr_source ty))
        "the parameters of a function type go in parentheses";
    ty
  in
  match tok.kind with
  | UpperIdent name ->
      ignore (advance parser);
      (* A type of another module, [Shape.Shape]. From here on [name] is the
         type as it is written, with its module, and [named] builds the node. *)
      let name, last, named =
        match parser.current.kind with
        | Dot ->
            let qualified, is_upper = qualified_name parser tok in
            if not is_upper then
              Diagnostics.fail qualified.name.location
                ~hint:
                  (Printf.sprintf
                     "`%s` is a value or a function of `%s`, and a type is \
                      wanted here"
                     qualified.name.node qualified.qualifier.node)
                "type names start with an uppercase letter";
            ( Ast.qualified_source qualified,
              qualified.name.location,
              fun arguments -> Ast.TypeQualified (qualified, arguments) )
        | _ ->
            ( name,
              tok.location,
              fun arguments -> Ast.TypeName (Ast.mk tok.location name, arguments)
            )
      in
      let nothing_between (close : Token.token) =
        Diagnostics.fail
          (Location.merge tok.location close.location)
          ~hint:
            (Printf.sprintf
               "the types that `%s` is applied to go between the angle \
                brackets, as in `%s<Int>`"
               name name)
          (Printf.sprintf "`%s<>` has nothing between its angle brackets" name)
      in
      (* The arguments as Gleam writes them, [List(Int)]. The next token is
         the parenthesis. *)
      let in_parentheses () =
        ignore (advance parser);
        let arguments = comma_separated parser (parse_type ~lenient:true) in
        ignore
          (expect parser Token.RParen
             "`,` or `)` in this list of type arguments");
        arguments
      in
      let ty =
        (* The token is read directly here too. *)
        match parser.current.kind with
        | Less ->
            ignore (advance parser);
            let arguments =
              comma_separated ~closed_by:closes_angle parser
                (parse_type ~lenient)
            in
            let close =
              close_angle parser "`,` or `>` in this list of type arguments"
            in
            if arguments = [] then nothing_between close;
            Ast.mk
              (Location.merge tok.location close.location)
              (named arguments)
        | LessGreater ->
            (* [Option<>]. The lexer reads the two brackets as the operator
               that joins two [String]s. *)
            nothing_between parser.current
        | LParen when lenient ->
            Ast.mk
              (Location.merge tok.location last)
              (named (in_parentheses ()))
        | LParen ->
            (* [List(Int)], as Gleam applies a type. Nothing that follows a
               type is a [(]. Whatever is wrong between the parentheses is
               not reported: this is. *)
            let at = parser.current.location in
            let arguments =
              match Diagnostics.catch in_parentheses with
              | Ok (_ :: _ as arguments) ->
                  String.concat ", " (List.map Ast.type_expr_source arguments)
              | Ok [] | Error _ -> "…"
            in
            Diagnostics.fail at
              ~hint:(Printf.sprintf "write `%s<%s>`" name arguments)
              "the arguments of a type go in angle brackets"
        | LowerIdent next when ends || next = "uses" ->
            Ast.mk (Location.merge tok.location last) (named [])
        | UpperIdent _ | LowerIdent _ ->
            (* [Option a], as Elm and OCaml apply a type. *)
            let at = parser.current.location in
            let arguments = juxtaposed ~up_to_binding:false parser in
            Diagnostics.fail at
              ~hint:
                (Printf.sprintf "write `%s<%s>`" name
                   (String.concat ", " arguments))
              "the arguments of a type go in angle brackets"
        | _ -> Ast.mk (Location.merge tok.location last) (named [])
      in
      not_a_parameter_list ty
  | LowerIdent name when name.[0] = '_' ->
      (* Kept free, in case [_] comes to mean "infer this part". *)
      Diagnostics.fail tok.location
        ~hint:
          "a type variable starts with a lowercase letter, as in `a`; to have \
           a type inferred, leave the annotation out"
        (Printf.sprintf "expected a type, but found %s" (found tok))
  | LowerIdent name ->
      no_type_variable_asks tok;
      ignore (advance parser);
      not_a_parameter_list (Ast.mk tok.location (Ast.TypeVariable name))
  | LParen -> (
      ignore (advance parser);
      let params = comma_separated parser (parse_type ~lenient) in
      let close =
        expect parser Token.RParen "`,` or `)` in this list of parameter types"
      in
      let uses = parse_uses parser in
      match (peek parser).kind with
      | Arrow ->
          ignore (advance parser);
          (* The result is a whole type, so [->] groups to the right. *)
          let result = parse_type ~ends ~lenient parser in
          Ast.mk
            (Location.merge tok.location result.location)
            (Ast.TypeFunction (params, uses, result))
      | _ when uses <> [] ->
          Diagnostics.fail parser.current.location
            "expected `->` after the `uses` of a function type"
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
                  "finish the function type, as in `(Int, String) -> Bool`; \
                   two values together are a pair, whose type is written \
                   `Pair<Int, String>`")
            "parentheses in a type are only for the parameters of a function, \
             so `->` has to follow them")
  | _ ->
      Diagnostics.fail tok.location
        ?hint:
          (match tok.kind with
          | LBracket -> (
              (* [[Int]], as Haskell and Swift write the type of a list. *)
              match (peek_second parser).kind with
              | UpperIdent element | LowerIdent element ->
                  Some
                    (Printf.sprintf "the type of a list is written `List<%s>`"
                       element)
              | _ ->
                  Some
                    "the type of a list is written with its name, as in \
                     `List<Int>`")
          | _ -> None)
        (Printf.sprintf "expected a type such as `Int`, but found %s"
           (found tok))

(* What to say where a pattern reaches for the rest of a list the way another
   language does. *)
let rest_of_a_list =
  "the pattern for a first element and the rest of a list is `first :: rest`; \
   brackets hold a fixed number of elements"

(* Fail if what follows the constructor [name], which has just been consumed,
   is written beside it the way Elm and OCaml apply a constructor:
   [Circle 1]. The tokens are read directly: [peek] would report invalid
   input before this. *)
let not_side_by_side parser name =
  let side_by_side =
    match parser.current.kind with
    | UpperIdent _ -> not (takes_apart parser)
    | Int _ | Decimal _ | Float64 _ | String _ | Char _ -> true
    | LowerIdent "xor" -> false (* [True xor False] is for [parse_infix]. *)
    | LowerIdent name -> not (starts_a_declaration parser name)
    | _ -> false
  in
  if side_by_side then begin
    let at = parser.current.location in
    let arguments = juxtaposed ~up_to_binding:true parser in
    Diagnostics.fail at
      ~hint:
        (Printf.sprintf "write `%s(%s)`" name (String.concat ", " arguments))
      "the arguments of a constructor go in parentheses"
  end

(* Keep the programmer's spelling in a fix, but don't quote a whole block or
   break the backticks around an example. *)
let excerpt parser (at : Location.t) =
  if at.span.stop - at.span.start > 48 then None
  else
    let text = Lexer.text parser.lexer at.span in
    if String.exists (fun c -> c < ' ' || c = '`' || c = '\127') text then None
    else Some text

let in_hint parser (expr : Ast.expr) =
  Option.value (excerpt parser expr.location) ~default:"…"

(* Replace [part] inside a short expression, keeping e.g. the rest of the
   arguments, their labels and any parentheses. *)
let replacing parser (whole : Location.t) (part : Location.t) ~by =
  Option.map
    (fun text ->
      let before = part.span.start - whole.span.start in
      let after = part.span.stop - whole.span.start in
      String.sub text 0 before ^ by
      ^ String.sub text after (String.length text - after))
    (excerpt parser whole)

let pipes_into_a_call = "write `value |> f()` to call `f(value)`"

(* The right side of a [|>] parsed successfully but isn't a call. *)
let not_piped_into parser left (right : Ast.expr) =
  let value = in_hint parser left in
  let name_of (expr : Ast.expr) =
    match expr.node with
    | Var name | Constructor name -> Some name.node
    | QualifiedVar name | QualifiedConstructor name ->
        Some (Ast.qualified_source name)
    | _ -> None
  in
  (* In [f() + 1], the [+] and the call that it took for its left side. *)
  let rec taken (expr : Ast.expr) =
    match expr.node with
    | Binary (op, ({ node = Call (callee, _); _ } as call), _) ->
        Some (op.node, call, callee)
    | Binary (_, left, _) -> taken left
    | _ -> None
  in
  let needs_call ~hint =
    Diagnostics.fail right.location ~hint
      (match excerpt parser right.location with
      | Some text ->
          Printf.sprintf "`|>` needs a call on the right, not `%s`" text
      | None -> "the right side of `|>` must be a call")
  in
  match (name_of right, taken right, right.node) with
  | Some name, _, _ ->
      Diagnostics.fail right.location
        ~hint:
          (Printf.sprintf
             "write `%s |> %s()`; the pipe supplies the first argument" value
             name)
        (Printf.sprintf "`%s` needs parentheses after `|>`" name)
  | None, Some (op, call, callee), _ ->
      let symbol = Ast.binary_op_symbol op in
      let written =
        match excerpt parser call.location with
        | Some text -> text
        | None -> Option.value (name_of callee) ~default:"…" ^ "(…)"
      in
      let pipeline = Printf.sprintf "(%s |> %s)" value written in
      let example =
        match replacing parser right.location call.location ~by:pipeline with
        | Some fixed -> fixed
        | None -> Printf.sprintf "%s %s …" pipeline symbol
      in
      needs_call
        ~hint:
          (Printf.sprintf "put the pipeline in parentheses before `%s`: `%s`"
             symbol example)
  | None, None, Update { from; _ } ->
      let hint =
        match replacing parser right.location from.location ~by:value with
        | Some fixed ->
            Printf.sprintf "put the value after `..` instead: `%s`" fixed
        | None -> "put the value you want to copy after `..` instead"
      in
      Diagnostics.fail right.location ~hint
        "you can't pipe into a record update"
  | None, None, _ -> needs_call ~hint:pipes_into_a_call

(* Look for a [_] that marks where to pass the piped value, as in Gleam's
   [x |> f(a, _)]. Only a whole argument of the outer call counts. *)
let no_pipe_hole parser left =
  let lexer = Lexer.copy parser.lexer in
  (* [before] is the token in front of [tok], and [depth] counts the
     parentheses and brackets that are open: the arguments are at 1. *)
  let rec scan depth (before : Token.token_kind) (tok : Token.token) =
    let next = Lexer.next_token lexer in
    let go_on depth = scan depth tok.kind next in
    match tok.kind with
    | EOF | Error _ -> ()
    | LowerIdent name
      when name = Ast.unused && depth = 1
           && (match before with LParen | Comma | Equals -> true | _ -> false)
           && match next.kind with Comma | RParen -> true | _ -> false ->
        if before = LParen then
          Diagnostics.fail tok.location
            ~hint:
              (if next.kind = Comma then "remove `_` and the comma after it"
               else "remove `_` but keep the parentheses")
            "`|>` already supplies the first argument";
        let value = in_hint parser left in
        let call =
          if before = Equals && next.kind = RParen then
            replacing parser
              (Location.merge parser.current.location next.location)
              tok.location ~by:value
          else None
        in
        Diagnostics.fail tok.location
          ~hint:
            (match call with
            | Some call ->
                Printf.sprintf "call the function directly: `%s`" call
            | None ->
                Printf.sprintf "remove the pipe and pass `%s` in place of `_`"
                  value)
          "`|>` passes the first argument, not the one marked `_`"
    | LParen | LBracket -> go_on (depth + 1)
    | RParen | RBracket -> if depth > 1 then go_on (depth - 1)
    | (LowerIdent _ | UpperIdent _ | Dot) when depth = 0 -> go_on depth
    | _ when depth = 0 -> ()
    | _ -> go_on depth
  in
  scan 0 Token.Pipe parser.current

(* Fail because of [first] and [second], the two [>] or the two [<] that
   stand together after [left]: [f >> g] and [f << g], as Elm and F# make one
   function of two. With a number on either side they are more likely shifts,
   as in C. *)
let not_composed parser (left : Ast.expr) (first : Token.token)
    (second : Token.token) =
  let symbol = first.lexeme ^ second.lexeme in
  let after =
    let lexer = Lexer.copy parser.lexer in
    ignore (Lexer.next_token lexer);
    Lexer.next_token lexer
  in
  let hint =
    match (left.node, after.kind) with
    | Int _, _ | _, Int _ ->
        if symbol = "<<" then
          "after `import Bitwise`, write `Bitwise.shift_left(n, ~by = count)`"
        else
          "after `import Bitwise`, write `Bitwise.shift_right(n, ~by = count)` \
           to keep the sign or `Bitwise.shift_right_logical(n, ~by = count)` \
           to fill with zeros"
    | _ ->
        Printf.sprintf
          "no operator makes one function of two: for `f %s g`, write `fn (x) \
           -> %s`, or pipe a value through both, `x |> %s`"
          symbol
          (if symbol = ">>" then "g(f(x))" else "f(g(x))")
          (if symbol = ">>" then "f() |> g()" else "g() |> f()")
  in
  Diagnostics.fail
    (Location.merge first.location second.location)
    ~hint
    (Printf.sprintf "`%s` is not an operator in Midnite" symbol)

(* Fail if a doc comment stands in front of the next token, which starts a
   binding of a [let] block. *)
let no_local_doc parser =
  no_doc parser
    ~hint:
      "a doc comment is for what a file declares at its top level; start this \
       one with one `#`"
    "a declaration of a `let` block has no doc comment"

(* A [match] and a [handle] have different heads on their branches, but
   the same rules for the bars and the closing [end]. *)
let parse_branches parser (keyword : Token.token) ~shape branch =
  let rec more parsed =
    let tok = peek parser in
    match tok.kind with
    | Bar ->
        ignore (advance parser);
        more (branch () :: parsed)
    | End when parsed = [] ->
        Diagnostics.fail tok.location ~hint:shape
          (Printf.sprintf "this `%s` has no branches" keyword.lexeme)
    | End -> (List.rev parsed, advance parser)
    | _ when parsed = [] ->
        Diagnostics.fail tok.location
          ~hint:"every branch starts with `|`, the first one too"
          (Printf.sprintf
             "expected `|` in front of the first branch, but found %s"
             (found tok))
    | _ ->
        Diagnostics.fail tok.location
          ~related:
            [
              Diagnostics.related keyword.location
                (Printf.sprintf "this `%s` is still open" keyword.lexeme);
            ]
          ~hint:(Printf.sprintf "close the `%s` with `end`" keyword.lexeme)
          (Printf.sprintf "expected `|` or `end`, but found %s" (found tok))
  in
  more []

let rec parse_expr parser min_power : Ast.expr =
  let left = parse_prefix parser in
  parse_infix parser left min_power ~after_comparison:false

(* Extend [left] with the calls and binary operators that follow it, for as
   long as they bind at least as tightly as [min_power]. [after_comparison] is
   true when [left] is a comparison this loop has just built, which is how
   chains like [a < b < c] are caught. *)
and parse_infix parser (left : Ast.expr) min_power ~after_comparison =
  (* Invalid input ends the expression. It is not reported from here: whoever
     reads on reports it, and some of them have something better to say about
     it first, such as [parse_match] about a brace. *)
  let tok = parser.current in
  match tok.kind with
  | Error _ -> left
  | LowerIdent "xor" when not (starts_a_declaration parser "xor") ->
      Diagnostics.fail tok.location
        ~hint:
          "write `a /= b` for two Bools, or `Bitwise.bxor(a, ~mask = b)` for \
           two Ints after `import Bitwise`"
        "`xor` is not an operator in Midnite"
  | Bar when not parser.bar_is_read ->
      (* [numbers | List.map(f)], as a shell pipes, and [a | b] for [or]. *)
      Diagnostics.fail tok.location
        "`|` is not an operator in Midnite; write `|>` to pass a value to a \
         function, or `or` between two Bools"
  (* [f >> g]. The lexer leaves the two apart: a type that is written
     [List<List<Int>>] ends with two of them. *)
  | (Greater | Less)
    when let next = peek_second parser in
         next.kind = tok.kind
         && next.location.span.start = tok.location.span.stop ->
      not_composed parser left tok (peek_second parser)
  | Colon
    when match (peek_second parser).kind with
         | LowerIdent _ | LBracket | Int _ | Decimal _ | Float64 _ | String _
         | Char _ ->
             true
         | _ -> false ->
      (* [first : rest], as Haskell writes it. Nothing that follows an
         expression is a [:], and what comes after this one is not a type. *)
      Diagnostics.fail tok.location
        "`:` is not an operator in Midnite; write `::` to put an element in \
         front of a list"
  | LBracket when left.location.span.stop = tok.location.span.start ->
      no_index parser left
  | LBracket
    when match left.node with
         | Var _ | Constructor _ | QualifiedVar _ | QualifiedConstructor _ ->
             true
         | _ -> false ->
      (* [sum [1, 2]], as Elm and OCaml call a function. *)
      let name, what =
        match left.node with
        | Constructor name -> (name.node, "constructor")
        | QualifiedConstructor name -> (Ast.qualified_source name, "constructor")
        | Var name -> (name.node, "function")
        | QualifiedVar name -> (Ast.qualified_source name, "function")
        | _ -> ("f", "function")
      in
      Diagnostics.fail tok.location
        ~hint:(Printf.sprintf "write `%s([…])`" name)
        (Printf.sprintf "the arguments of a %s go in parentheses" what)
  | LParen when call_power >= min_power ->
      ignore (advance parser);
      let constructor =
        match left.node with
        | Constructor name -> Some name.node
        | QualifiedConstructor name -> Some (Ast.qualified_source name)
        | _ -> None
      in
      let constructs = Option.is_some constructor in
      let outside = parser.bar_is_read in
      parser.bar_is_read <- false;
      (* [Point(..point, x = 1)]. The token is read directly: [peek] reports
         a [..] anywhere else. *)
      let from =
        match (parser.current, constructor) with
        | { kind = Error _; lexeme = "..."; location }, Some name ->
            (* [Point(...point, x = 1)], as JavaScript spreads a value. *)
            Diagnostics.fail location
              ~hint:(Printf.sprintf "write `%s(..value, …)`" name)
              "the value that an update copies follows two dots, not three"
        | { kind = DotDot; location; _ }, _ ->
            if not constructs then
              Diagnostics.fail location
                ~hint:
                  "`..` copies the fields of a value into a new one, after the \
                   constructor of that value: `Point(..point, x = 1)`"
                "`..` stands in the parentheses of a constructor";
            read parser;
            let from = parse_expr parser 0 in
            let changes_none () =
              Diagnostics.fail
                (Location.merge location from.location)
                ~hint:
                  "an update gives at least one field a new value, as in \
                   `Point(..point, x = 1)`; without one, write the value \
                   itself"
                "this copies every field and changes none"
            in
            if (peek parser).kind = Token.RParen then changes_none ();
            ignore
              (expect parser Token.Comma
                 "`,` after the value that this `..` copies");
            (match parser.current with
            | { kind = RParen; _ } -> changes_none ()
            | { kind = DotDot; location; _ } ->
                Diagnostics.fail location
                  ~hint:
                    "to take fields from two values, read each one where it is \
                     given, as in `x = other.x`"
                  "an update copies the fields of one value"
            | _ -> ());
            Some from
        | _ -> None
      in
      let arguments = parse_arguments parser ~constructs in
      parser.bar_is_read <- outside;
      (* The arguments that are passed by name come last. *)
      ignore
        (List.fold_left
           (fun named (argument : Ast.argument) ->
             match (argument, named) with
             | Named _, _ -> true
             | (Positional { location; _ } | Field ({ location; _ }, _)), true
               ->
                 Diagnostics.fail location
                   ~hint:
                     "the arguments without a name come first, in the order of \
                      the parameters, and then the ones with a `~`"
                   "an argument without a name comes before the ones that are \
                    passed by name"
             | (Positional _ | Field _), false -> false)
           false arguments);
      let close =
        expect parser Token.RParen "`,` or `)` in this argument list"
      in
      let location = Location.merge left.location close.location in
      let call =
        Ast.mk location
          (match from with
          | None -> Ast.Call (left, arguments)
          | Some from ->
              Ast.Update { constructor = left; from; changes = arguments })
      in
      parse_infix parser call min_power ~after_comparison:false
  | Dot when call_power >= min_power -> (
      (* [value.field]. The tokens are read directly: [peek] reports a [.]
         anywhere else. A capitalised name in front of a dot never gets here:
         it is a module. *)
      read parser;
      let next = parser.current in
      match next.kind with
      | _ when next.location.position.line > tok.location.position.line ->
          (* The dot ends its line, as it does while a program is being
             written. The name on the next line is not what it reads. *)
          Diagnostics.fail tok.location
            "expected the name of a field after `.`, but the line ends here"
      | LowerIdent name when name <> Ast.unused ->
          if
            left.location.span.stop <> tok.location.span.start
            || tok.location.span.stop <> next.location.span.start
          then
            Diagnostics.fail tok.location
              ~hint:(Printf.sprintf "write `.%s` right after the value" name)
              "a field is read without spaces around the dot";
          no_question_mark next "a field"
            ~hint:
              (Printf.sprintf
                 "a `?` says that a function returns a Bool; a field has a \
                  name without one, such as `%s`");
          ignore (advance parser);
          let access =
            Ast.mk
              (Location.merge left.location next.location)
              (Ast.Access (left, Ast.mk next.location name))
          in
          parse_infix parser access min_power ~after_comparison:false
      | UpperIdent name ->
          Diagnostics.fail next.location
            ~hint:
              (Printf.sprintf
                 "a dot after a value reads a field, and the name of a field \
                  starts with a lowercase letter, as in `.%s`"
                 (String.uncapitalize_ascii name))
            (Printf.sprintf
               "expected the name of a field after `.`, but found %s"
               (found next))
      | Int _ ->
          (* [pair.0], as Rust and Swift read a part by its place. *)
          Diagnostics.fail next.location
            ~hint:
              "a field is read by its name; data without names is taken apart \
               with `match`"
            (Printf.sprintf
               "expected the name of a field after `.`, but found %s"
               (found next))
      | _ ->
          let next = peek parser in
          Diagnostics.fail next.location
            (Printf.sprintf
               "expected the name of a field after `.`, but found %s"
               (found next)))
  | Pipe when pipe_power >= min_power -> (
      (* [value |> f(a)]. What follows is a call, and the tokens that cannot
         start one are read directly, to say so before anything else is said
         about them. *)
      ignore (advance parser);
      let next = parser.current in
      (match next.kind with
      | Fn -> no_piped_fn parser left
      | Int _ | Decimal _ | Float64 _ | String _ | Char _ | LowerIdent _
      | UpperIdent _ | LBracket | LParen | Minus | MinusDot | Not | If | Let
      | Match | Handle | Tilde | MinIntMagnitude _ | Error _ ->
          ()
      | _ ->
          Diagnostics.fail next.location ~hint:pipes_into_a_call
            (Printf.sprintf "expected a call after `|>`, but found %s"
               (found next)));
      no_pipe_hole parser left;
      let right = parse_expr parser (pipe_power + 1) in
      match right.node with
      | Call (callee, arguments) ->
          let pipe =
            Ast.mk
              (Location.merge left.location right.location)
              (Ast.Pipe
                 { value = left; callee; arguments; call = right.location })
          in
          parse_infix parser pipe min_power ~after_comparison:false
      | _ -> not_piped_into parser left right)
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
          let binary =
            Ast.mk location (Ast.Binary (Ast.mk tok.location op, left, right))
          in
          parse_infix parser binary min_power
            ~after_comparison:(is_comparison op)
      | _ -> left)

(* A single parameter can often become a local binding. Don't suggest a
   binding that would shadow its input or name an anonymous function. *)
and no_piped_fn parser (left : Ast.expr) =
  let at = parser.current.location in
  let value = in_hint parser left in
  let can_bind name =
    match left.node with
    | Lambda _ -> false
    | _ -> name <> Ast.unused && not (Ast.mentions name left)
  in
  let hint =
    match Diagnostics.catch (fun () -> parse_lambda parser) with
    | Ok { node = Lambda ([ { name; annotation; _ } ], body); _ }
      when can_bind name.node ->
        let binding =
          match annotation with
          | None -> name.node
          | Some ty -> name.node ^ " : " ^ Ast.type_expr_source ty
        in
        Printf.sprintf "give the value a name with `let`: `let %s = %s in %s`"
          binding value (in_hint parser body)
    | _ -> Printf.sprintf "pipe into a named call, as in `%s |> f()`" value
  in
  Diagnostics.fail at ~hint "`fn` defines a function, but `|>` needs a call"

(* [xs[i + 1]]. Read the index only to suggest a call. Even a malformed
   index should leave the diagnostic at the opening bracket. *)
and no_index parser (value : Ast.expr) =
  let at = parser.current.location in
  let read_index () =
    ignore (advance parser);
    parse_expr parser 0
  in
  let index =
    match Diagnostics.catch read_index with
    | Ok index when parser.current.kind = RBracket -> in_hint parser index
    | _ -> "…"
  in
  let module_name, other =
    match value.node with
    | String _ -> ("String", "")
    | List _ -> ("List", "")
    | _ -> ("List", " for a list, `String.at` for text or `Bytes.at` for bytes")
  in
  Diagnostics.fail at
    ~hint:
      (Printf.sprintf
         "use `%s.at(%s, ~index = %s)`%s. The first index is 0; an invalid \
          index gives `None`"
         module_name (in_hint parser value) index other)
    "Midnite doesn't support indexing with brackets"

(* The start of an expression: a literal, a name, a parenthesized expression,
   a prefix operator, or a keyword form. *)
and parse_prefix parser : Ast.expr =
  (* [{ x = 0, y = 0 }], as Elm and JavaScript write a record. The token
     is read directly: [peek] would only say that the brace is unexpected. *)
  (match parser.current with
  | { kind = Error _; lexeme = "{"; location } ->
      Diagnostics.fail location
        ~hint:(if copies_in_braces parser then no_braces_to_copy else no_braces)
        "a value is not written between braces"
  | _ -> ());
  let tok = peek parser in
  (* A prefix operator whose symbol has just been consumed. *)
  let prefix op power =
    let operand = parse_expr parser power in
    let location = Location.merge tok.location operand.location in
    Ast.mk location (Ast.Unary (Ast.mk tok.location op, operand))
  in
  match tok.kind with
  | Int n ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Int n)
  | Decimal n ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Decimal n)
  | Float64 f ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Float64 f)
  | String text ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.String text)
  | Char character ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Char character)
  | LBracket -> parse_list parser
  | LowerIdent name when name = Ast.unused ->
      Diagnostics.fail tok.location
        ~hint:
          "`_` marks a parameter or a part of a pattern that is not used; give \
           it a name to use it"
        "`_` stands for something that is not used, so it has no value"
  | LowerIdent (("case" | "switch") as name)
    when reads_as_foreign_match parser tok ->
      Diagnostics.fail tok.location
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a match is written `match … with \
            | pattern -> … end`"
           name)
  | LowerIdent name ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.Var (Ast.mk tok.location name))
  | UpperIdent _ when (peek_second parser).kind = Token.Dot ->
      ignore (advance parser);
      let member (name : Ast.qualified) upper =
        let location = Location.merge tok.location name.name.location in
        if upper then begin
          not_side_by_side parser (Ast.qualified_source name);
          Ast.mk location (Ast.QualifiedConstructor name)
        end
        else Ast.mk location (Ast.QualifiedVar name)
      in
      let formula qualifier =
        ignore (advance parser);
        let body =
          where_a_bar parser ~is_read:false (fun () -> parse_expr parser 0)
        in
        let close =
          expect parser RParen "`)` to close this arithmetic expression"
        in
        Ast.mk
          (Location.merge tok.location close.location)
          (Ast.Arithmetic (qualifier, body))
      in
      qualified parser tok ~member ~arithmetic:(Some formula)
  | UpperIdent name ->
      ignore (advance parser);
      not_side_by_side parser name;
      Ast.mk tok.location (Ast.Constructor (Ast.mk tok.location name))
  | Match -> parse_match parser
  | Handle -> parse_handle parser
  | LParen ->
      ignore (advance parser);
      let inner =
        where_a_bar parser ~is_read:false (fun () -> parse_expr parser 0)
      in
      (* [(1, "one")], as most languages write a tuple. The token is read
         directly: the message is the one that [expect] gives. *)
      let close =
        expect parser Token.RParen "`)` to close this `(`"
          ?hint:
            (match parser.current.kind with
            | Comma ->
                Some
                  "parentheses around a value only group; two values together \
                   are a pair, written `Pair(first, second)`, and three or \
                   more belong in a type that names each one"
            | _ -> None)
      in
      (* Parentheses leave no node behind, but the location covers them. *)
      Ast.mk (Location.merge tok.location close.location) inner.node
  | Minus -> (
      ignore (advance parser);
      let next = after_minus parser in
      match next.kind with
      | MinIntMagnitude message ->
          read parser;
          (* The digits must be the entire operand. A power, call or field
             would take the positive number before the minus could. *)
          (match parser.current.kind with
          | Power ->
              Diagnostics.fail next.location
                ~hint:
                  (Printf.sprintf
                     "a power binds more tightly than `-`; write `(-%s) ^ …` \
                      to use the smallest Int as the base"
                     next.lexeme)
                message
          | PowerDot | LParen | Dot -> Diagnostics.fail next.location message
          | _ -> ());
          Ast.mk
            (Location.merge tok.location next.location)
            (Ast.Int Int64.min_int)
      | Decimal value -> (
          match (peek_second parser).kind with
          | Power | PowerDot -> prefix Ast.Negate negate_power
          | _ ->
              read parser;
              Ast.mk
                (Location.merge tok.location next.location)
                (Ast.Decimal (Decimal_literal.negate value)))
      | Float64 value -> (
          match (peek_second parser).kind with
          | Power | PowerDot ->
              (* The minus negates the whole power. Even a mistyped [^]
                 mustn't make the diagnostic put it on the base. *)
              prefix Ast.NegateFloat64 negate_power
          | _ ->
              read parser;
              Ast.mk
                (Location.merge tok.location next.location)
                (Ast.Float64 (-.value)))
      | _ -> prefix Ast.Negate negate_power)
  | MinusDot ->
      ignore (advance parser);
      prefix Ast.NegateFloat64 negate_power
  | Not ->
      ignore (advance parser);
      prefix Ast.Not not_power
  | If -> parse_if parser
  | Let -> parse_let parser
  | Fn -> parse_lambda parser
  | Tilde ->
      Diagnostics.fail tok.location
        ~hint:
          "a `~` marks an argument that a call passes by name, as in \
           `pad(text, ~width = 3)`, and the parameter that takes it"
        "a `~` stands in front of the name of a parameter or of an argument"
  | Pipe ->
      Diagnostics.fail tok.location ~hint:pipes_into_a_call
        "expected an expression, but found `|>`"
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

(* The arguments of a call. A name in front of a [=] is the name of a field:
   nothing else that starts an expression is followed by one. [constructs]
   says that the callee is written as a constructor. *)
and parse_arguments parser ~constructs : Ast.argument list =
  comma_separated parser (fun parser ->
      (* [Point(x = 1, ..point)]. The token is read directly: [peek] takes
         a [..] for a range. *)
      (match parser.current with
      | { kind = DotDot; location; _ } when constructs ->
          Diagnostics.fail location
            ~hint:
              "write the `..` and the value it copies first, as in \
               `Point(..point, x = 1)`"
            "the value that an update copies comes before the fields it changes"
      | _ -> ());
      let tok = peek parser in
      match (tok.kind, (peek_second parser).kind) with
      | LowerIdent name, Equals when name <> Ast.unused ->
          ignore (advance parser);
          ignore (advance parser);
          Ast.Field (Ast.mk tok.location name, parse_expr parser 0)
      | LowerIdent name, Colon when constructs && name <> Ast.unused ->
          (* [Point(x: 1)], as Swift and Gleam give a field. *)
          Diagnostics.fail (peek_second parser).location
            ~hint:
              (Printf.sprintf
                 "write `%s = …`; to put an element in front of a list, write \
                  `::`"
                 name)
            "a field is given its value with `=`, not `:`"
      | LowerIdent name, Colon when name <> Ast.unused ->
          (* [pad(text, width: 3)], as Swift passes an argument by name. *)
          Diagnostics.fail (peek_second parser).location
            ~hint:
              (Printf.sprintf
                 "an argument that is passed by name is written `~%s = …`" name)
            "`:` is not an operator in Midnite; write `::` to put an element \
             in front of a list"
      | Tilde, _ -> (
          ignore (advance parser);
          let name_tok = peek parser in
          match name_tok.kind with
          | LowerIdent name when name <> Ast.unused -> (
              tilde_touches tok name_tok name;
              if constructs then
                Diagnostics.fail tok.location
                  ~hint:
                    (Printf.sprintf
                       "write `%s = …`, or `%s` on its own for a variable of \
                        that name"
                       name name)
                  "the data of a constructor is given by name without a `~`";
              ignore (advance parser);
              let name = Ast.mk name_tok.location name in
              match (peek parser).kind with
              | Equals ->
                  ignore (advance parser);
                  Ast.Named (name, parse_expr parser 0)
              | Colon ->
                  (* [pad(text, ~width:3)], as OCaml passes one. *)
                  Diagnostics.fail (peek parser).location
                    ~hint:(Printf.sprintf "write `~%s = …`" name.node)
                    "an argument is given its value with `=`, not `:`"
              | _ ->
                  (* The variable of that name. *)
                  Ast.Named (name, Ast.mk name.location (Ast.Var name)))
          | _ when Option.is_some (Token.keyword name_tok.lexeme) ->
              (* [String.replace(text, ~each = "a", ~with = "b")]. No
                 parameter has the name of a keyword, so this is a guess at a
                 name of the library. *)
              Diagnostics.fail name_tok.location
                ?hint:
                  (if name_tok.kind = With then
                     Some
                       "`String.replace` takes what it puts in as `~by`: \
                        `String.replace(text, ~each = \"a\", ~by = \"b\")`"
                   else None)
                (Printf.sprintf
                   "`%s` is a reserved word, so no argument is given by that \
                    name"
                   name_tok.lexeme)
          | _ ->
              Diagnostics.fail name_tok.location
                (Printf.sprintf
                   "expected the name of a parameter after `~`, but found %s"
                   (found name_tok)))
      | _ -> Ast.Positional (parse_expr parser 0))

(* A list literal. The next token is the [[]. *)
and parse_list parser : Ast.expr =
  let open_tok = advance parser in
  let rec elements parsed =
    let parsed =
      where_a_bar parser ~is_read:true (fun () -> parse_expr parser 0) :: parsed
    in
    (* The token is read directly: [peek] would only say that a [;] is
       unexpected. *)
    match parser.current with
    | { kind = Comma; _ } -> (
        ignore (advance parser);
        match parser.current with
        | { kind = RBracket; location; _ } ->
            Diagnostics.fail location
              ~hint:"a list has no comma after its last element"
              "expected an element after `,`, but found `]`"
        | _ -> elements parsed)
    | { kind = RBracket; _ } -> (List.rev parsed, advance parser)
    | { kind = Error _; lexeme = ";"; location } ->
        (* [[1; 2]], as OCaml writes it. *)
        Diagnostics.fail location ~hint:"write a comma, as in `[1, 2, 3]`"
          "the elements of a list are separated by `,`, not `;`"
    | _ ->
        let tok = peek parser in
        Diagnostics.fail tok.location
          ?hint:
            (match tok.kind with
            | Bar ->
                (* [[first | rest]], as Elixir writes it, and a comprehension
                   as Haskell does. *)
                Some
                  "to put an element in front of a list, write `first :: \
                   rest`; there are no list comprehensions"
            | LowerIdent "for" ->
                Some
                  "there are no list comprehensions; `List.map(list, f)` and \
                   `List.filter(list, f)` do their work"
            | Int _ | Decimal _ | Float64 _ | String _ | Char _ | LowerIdent _
            | UpperIdent _ | LBracket ->
                Some "the elements of a list are separated by `,`"
            | _ -> None)
          (Printf.sprintf "expected `,` or `]` in this list, but found %s"
             (found tok))
  in
  match parser.current.kind with
  | RBracket ->
      let close = advance parser in
      Ast.mk (Location.merge open_tok.location close.location) (Ast.List [])
  | _ ->
      let elements, close = elements [] in
      Ast.mk
        (Location.merge open_tok.location close.location)
        (Ast.List elements)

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
  let params = comma_separated parser (parse_param ~of_fn:true) in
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
  | Where ->
      Diagnostics.fail tok.location
        ~hint:
          "a constraint is about a type variable, and only the signature of a \
           `fun` introduces one; write the constraint there"
        "an anonymous function takes no `where` clause"
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf
           "expected `->` after the parameters of this `fn`, but found %s"
           (found tok)));
  let body = parse_expr parser 0 in
  let location = Location.merge fn_tok.location body.location in
  Ast.mk location (Ast.Lambda (params, body))

(* A parameter of a [fun] or of an [fn]. Its type annotation is optional. A
   [~] in front of it gives it a name at the call, which only a function with
   a name of its own can have: [of_fn] says that this one has none. *)
and parse_param ?(of_fn = false) parser : Ast.param =
  let tok = peek parser in
  let plain ~named (tok : Token.token) name : Ast.param =
    no_question_mark tok "a parameter";
    ignore (advance parser);
    let annotation =
      match (peek parser).kind with
      | Colon ->
          ignore (advance parser);
          Some (parse_type parser)
      | _ -> None
    in
    { name = Ast.mk tok.location name; annotation; named }
  in
  match tok.kind with
  | LowerIdent name -> plain ~named:false tok name
  | Tilde -> (
      if of_fn then
        Diagnostics.fail tok.location
          ~hint:
            "a `~` gives a parameter a name for the calls of its function, and \
             an `fn` has no name to be called by; write the parameter on its \
             own"
          "a parameter of an `fn` has no `~`";
      ignore (advance parser);
      let name_tok = peek parser in
      match name_tok.kind with
      | LowerIdent name when name = Ast.unused ->
          Diagnostics.fail name_tok.location
            ~hint:
              "a call gives the argument by the name of the parameter; give it \
               one, or leave out the `~`"
            "a parameter with a `~` needs a name"
      | LowerIdent name ->
          tilde_touches tok name_tok name;
          plain ~named:true name_tok name
      | _ ->
          Diagnostics.fail name_tok.location
            (Printf.sprintf
               "expected the name of a parameter after `~`, but found %s"
               (found name_tok)))
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected a parameter name, but found %s" (found tok))

(* The parameters of a [fun] or of a [foreign fun], up to the [)]. The ones
   that a call gives by name come after the others. *)
and parse_params parser : Ast.param list =
  let params = comma_separated parser parse_param in
  let rec check ~named (params : Ast.param list) =
    match (params, named) with
    | [], _ -> ()
    | ({ named = true; name; _ } : Ast.param) :: rest, None ->
        check ~named:(Some name.node) rest
    | ({ named = false; name; _ } : Ast.param) :: _, Some named ->
        Diagnostics.fail name.location
          ~hint:
            (Printf.sprintf
               "move `%s` in front of `~%s`, or give it a `~` as well" name.node
               named)
          "a parameter without a `~` comes before the ones that have one"
    | _ :: rest, _ -> check ~named rest
  in
  check ~named:None params;
  params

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

(* A match. Its branches are a list, so unlike [if], [let] and [fn] it has a
   closing keyword, and what follows [end] can be a call or an operator. *)
and parse_match parser : Ast.expr =
  let match_tok = advance parser in
  let shape = "a match looks like `match x with | pattern -> … end`" in
  (* From here to the [end], a [|] that follows an expression starts a
     branch, or is for this to report. *)
  let outside = parser.bar_is_read in
  parser.bar_is_read <- true;
  let subject = parse_expr parser 0 in
  (* [match x {], as Rust writes it. The token is read directly: [peek] would
     only say that the brace is unexpected. *)
  (match parser.current with
  | { kind = Error _; lexeme = "{"; location } ->
      Diagnostics.fail location
        ~hint:(shape ^ ", without braces")
        "expected `with` after the value to match, but found `{`"
  | _ -> ());
  ignore
    (expect parser Token.With ~hint:shape "`with` after the value to match");
  let branch () =
    let pattern = parse_pattern parser in
    let tok = peek parser in
    (match tok.kind with
    | Arrow -> ignore (advance parser)
    | If | LowerIdent "when" ->
        Diagnostics.fail tok.location
          ~hint:
            "a branch has no condition of its own; test inside it, as in `| n \
             -> if n > 0 then … else …`"
          (Printf.sprintf "expected `->` after this pattern, but found %s"
             (found tok))
    | Bar ->
        Diagnostics.fail tok.location
          ~hint:"a branch has one pattern; write a branch for each"
          "expected `->` after this pattern, but found `|`"
    | _ ->
        Diagnostics.fail tok.location
          ?hint:
            (match tok.kind with
            | Colon ->
                (* [first : rest], as Haskell writes it. *)
                Some
                  "the pattern for a first element and the rest of a list \
                   takes two colons: `first :: rest`"
            | PlusPlus ->
                Some
                  "a pattern cannot split a list where two were appended; \
                   match its first element and the rest with `first :: rest`"
            | _ -> None)
          (Printf.sprintf "expected `->` after this pattern, but found %s"
             (found tok)));
    { Ast.pattern; body = parse_expr parser 0 }
  in
  let branches, end_tok = parse_branches parser match_tok ~shape branch in
  parser.bar_is_read <- outside;
  Ast.mk
    (Location.merge match_tok.location end_tok.location)
    (Ast.Match { keyword = match_tok.location; subject; branches })

(* A branch answers one operation for all its arguments. Its head is
   neither a pattern nor a call: even a named argument binds by position. *)
and parse_handle parser : Ast.expr =
  let start = advance parser in
  let shape =
    "a handler looks like `handle run() with | Clock.now() -> 42 end`"
  in
  let outside = parser.bar_is_read in
  parser.bar_is_read <- true;
  let target = parse_expr parser 0 in
  ignore
    (expect parser Token.With ~hint:shape
       "`with` after the expression to handle");
  (* Every branch starts with a bar. Keep the missing-bar diagnostic for
     [with op() -> ...], which cannot be a state binding. *)
  let state =
    let tok = peek parser in
    let hint = "give the initial state after `with`, as in `with count = 0`" in
    match tok.kind with
    | LowerIdent name when (peek_second parser).kind <> LParen ->
        if name = Ast.unused then
          Diagnostics.fail tok.location ~hint
            "`_` cannot name the state of a handler";
        no_question_mark tok "a state name";
        ignore (advance parser);
        ignore
          (expect parser Token.Equals ~hint "`=` after the name of the state");
        (match (peek parser).kind with
        | Bar | End | EOF ->
            Diagnostics.fail parser.current.location ~hint
              "expected the initial state after `=`"
        | _ -> ());
        let initial = parse_expr parser 0 in
        (match parser.current.kind with
        | LowerIdent _ when (peek_second parser).kind = Equals ->
            Diagnostics.fail parser.current.location
              ~hint:"use a `Pair` or a type of your own to keep several values"
              "a handler has only one state binding"
        | _ -> ());
        Some (Ast.mk tok.location name, initial)
    | UpperIdent _ when (peek_second parser).kind = Equals ->
        Diagnostics.fail tok.location ~hint
          "the name of the state starts with a lowercase letter"
    | _ -> None
  in
  let parameter parser =
    let tok = peek parser in
    match tok.kind with
    | LowerIdent name ->
        no_question_mark tok "a parameter";
        ignore (advance parser);
        (match parser.current.kind with
        | Colon ->
            Diagnostics.fail parser.current.location
              ~hint:
                "the declaration of the operation already gives the type of \
                 each argument"
              "a parameter of a handler branch takes no annotation"
        | _ -> ());
        Ast.mk tok.location name
    | Tilde ->
        Diagnostics.fail tok.location
          ~hint:
            "name the arguments in declaration order, without `~`; a call to \
             the operation still needs the `~`"
          "a parameter of a handler branch has no `~`"
    | _ ->
        Diagnostics.fail tok.location
          ~hint:
            "a branch answers every call of its operation; to test an \
             argument, use a `match` in the answer"
          (Printf.sprintf "expected a parameter name or `_`, but found %s"
             (found tok))
  in
  let branch () =
    let tok = peek parser in
    let operation =
      match tok.kind with
      | LowerIdent name when name <> Ast.unused ->
          ignore (advance parser);
          Ast.mk tok.location (Ast.Var (Ast.mk tok.location name))
      | UpperIdent _ when (peek_second parser).kind = Dot ->
          ignore (advance parser);
          let name, upper = qualified_name parser tok in
          if upper then
            Diagnostics.fail name.name.location ~hint:shape
              "the name of an operation starts with a lowercase letter";
          Ast.mk
            (Location.merge tok.location name.name.location)
            (Ast.QualifiedVar name)
      | LowerIdent _ ->
          Diagnostics.fail tok.location
            ~hint:
              "name each operation; to pass a call on, call the operation in \
               its answer"
            "a `handle` has no catch-all branch"
      | _ ->
          Diagnostics.fail tok.location ~hint:shape
            (Printf.sprintf
               "expected the name of an operation after `|`, but found %s"
               (found tok))
    in
    ignore
      (expect parser Token.LParen ~hint:shape
         "`(` after the name of the operation");
    let params = comma_separated parser parameter in
    ignore (expect parser Token.RParen "`,` or `)` in this parameter list");
    ignore
      (expect parser Token.Arrow ~hint:shape
         "`->` after the parameters of this operation");
    { Ast.operation; params; answer = parse_expr parser 0 }
  in
  let branches, last = parse_branches parser start ~shape branch in
  parser.bar_is_read <- outside;
  Ast.mk
    (Location.merge start.location last.location)
    (Ast.Handle { keyword = start.location; target; state; branches })

(* A pattern. [::] groups from the right, as it does in an expression, so the
   pattern after it is a whole pattern. *)
and parse_pattern parser : Ast.pattern =
  let first = parse_pattern_start parser in
  (* The token is read directly: what follows a pattern is for the caller to
     report. *)
  match parser.current.kind with
  | ColonColon ->
      ignore (advance parser);
      let rest = parse_pattern parser in
      Ast.mk
        (Location.merge first.location rest.location)
        (Ast.PatternCons (first, rest))
  | _ -> first

(* A pattern that [::] can stand next to: one for the start of a [String],
   ["http:" <> rest], or else an operand. [<>] binds more tightly than [::],
   as it does in an expression. The pattern has a literal on its left and a
   name or [_] on its right, and every other way to write a [<>] in a pattern
   is reported here, so that the message is the same inside another pattern.
   The tokens are read directly: what follows a pattern is for the caller to
   report. *)
and parse_pattern_start parser : Ast.pattern =
  let left = parse_pattern_operand parser in
  let example =
    "`\"http:\" <> rest` matches a String that starts with `http:`"
  in
  (* The name that stands after a [<>], if one does, for a hint to end with. *)
  let rest_after_joiner () =
    match (parser.current.kind, (peek_second parser).kind) with
    | LessGreater, LowerIdent name -> Printf.sprintf " <> %s" name
    | _ -> ""
  in
  match (parser.current.kind, left.node) with
  | LessGreater, PatternString text -> (
      ignore (advance parser);
      let tok = peek parser in
      match tok.kind with
      | LowerIdent name ->
          if name <> Ast.unused then no_question_mark tok "a name in a pattern";
          ignore (advance parser);
          let rest =
            Ast.mk tok.location
              (if name = Ast.unused then Ast.PatternWildcard
               else Ast.PatternName (Ast.mk tok.location name))
          in
          let whole = Location.merge left.location tok.location in
          if text = "" then
            Diagnostics.fail whole
              ~hint:(Printf.sprintf "write `%s`" name)
              (Printf.sprintf "`\"\" <> %s` matches every String" name);
          (match parser.current.kind with
          | LessGreater ->
              Diagnostics.fail parser.current.location
                ~hint:
                  "nothing can be joined to it; take the rest apart in the \
                   branch, where `String.ends_with?` asks about its end"
                (Printf.sprintf
                   "`%s` is the whole rest of the String, so the pattern ends \
                    there"
                   name)
          | _ -> ());
          Ast.mk whole (Ast.PatternPrefix (text, rest))
      | String other ->
          ignore (advance parser);
          Diagnostics.fail
            (Location.merge left.location tok.location)
            ~hint:
              (Printf.sprintf "write `%s%s`"
                 (Token.string_literal (text ^ other))
                 (rest_after_joiner ()))
            "two literals that are joined in a pattern are written as one"
      | _ ->
          Diagnostics.fail tok.location
            ~hint:
              (example
             ^ ", and `rest` is the name of what follows; `_` in its place \
                names nothing")
            (Printf.sprintf
               "expected a name or `_` after `<>` in this pattern, but found %s"
               (found tok)))
  | LessGreater, PatternChar character ->
      let text = Buffer.create 4 in
      Buffer.add_utf_8_uchar text character;
      let rest =
        match rest_after_joiner () with "" -> " <> rest" | rest -> rest
      in
      Diagnostics.fail left.location
        ~hint:
          (Printf.sprintf "write `%s%s`"
             (Token.string_literal (Buffer.contents text))
             rest)
        "a Char is not a String, and a String starts with a String"
  | LessGreater, _ ->
      ignore (advance parser);
      Diagnostics.fail left.location
        ~hint:
          (match (left.node, parser.current.kind) with
          | (PatternName _ | PatternWildcard), String suffix ->
              Printf.sprintf
                "a name there has nowhere to stop: %s; \
                 `String.ends_with?(text, ~suffix = %s)` asks about the end of \
                 one"
                example
                (Token.string_literal suffix)
          | (PatternName _ | PatternWildcard), _ ->
              "a name there has nowhere to stop: " ^ example
          | _ -> example)
        "only a String literal can stand on the left of `<>` in a pattern"
  | ((PlusPlus | Plus) as joiner), PatternString text ->
      let symbol = match joiner with Plus -> "+" | _ -> "++" in
      let rest =
        match (peek_second parser).kind with
        | LowerIdent name -> name
        | _ -> "rest"
      in
      Diagnostics.fail parser.current.location
        ~hint:
          (Printf.sprintf "write `%s <> %s`" (Token.string_literal text) rest)
        (Printf.sprintf
           "two Strings are joined with `<>`, in a pattern too, and not with \
            `%s`"
           symbol)
  | _ -> left

(* A pattern that [<>] or [::] can stand next to. *)
and parse_pattern_operand parser : Ast.pattern =
  let tok = peek parser in
  let no_decimals at =
    Diagnostics.fail at
      ~hint:
        "match a name and compare it in the branch, as in `| x -> if x == 1.5 \
         then … else …`"
      "a Decimal cannot be a pattern"
  in
  let no_floats (at : Location.t) =
    Diagnostics.fail at
      ~hint:
        "match a name and compare it in the branch, as in `| x -> if \
         Float64.equal?(x, 1.5f64) then … else …` after `import Float64`"
      "a Float64 cannot be a pattern"
  in
  (* ['a'..'z'] and [1..5], as Rust and Elixir match a range. [low] is the
     literal that has just been read, from [from] on, and a name that the
     hint can give to what is matched. The tokens are read directly: [peek]
     has a message of its own for a [..], which is about an expression. *)
  let no_ranges ?(from = tok.location) (low : string) name =
    match parser.current.kind with
    | DotDot ->
        let dots = parser.current in
        read parser;
        let high = parser.current in
        let whole, bounds =
          match high.kind with
          | Char _ | Int _ ->
              ( Location.merge from high.location,
                Printf.sprintf
                  ", as in `| %s -> if %s <= %s and %s <= %s then … else …`"
                  name low name name high.lexeme )
          | _ -> (Location.merge from dots.location, "")
        in
        Diagnostics.fail whole
          ~hint:
            (Printf.sprintf "match a name and compare it in the branch%s" bounds)
          "a range cannot be a pattern"
    | _ -> ()
  in
  match tok.kind with
  | LowerIdent name when name = Ast.unused ->
      ignore (advance parser);
      Ast.mk tok.location Ast.PatternWildcard
  | LowerIdent name ->
      no_question_mark tok "a name in a pattern";
      ignore (advance parser);
      Ast.mk tok.location (Ast.PatternName (Ast.mk tok.location name))
  | UpperIdent name -> (
      ignore (advance parser);
      (* A constructor of another module, [Shape.Circle]. From here on [name]
         is the constructor as it is written, with its module, [last] is where
         it ends, and [constructed] builds the node. *)
      let name, last, constructed =
        match parser.current.kind with
        | Dot ->
            let qualified, is_upper = qualified_name parser tok in
            if not is_upper then
              Diagnostics.fail qualified.name.location
                ~hint:
                  "a pattern takes a value apart by its constructor, which \
                   starts with an uppercase letter; to compare with a value, \
                   match a name and compare the two in the branch"
                (Printf.sprintf
                   "`%s` is not a constructor, so it cannot be a pattern"
                   (Ast.qualified_source qualified));
            ( Ast.qualified_source qualified,
              qualified.name.location,
              fun arguments -> Ast.PatternQualified (qualified, arguments) )
        | _ ->
            ( name,
              tok.location,
              fun arguments ->
                Ast.PatternConstructor (Ast.mk tok.location name, arguments) )
      in
      let alone = Location.merge tok.location last in
      (* The token is read directly, as after a constructor in an expression. *)
      match parser.current.kind with
      | LParen ->
          ignore (advance parser);
          (* A name in front of a [=] is the name of a field. *)
          let argument parser =
            let tok = peek parser in
            match (tok.kind, (peek_second parser).kind) with
            | LowerIdent field, Equals when field <> Ast.unused ->
                ignore (advance parser);
                ignore (advance parser);
                Ast.PatternField
                  (Ast.mk tok.location field, parse_pattern parser)
            | Tilde, LowerIdent field ->
                Diagnostics.fail tok.location
                  ~hint:
                    (Printf.sprintf
                       "write `%s = …`, or `%s` on its own to give the part \
                        that name"
                       field field)
                  "a field is matched by name without a `~`"
            | LowerIdent field, Colon when field <> Ast.unused ->
                (* [Circle(radius: r)], as Swift and Gleam match a field. *)
                Diagnostics.fail (peek_second parser).location
                  ~hint:
                    (Printf.sprintf
                       "write `%s = …`; the pattern for a first element and \
                        the rest of a list takes two colons: `first :: rest`"
                       field)
                  "a field is matched with `=`, not `:`"
            | _ -> Ast.PatternPositional (parse_pattern parser)
          in
          let arguments = comma_separated parser argument in
          let close = expect parser Token.RParen "`,` or `)` in this pattern" in
          let location = Location.merge tok.location close.location in
          if arguments = [] then
            Diagnostics.fail location
              ~hint:(Printf.sprintf "write `%s`" name)
              "a constructor without data is written without parentheses";
          Ast.mk location (constructed arguments)
      | LowerIdent "when" ->
          (* A guard, which the caller reports. *)
          Ast.mk alone (constructed [])
      | Int _ | Decimal _ | Float64 _ | String _ | Char _ | UpperIdent _
      | LowerIdent _ ->
          (* [Circle radius], as Elm and OCaml write it. Nothing that follows
             a pattern is a name or a number. *)
          let at = parser.current.location in
          let arguments = juxtaposed ~up_to_binding:false parser in
          Diagnostics.fail at
            ~hint:
              (Printf.sprintf "write `%s(%s)`" name
                 (String.concat ", " arguments))
            "the arguments of a constructor go in parentheses"
      | _ -> Ast.mk alone (constructed []))
  | Int n ->
      ignore (advance parser);
      no_ranges tok.lexeme "n";
      Ast.mk tok.location (Ast.PatternInt n)
  | Minus -> (
      ignore (advance parser);
      let number = after_minus parser in
      let location = Location.merge tok.location number.location in
      let negative n =
        read parser;
        no_ranges ("-" ^ number.lexeme) "n";
        Ast.mk location (Ast.PatternInt n)
      in
      match number.kind with
      | Int n -> negative (Int64.neg n)
      | MinIntMagnitude _ -> negative Int64.min_int
      | Decimal _ -> no_decimals location
      | Float64 _ -> no_floats location
      | _ ->
          Diagnostics.fail number.location
            (Printf.sprintf
               "expected a number after `-` in this pattern, but found %s"
               (found number)))
  | Decimal _ -> no_decimals tok.location
  | Float64 _ -> no_floats tok.location
  | String text ->
      ignore (advance parser);
      Ast.mk tok.location (Ast.PatternString text)
  | Char character ->
      ignore (advance parser);
      no_ranges tok.lexeme "c";
      Ast.mk tok.location (Ast.PatternChar character)
  | LBracket -> parse_list_pattern parser
  | LParen -> (
      (* Parentheses group, as they do in an expression. They leave no node
         behind, but the location covers them. *)
      ignore (advance parser);
      let inner = parse_pattern parser in
      let close = peek parser in
      match close.kind with
      | RParen ->
          ignore (advance parser);
          Ast.mk (Location.merge tok.location close.location) inner.node
      | _ ->
          Diagnostics.fail close.location
            ?hint:
              (match close.kind with
              | Comma ->
                  Some
                    "parentheses in a pattern only group, as in `(first :: \
                     rest) :: others`; two values together are a pair, which \
                     is matched with `Pair(first, second)`"
              | _ -> None)
            (Printf.sprintf "expected `)` to close this `(`, but found %s"
               (found close)))
  | _ ->
      Diagnostics.fail tok.location
        ?hint:
          (match tok.kind with
          | Else -> Some "the branch that matches everything else is `| _ -> …`"
          | Times -> Some rest_of_a_list
          | _ -> None)
        (Printf.sprintf "expected a pattern, but found %s" (found tok))

(* The pattern for a list of a fixed number of elements. The next token is the
   [[]. *)
and parse_list_pattern parser : Ast.pattern =
  let open_tok = advance parser in
  let rec elements parsed =
    (* [[first, ...rest]], as JavaScript writes it, and [[first, ..]], as Rust
       does. The token is read directly: the lexer has its own message for
       the dots, which is about an expression. *)
    (match parser.current with
    | { kind = DotDot; location; _ }
    | { kind = Error _; lexeme = "..."; location } ->
        Diagnostics.fail location ~hint:rest_of_a_list
          (Printf.sprintf "expected a pattern, but found `%s`"
             parser.current.lexeme)
    | _ -> ());
    let parsed = parse_pattern parser :: parsed in
    match parser.current with
    | { kind = Comma; _ } -> (
        ignore (advance parser);
        match parser.current with
        | { kind = RBracket; location; _ } ->
            Diagnostics.fail location
              ~hint:"a list has no comma after its last element"
              "expected a pattern after `,`, but found `]`"
        | _ -> elements parsed)
    | { kind = RBracket; _ } -> (List.rev parsed, advance parser)
    | { kind = Error _; lexeme = ";"; location } ->
        Diagnostics.fail location ~hint:"write a comma, as in `[first, second]`"
          "the elements of a list are separated by `,`, not `;`"
    | _ ->
        let tok = peek parser in
        Diagnostics.fail tok.location
          ?hint:
            (match tok.kind with
            | Bar ->
                (* [[first | rest]], as Elixir writes it. *)
                Some rest_of_a_list
            | _ -> None)
          (Printf.sprintf "expected `,` or `]` in this pattern, but found %s"
             (found tok))
  in
  match parser.current.kind with
  | RBracket ->
      let close = advance parser in
      Ast.mk
        (Location.merge open_tok.location close.location)
        (Ast.PatternList [])
  | _ ->
      let elements, close = elements [] in
      Ast.mk
        (Location.merge open_tok.location close.location)
        (Ast.PatternList elements)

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
    | LowerIdent "effect" when group_name (peek_second parser).kind ->
        Diagnostics.fail tok.location
          ~hint:
            "move it out of the `let` block; its operations can be used \
             anywhere in the file"
          "an effect group is declared at the top level of a file, not inside \
           a `let` block"
    | LowerIdent (("constraint" | "implement") as name)
      when group_name (peek_second parser).kind ->
        Diagnostics.fail tok.location
          ~hint:"move it out of the `let` block; it applies to the whole file"
          (Printf.sprintf
             "`%s` belongs at the top level of a file, not inside a `let` block"
             name)
    | LowerIdent _ | Fun ->
        no_local_doc parser;
        declarations
          (Ast.Declared (parse_declaration ~doc:None parser) :: parsed)
    | UpperIdent _ ->
        no_local_doc parser;
        declarations (parse_pattern_binding parser :: parsed)
    | LParen ->
        (* [(low, high) = bounds(numbers)], as a language with tuples takes
           one apart. After another binding this is never reached: the
           parenthesis reads as a call of what that binding ends with. *)
        Diagnostics.fail tok.location
          ~hint:
            "a binding starts with a name, or with a constructor that takes a \
             value apart; two values together are a pair, taken apart with \
             `Pair(first, second) = …`"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
    | LBracket ->
        Diagnostics.fail tok.location
          ~hint:
            "a binding takes a value apart only with a pattern that matches \
             every value, and a list can always be longer or shorter; use a \
             `match`"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
    | String _ when (peek_second parser).kind = LessGreater ->
        (* ["http:" <> rest = url]. *)
        Diagnostics.fail tok.location
          ~hint:
            "a binding takes a value apart only with a pattern that matches \
             every value, and a String may start with something else; use a \
             `match`"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
    | Equals ->
        (* [(low, high) = …] after another binding, which has been read as a
           call, or a pattern that is no binding at all. *)
        Diagnostics.fail tok.location
          ~hint:
            "a binding starts with a name, or with a constructor that takes a \
             value apart, as in `Pair(first, second) = …`; parentheses at the \
             start of a line continue the line before"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
    | Type ->
        Diagnostics.fail tok.location
          ~hint:
            "move it out of the `let` block; a type can be used anywhere in \
             the file"
          "a type is declared at the top level of a file, not inside a `let` \
           block"
    | _ ->
        Diagnostics.fail tok.location
          ~hint:"a `let` block looks like `let x = 1 in x + 1`"
          (Printf.sprintf "expected a binding or `in`, but found %s" (found tok))
  in
  let declarations = declarations [] in
  let body = parse_expr parser 0 in
  let location = Location.merge let_tok.location body.location in
  Ast.mk location (Ast.Let (declarations, body))

(* A capitalised name cannot continue the expression before it. Read the
   pattern once, then let the delimiter say what it has to match. *)
and parse_pattern_binding parser : Ast.local =
  let pattern = parse_pattern parser in
  let tok = peek parser in
  match tok.kind with
  | Equals ->
      ignore (advance parser);
      parse_taken_apart parser pattern
  | Less when starts_left_arrow tok parser.lexer ->
      let arrow = take_left_arrow parser in
      if not (names_a_success pattern) then
        Diagnostics.fail pattern.location
          ~hint:
            "write `Some(value) <- …` for an `Option` or `Ok(value) <- …` for \
             a `Result`; use `=` to bind the whole answer"
          needs_success;
      Ast.Fallible { pattern; arrow; body = parse_expr parser 0 }
  | Colon ->
      Diagnostics.fail tok.location
        ~hint:
          "the names get their types from the value that is taken apart; leave \
           the annotation out, or annotate that value where it is declared"
        "a binding that takes a value apart has no annotation"
  | _ when names_a_success pattern ->
      let written = Ast.pattern_source pattern in
      Diagnostics.fail tok.location
        ~hint:(Printf.sprintf "write `%s <- …` to bind a success" written)
        (Printf.sprintf "expected `<-` after the pattern `%s`, but found %s"
           written (found tok))
  | _ ->
      let written = Ast.pattern_source pattern in
      Diagnostics.fail tok.location
        ~hint:
          (Printf.sprintf
             "a capitalised name at the start of a binding is a pattern that \
              takes a value apart, as in `%s = …`; a value or a function has a \
              lowercase name"
             (match pattern.node with
             | PatternConstructor (_, _ :: _) | PatternQualified (_, _ :: _) ->
                 written
             | _ -> "Pair(first, second)"))
        (Printf.sprintf "expected `=` after the pattern `%s`, but found %s"
           written (found tok))

(* [Pair(evens, odds) = body]. A pattern before [=] is there for its names,
   unless its whole pattern is [Unit]. In particular [Pair(Unit, _)] gives no
   name to anything. Before [<-] even [Ok(_)] has work to do. *)
and parse_taken_apart parser (pattern : Ast.pattern) : Ast.local =
  let rec names (pattern : Ast.pattern) =
    match pattern.node with
    | PatternName _ -> true
    | PatternWildcard | PatternInt _ | PatternString _ | PatternChar _ -> false
    | PatternPrefix (_, rest) -> names rest
    | PatternList parts -> List.exists names parts
    | PatternCons (first, rest) -> names first || names rest
    | PatternConstructor (_, arguments) | PatternQualified (_, arguments) ->
        List.exists
          (fun argument -> names (Ast.pattern_argument_value argument))
          arguments
  in
  (if not (names pattern) then
     match pattern.node with
     | PatternConstructor ({ node = "Unit"; _ }, [])
     | PatternQualified
         ({ qualifier = { node = "Unit"; _ }; name = { node = "Unit"; _ } }, [])
       ->
         ()
     | PatternConstructor (constructor, []) ->
         Diagnostics.fail pattern.location
           ~hint:
             (Printf.sprintf
                "the name of a value starts with a lowercase letter: write `%s \
                 = …`"
                (String.uncapitalize_ascii constructor.node))
           (Printf.sprintf
              "a capitalised name is a constructor, so the binding of `%s` \
               gives no name to anything"
              constructor.node)
     | _ when names_a_success pattern ->
         Diagnostics.fail pattern.location
           ~hint:
             "use `<-` to require success, as in `Ok(Unit) <- …` or `Some(_) \
              <- …`, or use a `match` to handle both cases"
           "`=` binds the whole answer, not just the success"
     | _ ->
         Diagnostics.fail pattern.location
           ~hint:
             "a pattern in a binding is there to name the parts of a value; \
              name the part that is needed, or leave the binding out"
           "this binding gives no name to anything");
  let body = parse_expr parser 0 in
  Ast.TakenApart { pattern; body }

(* A declaration, at the top level of a file or inside a [let] block. The
   caller has checked that the next token is a lowercase name or [fun], and
   has taken the doc comment above it, which only a declaration at the top
   level has. *)
and parse_declaration ~doc parser : Ast.decl =
  match (peek parser).kind with
  | Fun -> parse_function ~doc parser
  | _ -> parse_value ~doc parser

and parse_value ~doc parser : Ast.decl =
  let follows_on_same_line =
    (peek parser).location.position.line = parser.previous_line
  in
  let name_tok = advance parser in
  let name = name_tok.lexeme in
  if starts_left_arrow parser.current parser.lexer then begin
    ignore (take_left_arrow parser);
    Diagnostics.fail name_tok.location
      ~hint:
        (Printf.sprintf
           "in a `let` block, write `Some(%s) <- …` for an `Option` or `Ok(%s) \
            <- …` for a `Result`"
           name name)
      needs_success
  end;
  if name = Ast.unused then
    Diagnostics.fail name_tok.location
      ~hint:
        "`_` marks a parameter or a part of a pattern that is not used; a \
         value is declared to be used, so give it a name"
      "`_` cannot name a value";
  (* [data Shape = …] and [enum Shape { … }]. The token is read directly:
     [peek] would report invalid input after the name before this. *)
  (match (name, parser.current.kind) with
  | ("data" | "enum"), UpperIdent type_name ->
      Diagnostics.fail name_tok.location
        ~hint:(Printf.sprintf "write `type %s = …`" type_name)
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a type is declared with `type`"
           name)
  | ("record" | "struct"), UpperIdent type_name ->
      Diagnostics.fail name_tok.location ~hint:(a_record type_name)
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a type is declared with `type`"
           name)
  | ("open" | "use" | "using" | "require"), UpperIdent module_name ->
      (* How OCaml, Rust, C# and Elixir bring a module in. *)
      Diagnostics.fail name_tok.location
        ~hint:
          (Printf.sprintf
             "write `import %s` above the first declaration of the file, and \
              then `%s.name` for a name of the module"
             module_name module_name)
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a module is imported with \
            `import`"
           name)
  | "include", UpperIdent module_name ->
      Diagnostics.fail name_tok.location
        ~hint:
          (Printf.sprintf
             "a module exposes only what it declares; write `import %s` in \
              each file that uses it"
             module_name)
        "`include` is not a keyword in Midnite; a module is imported with \
         `import`"
  | "from", UpperIdent module_name ->
      (* [from Shape import area], as Python writes it. *)
      Diagnostics.fail name_tok.location
        ~hint:(Printf.sprintf "write `import %s exposing (…)`" module_name)
        "`from` is not a keyword in Midnite; a module is imported with `import`"
  | "defmodule", UpperIdent module_name ->
      Diagnostics.fail name_tok.location
        ~hint:
          (Printf.sprintf
             "the module `%s` is the file `%s.nite`, which starts with `module \
              %s exposing (…)`"
             module_name module_name module_name)
        "`defmodule` is not a keyword in Midnite; a module is a file"
  | ("pub" | "public" | "export"), (Fun | Type | LowerIdent _) ->
      Diagnostics.fail name_tok.location
        ~hint:
          "leave it out, and list the name in the header of the file: `module \
           Name exposing (…)`"
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a module exposes the names that \
            its header lists"
           name)
  | "private", (Fun | Type | LowerIdent _) ->
      Diagnostics.fail name_tok.location ~hint:"leave it out"
        "`private` is not a keyword in Midnite; everything in a module is \
         private unless its header lists it"
  | ("external" | "extern"), (Fun | LowerIdent _) ->
      (* How OCaml, Rust and C declare a function that is defined elsewhere. *)
      Diagnostics.fail name_tok.location
        ~hint:
          "a function is defined in Midnite, with `fun name(…) = …`; one that \
           the compiler supplies is a `foreign fun`, which only the standard \
           library declares"
        (Printf.sprintf
           "`%s` is not a keyword in Midnite; a program cannot declare a \
            function that is defined somewhere else"
           name)
  | "opaque", Type ->
      Diagnostics.fail name_tok.location
        ~hint:
          "leave it out, and list the type alone in the header, as in \
           `exposing (Name)`; `Name(..)` would expose its constructors too"
        "`opaque` is not a keyword in Midnite; a type is opaque when the \
         header lists it without its constructors"
  | _ -> ());
  let annotation =
    match (peek parser).kind with
    | Colon ->
        ignore (advance parser);
        Some (parse_type parser)
    | _ -> None
  in
  let tok = peek parser in
  (match tok.kind with
  | Equals ->
      no_question_mark name_tok "a value";
      ignore (advance parser)
  | LParen when annotation = None ->
      Diagnostics.fail name_tok.location
        ~hint:(Printf.sprintf "write `fun %s(…) : Type = …`" name)
        (Printf.sprintf
           "`%s(` looks like the start of a function, but functions are \
            declared with `fun`"
           name)
  | Where ->
      Diagnostics.fail tok.location
        ~hint:
          "a constraint is about a type variable, and a value has one type, so \
           it has none; only a `fun` takes a `where` clause"
        (Printf.sprintf "the value `%s` cannot have a `where` clause" name)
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
    (Ast.Value { doc; name = Ast.mk name_tok.location name; annotation; body })

and parse_function ~doc parser : Ast.decl =
  let fun_tok = advance parser in
  let name_tok =
    let tok = peek parser in
    match tok.kind with
    | LowerIdent name when name = Ast.unused ->
        Diagnostics.fail tok.location
          ~hint:"`_` marks a parameter or a part of a pattern that is not used"
          "`_` cannot name a function"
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
  let params = parse_params parser in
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
  let uses = parse_uses parser in
  let return_type =
    match (peek parser).kind with
    | Colon ->
        ignore (advance parser);
        Some (parse_type parser)
    | _ -> None
  in
  not_a_fat_arrow ();
  let constraints =
    match (peek parser).kind with Where -> parse_constraints parser | _ -> []
  in
  not_a_fat_arrow ();
  let hint =
    match (return_type, constraints, (peek parser).kind) with
    | None, [], Arrow ->
        (* The return type as Rust, Python and others write it. *)
        Some
          (Printf.sprintf
             "a return type is written after `:`, as in `fun %s(…) : Int = …`"
             name)
    | _, _ :: _, Colon ->
        Some
          (Printf.sprintf
             "the return type goes before `where`, as in `fun %s(…) : Int \
              where a : Eq = …`"
             name)
    | _, _ :: _, LowerIdent _
      when (peek_second parser).kind = Token.LowerIdent "fits" ->
        Some
          "constraints are separated by commas, as in `where a : Eq, e fits \
           (Time)`"
    | _, _ :: _, LowerIdent _ when (peek_second parser).kind = Token.Colon ->
        Some
          "constraints are separated by commas, as in `where a : Eq, b : \
           Comparable`"
    | _, _ :: _, (And | Where) ->
        Some
          "one `where` lists every constraint, separated by commas, as in \
           `where a : Eq, b : Comparable`"
    | _, _ :: _, Plus ->
        (* [T: Eq + Ord], as Rust writes it. *)
        Some
          "separate constraints with commas; `Comparable` already includes `Eq`"
    | _ -> None
  in
  ignore
    (expect ?hint parser Token.Equals
       (Printf.sprintf "`=` before the body of `%s`" name));
  let body = parse_expr parser 0 in
  let location = Location.merge fun_tok.location body.location in
  Ast.mk location
    (Ast.Function
       {
         doc;
         name = Ast.mk name_tok.location name;
         params;
         uses;
         return_type;
         constraints;
         body;
       })

(* The [where] clause of a [fun]: its constraints, separated by commas. What
   follows the last one is left for the caller, which expects the [=] of the
   function. That token is read directly, so that the caller is the one to
   report invalid input there. *)
and parse_constraints parser : Ast.constraint_decl list =
  ignore (advance parser);
  let rec loop parsed =
    let next = parse_constraint parser in
    match parser.current.kind with
    | Comma ->
        ignore (advance parser);
        loop (next :: parsed)
    | _ -> List.rev (next :: parsed)
  in
  loop []

and parse_constraint parser : Ast.constraint_decl =
  let tok = peek parser in
  match tok.kind with
  | LowerIdent name
    when name.[0] <> '_' && (peek_second parser).kind = Token.LowerIdent "fits"
    ->
      no_question_mark tok "an effect variable";
      ignore (advance parser);
      ignore (advance parser);
      let first =
        expect parser Token.LParen "`(` after `fits`"
          ~hint:
            (Printf.sprintf
               "put the allowance in parentheses, as in `%s fits (Time)`" name)
      in
      let groups = comma_separated parser (parse_requirement ~in_bound:true) in
      let last = expect parser Token.RParen "`,` or `)` in this `fits`" in
      Fits
        {
          variable = Ast.mk tok.location name;
          allowance =
            Ast.mk (Location.merge first.location last.location) groups;
        }
  | LowerIdent name when name.[0] <> '_' -> (
      no_type_variable_asks tok;
      ignore (advance parser);
      let hint =
        match (peek parser).kind with
        | Comma ->
            Printf.sprintf
              "each type variable takes its own constraint, as in `%s : Eq, b \
               : Eq`"
              name
        | _ ->
            Printf.sprintf
              "a constraint says what a type variable has to be, as in `%s : \
               Eq`"
              name
      in
      ignore
        (expect ~hint parser Token.Colon
           (Printf.sprintf "`:` after the type variable `%s`" name));
      let named = peek parser in
      match named.kind with
      | UpperIdent _ ->
          TypeConstraint
            {
              variable = Ast.mk tok.location name;
              constraint_name = parse_constraint_name parser;
            }
      | LowerIdent written ->
          Diagnostics.fail named.location
            ~hint:
              (Printf.sprintf
                 "the name of a constraint starts with an uppercase letter, \
                  like `%s`"
                 (String.capitalize_ascii written))
            (Printf.sprintf "expected a constraint, but found %s" (found named))
      | _ ->
          Diagnostics.fail named.location
            (Printf.sprintf "expected a constraint such as `Eq`, but found %s"
               (found named)))
  | UpperIdent _ when (peek_second parser).kind = Token.LowerIdent "fits" ->
      Diagnostics.fail tok.location
        ~hint:
          "an effect variable starts with a lowercase letter, as in `e fits \
           (Time)`"
        (Printf.sprintf "expected an effect variable, but found %s" (found tok))
  | UpperIdent name ->
      (* [Eq a], as Haskell writes it, [Eq(a)] or [Eq<a>], or [T : Eq], as
         Rust does. The tokens after the name are read from a copy of the
         lexer. *)
      let lexer = Lexer.copy parser.lexer in
      let second = Lexer.next_token lexer in
      let third = Lexer.next_token lexer in
      let variable_first variable =
        Printf.sprintf
          "a constraint names the type variable first: write `%s : %s`" variable
          name
      in
      Diagnostics.fail tok.location
        ~hint:
          (match (second.kind, third.kind) with
          | Colon, _ ->
              Printf.sprintf
                "a type variable starts with a lowercase letter, as in `%s`"
                (String.uncapitalize_ascii name)
          | LowerIdent variable, _ | (LParen | Less), LowerIdent variable ->
              variable_first variable
          | _ -> "a constraint names the type variable first, as in `a : Eq`")
        (Printf.sprintf "expected a type variable, but found %s" (found tok))
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected a constraint such as `a : Eq`, but found %s"
           (found tok))

and parse_constraint_name parser =
  let first = advance parser in
  match first.kind with
  | UpperIdent _ when parser.current.kind = Dot ->
      let qualified, upper = qualified_name parser first in
      if not upper then
        Diagnostics.fail qualified.name.location
          "the name of a constraint starts with an uppercase letter";
      Ast.QualifiedConstraint qualified
  | UpperIdent name -> Ast.Constraint (Ast.mk first.location name)
  | _ ->
      Diagnostics.fail first.location
        "expected a constraint such as `Comparable`"

let parse_type_parameter parser : string Ast.located =
  let tok = peek parser in
  match tok.kind with
  | LowerIdent name when name.[0] <> '_' ->
      no_type_variable_asks tok;
      ignore (advance parser);
      Ast.mk tok.location name
  | _ ->
      Diagnostics.fail tok.location
        ~hint:
          "the parameters of a type are type variables, which start with a \
           lowercase letter, as in `type Option<a> = …`"
        (Printf.sprintf "expected a type parameter, but found %s" (found tok))

(* Fail if a doc comment stands in front of the next token, which starts
   [what], a constructor or a field of the type [type_name]. Each will have a
   doc comment of its own; until then nothing would read one. *)
let no_doc_yet parser ~type_name what =
  no_doc parser
    ~hint:
      (Printf.sprintf
         "say it in the doc comment of `type %s`, or start this one with one \
          `#`"
         type_name)
    (Printf.sprintf "a %s has no doc comment of its own yet" what)

(* A constructor in the declaration of the type [type_name]. *)
let parse_constructor parser ~type_name : Ast.constructor_decl =
  no_doc_yet parser ~type_name "constructor";
  let tok = peek parser in
  match tok.kind with
  | UpperIdent name -> (
      ignore (advance parser);
      let constructor fields last : Ast.constructor_decl =
        {
          name = Ast.mk tok.location name;
          fields;
          location = Location.merge tok.location last;
        }
      in
      (* [Circle Int], as Elm writes it, and [Rect of float * float], as
         OCaml does. A lowercase name can also be the next declaration. The
         tokens are read directly: [peek] would report invalid input before
         this. *)
      let side_by_side =
        match parser.current.kind with
        | UpperIdent _ -> true
        | LowerIdent next -> not (starts_a_declaration parser next)
        | _ -> false
      in
      match parser.current.kind with
      | LParen ->
          let open_tok = advance parser in
          (* A type, or a name for the data and then its type:
             [radius : Float64]. Each comes with where it starts. *)
          let field parser : Ast.field_decl * Location.t =
            no_doc_yet parser ~type_name "field";
            let tok = peek parser in
            match (tok.kind, (peek_second parser).kind) with
            | LowerIdent field, Colon ->
                if field = Ast.unused then
                  Diagnostics.fail tok.location
                    ~hint:
                      "`_` marks a parameter or a part of a pattern that is \
                       not used; give the data a name, or write its type alone"
                    "`_` cannot name the data of a constructor";
                no_question_mark tok "a field"
                  ~hint:
                    (Printf.sprintf
                       "a `?` says that a function returns a Bool; name the \
                        field `%s`");
                ignore (advance parser);
                ignore (advance parser);
                ( {
                    name = Some (Ast.mk tok.location field);
                    field_type = parse_type parser;
                  },
                  tok.location )
            | Tilde, LowerIdent field ->
                Diagnostics.fail tok.location
                  ~hint:
                    (Printf.sprintf
                       "write `%s : …`; a `~` is for a parameter of a `fun`"
                       field)
                  "the data of a constructor is named without a `~`"
            | LowerIdent field, Equals ->
                (* [Circle(radius = Float64)] *)
                Diagnostics.fail (peek_second parser).location
                  ~hint:
                    (Printf.sprintf
                       "write `%s : …`; a `:` gives a type and a `=` gives a \
                        value"
                       field)
                  "the type of a field follows a `:`, not a `=`"
            | _ ->
                let ty = parse_type parser in
                (* [Circle(Radius : Float64)] *)
                (match (ty.node, parser.current.kind) with
                | Ast.TypeName (field, []), Colon ->
                    Diagnostics.fail tok.location
                      ~hint:
                        (Printf.sprintf "write `%s : …`"
                           (String.uncapitalize_ascii field.node))
                      "the name of a field starts with a lowercase letter"
                | _ -> ());
                ({ name = None; field_type = ty }, tok.location)
          in
          let fields = comma_separated parser field in
          let close =
            expect parser Token.RParen
              (Printf.sprintf "`,` or `)` in the data of `%s`" name)
          in
          if fields = [] then
            Diagnostics.fail
              (Location.merge open_tok.location close.location)
              ~hint:(Printf.sprintf "write `%s`" name)
              "a constructor without data is written without parentheses";
          (* All of the data has a name, or none of it has. *)
          let named ((field : Ast.field_decl), _) = Option.is_some field.name in
          (match
             List.find_opt
               (fun field -> named field <> named (List.hd fields))
               fields
           with
          | Some (_, at) ->
              Diagnostics.fail at
                ~hint:"a constructor names all of its data or none of it"
                (Printf.sprintf "`%s` names some of its data and not the rest"
                   name)
          | None -> ());
          constructor (List.map fst fields) close.location
      | Less | LessGreater ->
          (* [type Names = List<String>], which reads as an alias, and
             [type Shape = Circle<Float64>]. Whatever is wrong between the
             brackets is not reported: this is. *)
          let at = parser.current.location in
          let data =
            match
              Diagnostics.catch (fun () ->
                  ignore (advance parser);
                  let data =
                    comma_separated ~closed_by:closes_angle parser parse_type
                  in
                  ignore (close_angle parser "`>`");
                  data)
            with
            | Ok (_ :: _ as data) ->
                String.concat ", " (List.map Ast.type_expr_source data)
            | Ok [] | Error _ -> "…"
          in
          Diagnostics.fail at
            ~hint:
              (Printf.sprintf
                 "if `%s` is a constructor, its data goes in parentheses: \
                  `%s(%s)`; if `%s<%s>` is meant as a type, there are no type \
                  aliases, and a constructor gives it a name of its own: \
                  `%s(%s<%s>)`"
                 name name data name data type_name name data)
            "angle brackets apply a type, and what stands here is a constructor"
      | _ when side_by_side ->
          let at = parser.current.location in
          let as_in_ocaml = parser.current.kind = Token.LowerIdent "of" in
          if as_in_ocaml then read parser;
          let rec fields taken =
            match juxtaposed ~up_to_binding:true parser with
            | [] -> taken
            | more -> (
                let taken = taken @ more in
                match parser.current.kind with
                | Times ->
                    read parser;
                    fields taken
                | _ -> taken)
          in
          let fields, after =
            match fields [] with
            | [] -> ([ "…" ], "")
            | fields when as_in_ocaml ->
                (* OCaml's [float] is binary64, not a type named [Float]. *)
                let translate = function
                  | "float" -> "Float64"
                  | other -> String.capitalize_ascii other
                in
                let after =
                  if List.mem "float" fields then
                    " after `import Float64 exposing (Float64)`"
                  else ""
                in
                (List.map translate fields, after)
            | fields -> (fields, "")
          in
          Diagnostics.fail at
            ~hint:
              (Printf.sprintf "write `%s(%s)`%s" name
                 (String.concat ", " fields)
                 after)
            "the data of a constructor goes in parentheses"
      | _ -> constructor [] tok.location)
  | LowerIdent next when not (starts_a_declaration parser next) ->
      Diagnostics.fail tok.location
        "constructor names start with an uppercase letter"
  | _ ->
      (* This includes a lowercase name that starts the next declaration. *)
      Diagnostics.fail tok.location
        ~hint:
          "a type lists its constructors, as in `type Shape = Circle(Int) | \
           Square(Int)`"
        (Printf.sprintf "expected a constructor, but found %s" (found tok))

(* A type declaration, with the doc comment above it. The next token is
   [type]. *)
let parse_type_declaration ~doc parser : Ast.type_decl =
  let type_tok = advance parser in
  let name_tok =
    let tok = peek parser in
    match tok.kind with
    | UpperIdent _ -> advance parser
    | LowerIdent "alias" ->
        Diagnostics.fail tok.location
          ~hint:
            "to give a type a name of its own, wrap it in a constructor, as in \
             `type Meters = Meters(Int)`"
          "there are no type aliases"
    | LowerIdent _ ->
        Diagnostics.fail tok.location
          "type names start with an uppercase letter"
    | _ ->
        Diagnostics.fail tok.location
          (Printf.sprintf "expected a type name after `type`, but found %s"
             (found tok))
  in
  let name = name_tok.lexeme in
  let params =
    let nothing_between ~brackets (open_tok : Token.token) (close : Token.token)
        =
      Diagnostics.fail
        (Location.merge open_tok.location close.location)
        ~hint:
          (Printf.sprintf
             "a type without parameters is written without %s: `type %s = …`"
             brackets name)
        (Printf.sprintf "`%s` has nothing between its %s" name brackets)
    in
    (* [type Option(a)], as Gleam writes it, and [type Option a], as Elm
       does. The next token is the parenthesis or the first name. *)
    let not_in_angle_brackets () =
      let at = parser.current.location in
      let rec names taken =
        match parser.current.kind with
        | LowerIdent name | UpperIdent name ->
            read parser;
            names (name :: taken)
        | LParen | Comma ->
            read parser;
            names taken
        | _ -> List.rev taken
      in
      let names = match names [] with [] -> [ "a" ] | names -> names in
      Diagnostics.fail at
        ~hint:
          (Printf.sprintf "write `type %s<%s> = …`" name
             (String.concat ", " names))
        "the parameters of a type go in angle brackets"
    in
    (* The token is read directly: [peek] would report invalid input after
       the name before the messages here. *)
    match parser.current.kind with
    | Less ->
        let open_tok = advance parser in
        let params =
          comma_separated ~closed_by:closes_angle parser parse_type_parameter
        in
        let close =
          close_angle parser "`,` or `>` in this list of type parameters"
        in
        if params = [] then
          nothing_between ~brackets:"angle brackets" open_tok close;
        params
    | LessGreater ->
        (* [type Option<> = …]. The lexer reads the two brackets as the
           operator that joins two [String]s. *)
        nothing_between ~brackets:"angle brackets" parser.current parser.current
    | LParen when (peek_second parser).kind = Token.RParen ->
        let open_tok = advance parser in
        nothing_between ~brackets:"parentheses" open_tok parser.current
    | LParen -> not_in_angle_brackets ()
    | LowerIdent _
      when parser.current.location.position.line
           = name_tok.location.position.line ->
        (* A name on a later line is more likely the next declaration, after
           a type that was left unfinished. *)
        not_in_angle_brackets ()
    | _ -> []
  in
  ignore
    (expect parser Token.Equals
       (Printf.sprintf "`=` before the constructors of `%s`" name));
  (* [type Point = { x : Float64 }], as Elm writes a record. The token is read
     directly: [peek] would only say that the brace is unexpected. *)
  (match parser.current with
  | { kind = Error _; lexeme = "{"; location } ->
      Diagnostics.fail location ~hint:(a_record name)
        "a type is not declared between braces"
  | _ -> ());
  (* A [|], which stands between two constructors and can stand in front of
     the first one as well. *)
  let bar () =
    (* The doc comment of a constructor stands above its [|]. *)
    no_doc_yet parser ~type_name:name "constructor";
    advance parser
  in
  (* The [|] in front of the first constructor is for a type with more than
     one, and whether a type has more shows after the first. *)
  let leading =
    match (peek parser).kind with Bar -> Some (bar ()) | _ -> None
  in
  let rec constructors parsed =
    let constructor = parse_constructor parser ~type_name:name in
    let tok = peek parser in
    match (tok.kind, leading, parsed) with
    | Bar, _, _ ->
        ignore (bar ());
        constructors (constructor :: parsed)
    | Comma, _, _ ->
        Diagnostics.fail tok.location
          ~hint:(Printf.sprintf "write `type %s = First | Second`" name)
          "the constructors of a type are separated by `|`, not `,`"
    | _, Some (leading : Token.token), [] ->
        Diagnostics.fail leading.location
          ~hint:
            (Printf.sprintf
               "write `type %s = %s%s`; a `|` in front of the first \
                constructor is for a type with more than one"
               name constructor.name.node
               (match constructor.fields with [] -> "" | _ -> "(…)"))
          "the constructor of a type with one has no `|` in front of it"
    | _ -> (List.rev (constructor :: parsed), constructor.location)
  in
  let constructors, last = constructors [] in
  {
    Ast.doc;
    name = Ast.mk name_tok.location name;
    params;
    constructors;
    location = Location.merge type_tok.location last;
  }

(* The name of a module, after the keyword [after], which is [module] or
   [import]: a capitalised name, or several with dots between them and no
   whitespace. The dots are read directly: [peek] reports one anywhere else. *)
let parse_module_name parser ~after : string Ast.located =
  let tok = peek parser in
  match tok.kind with
  | UpperIdent _ ->
      ignore (advance parser);
      let rec rest (last : Token.token) names =
        match parser.current.kind with
        | Dot -> (
            let dot = parser.current in
            read parser;
            let written = String.concat "." (List.rev names) in
            let next = parser.current in
            let glued =
              last.location.span.stop = dot.location.span.start
              && dot.location.span.stop = next.location.span.start
            in
            match next.kind with
            | UpperIdent name when glued ->
                ignore (advance parser);
                rest next (name :: names)
            | (UpperIdent name | LowerIdent name)
              when (not glued) && name <> Ast.unused ->
                Diagnostics.fail dot.location
                  ~hint:(Printf.sprintf "write `%s.%s`" written name)
                  "the name of a module is written without spaces around its \
                   dots"
            | LowerIdent name when name <> Ast.unused ->
                Diagnostics.fail next.location
                  ~hint:
                    (if after = "import" then
                       Printf.sprintf
                         "`%s.%s` is a name of the module `%s`; write `import \
                          %s`, and then `%s.%s` where it is used"
                         written name written written written name
                     else
                       Printf.sprintf "write `module %s.%s`" written
                         (String.capitalize_ascii name))
                  "every part of a module's name starts with an uppercase \
                   letter"
            | Times when after = "import" ->
                (* [import Shape.*], as Java brings in everything. *)
                Diagnostics.fail
                  (Location.merge dot.location next.location)
                  ~hint:
                    (Printf.sprintf
                       "write `import %s` and then `%s.name`, or list the \
                        names to use on their own, as in `import %s exposing \
                        (area, Shape)`"
                       written written written)
                  "an import lists every name it brings in"
            | _ ->
                let next = peek parser in
                Diagnostics.fail next.location
                  (Printf.sprintf "expected a name after `%s.`, but found %s"
                     written (found next)))
        | _ -> (last, List.rev names)
      in
      let last, names = rest tok [ tok.lexeme ] in
      Ast.mk
        (Location.merge tok.location last.location)
        (String.concat "." names)
  | LowerIdent name when name <> Ast.unused ->
      Diagnostics.fail tok.location
        ~hint:
          (Printf.sprintf "write `%s %s`" after (String.capitalize_ascii name))
        "module names start with an uppercase letter"
  | String _ ->
      (* [import "shape"], as Go and JavaScript name what they import. *)
      Diagnostics.fail tok.location
        ~hint:
          (Printf.sprintf
             "write `%s Shape` for the module in the file `Shape.nite`" after)
        "a module goes by its name, not by a path in quotes"
  | _ ->
      Diagnostics.fail tok.location
        (Printf.sprintf "expected a module name after `%s`, but found %s" after
           (found tok))

(* The list of names after [exposing], which is the next token, and where the
   list ends. [in_header] tells the header of [module_name] from an import of
   it. *)
let parse_exposing parser ~in_header ~module_name :
    Ast.exposed list * Location.t =
  ignore (advance parser);
  let example =
    if in_header then
      Printf.sprintf "module %s exposing (area, Shape)" module_name
    else Printf.sprintf "import %s exposing (area, Shape)" module_name
  in
  let open_tok =
    expect parser Token.LParen "`(` after `exposing`"
      ~hint:(Printf.sprintf "the names go in parentheses, as in `%s`" example)
  in
  (* The tokens are read directly: [peek] has its own message for a [..]. *)
  (match parser.current with
  | { kind = DotDot; location; _ } ->
      (* Everything, as Elm writes it. *)
      if in_header then
        Diagnostics.fail location
          ~hint:
            (Printf.sprintf
               "list the names that other modules can use, as in `%s`; what is \
                not listed stays private"
               example)
          "a module lists every name it exposes"
      else
        Diagnostics.fail location
          ~hint:
            (Printf.sprintf
               "list the names to use without `%s.` in front, as in `%s`; \
                every other name of the module is written `%s.name`"
               module_name example module_name)
          "an import lists every name it brings in"
  | { kind = RParen; location; _ } ->
      Diagnostics.fail
        (Location.merge open_tok.location location)
        ~hint:
          (if in_header then
             Printf.sprintf
               "list what other modules can use, as in `%s`; a file that \
                nothing imports needs no header"
               example
           else
             Printf.sprintf
               "write `import %s` on its own to use its names as `%s.name`"
               module_name module_name)
        "this list of names is empty"
  | _ -> ());
  let item parser : Ast.exposed =
    let tok = peek parser in
    match tok.kind with
    | LowerIdent name when name <> Ast.unused ->
        ignore (advance parser);
        (match parser.current with
        | { kind = As; location; _ } ->
            Diagnostics.fail location
              ~hint:
                (if in_header then
                   Printf.sprintf
                     "a module exposes a name as it is declared; rename the \
                      declaration of `%s` instead"
                     name
                 else
                   Printf.sprintf
                     "leave `%s` out of the list and write `%s.%s` where it is \
                      used"
                     name module_name name)
              "a name in this list cannot be given another name"
        | _ -> ());
        Ast.ExposedValue (Ast.mk tok.location name)
    | UpperIdent name -> (
        ignore (advance parser);
        let all_or_none =
          Printf.sprintf
            "write `%s(..)` for the type with all of its constructors, or `%s` \
             for the type alone"
            name name
        in
        match parser.current.kind with
        | LParen -> (
            ignore (advance parser);
            match parser.current.kind with
            | DotDot ->
                read parser;
                let close =
                  expect parser Token.RParen
                    (Printf.sprintf "`)` after `%s(..`" name)
                in
                Ast.ExposedUpper
                  {
                    name = Ast.mk tok.location name;
                    members = true;
                    location = Location.merge tok.location close.location;
                  }
            | UpperIdent _ | RParen ->
                (* [Shape(Circle)], one constructor at a time. *)
                Diagnostics.fail parser.current.location ~hint:all_or_none
                  "a type comes with all of its constructors or with none"
            | LowerIdent operation ->
                Diagnostics.fail parser.current.location
                  ~hint:
                    (if in_header then
                       Printf.sprintf
                         "write `%s(..)` to expose the group with all its \
                          operations"
                         name
                     else
                       Printf.sprintf
                         "write `%s(..)` for all the operations, or list `%s` \
                          on its own"
                         name operation)
                  (Printf.sprintf "expected `..` after `%s(`, but found %s" name
                     (found parser.current))
            | Error _ when parser.current.lexeme = "..." ->
                (* The lexer's message for three dots is about lists. *)
                Diagnostics.fail parser.current.location ~hint:all_or_none
                  (Printf.sprintf "expected `..` after `%s(`, but found `...`"
                     name)
            | _ ->
                let next = peek parser in
                Diagnostics.fail next.location ~hint:all_or_none
                  (Printf.sprintf "expected `..` after `%s(`, but found %s" name
                     (found next)))
        | _ ->
            Ast.ExposedUpper
              {
                name = Ast.mk tok.location name;
                members = false;
                location = tok.location;
              })
    | _ ->
        Diagnostics.fail tok.location
          ?hint:
            (match tok.kind with
            | RParen -> Some "a list has no comma after its last name"
            | _ -> None)
          (Printf.sprintf "expected a name in this list, but found %s"
             (found tok))
  in
  let items = comma_separated parser item in
  let close = expect parser Token.RParen "`,` or `)` in this list of names" in
  (items, close.location)

(* The header of a file, with the doc comment above it, which is the doc of
   the module. The next token is [module]. *)
let module_header ~doc parser : Ast.header =
  let module_tok = advance parser in
  let module_name = parse_module_name parser ~after:"module" in
  let name = module_name.node in
  let shape =
    Printf.sprintf
      "a header says what the module exposes, as in `module %s exposing (area, \
       Shape)`"
      name
  in
  (* The token is read directly: [peek] would report invalid input after the
     name before the messages here. *)
  (match parser.current with
  | { kind = Exposing; _ } -> ()
  | { kind = LParen; location; _ } ->
      Diagnostics.fail location
        ~hint:(Printf.sprintf "write `module %s exposing (…)`" name)
        "the names that a module exposes follow the word `exposing`"
  | { kind = Equals; location; _ } ->
      (* [module Shape = struct … end], as OCaml writes it. *)
      Diagnostics.fail location
        ~hint:
          (Printf.sprintf
             "a module is a file, not a declaration: its header is `module %s \
              exposing (…)`, and the declarations of the file follow"
             name)
        (Printf.sprintf "expected `exposing` after `module %s`, but found `=`"
           name)
  | _ ->
      let tok = peek parser in
      Diagnostics.fail tok.location ~hint:shape
        (Printf.sprintf "expected `exposing` after `module %s`, but found %s"
           name (found tok)));
  let exposing, last =
    parse_exposing parser ~in_header:true ~module_name:name
  in
  {
    Ast.doc;
    module_name;
    exposing;
    location = Location.merge module_tok.location last;
  }

(* An import. The next token is [import]. *)
let parse_import parser : Ast.import =
  let import_tok = advance parser in
  let module_name = parse_module_name parser ~after:"import" in
  let name = module_name.node in
  (* The tokens after the name are read directly, so that the messages here
     come before what [peek] has to say. *)
  let alias =
    match parser.current.kind with
    | As -> (
        ignore (advance parser);
        let tok = peek parser in
        match tok.kind with
        | UpperIdent alias ->
            ignore (advance parser);
            if parser.current.kind = Token.Dot then
              Diagnostics.fail tok.location
                ~hint:
                  "`as` gives the module a short name for this file, such as \
                   the last part of its own"
                "the name that `as` gives a module has no dots in it";
            Some (Ast.mk tok.location alias)
        | LowerIdent alias when alias <> Ast.unused ->
            Diagnostics.fail tok.location
              ~hint:
                (Printf.sprintf "write `as %s`" (String.capitalize_ascii alias))
              "the name that `as` gives a module starts with an uppercase \
               letter"
        | _ ->
            Diagnostics.fail tok.location
              (Printf.sprintf
                 "expected a name for the module after `as`, but found %s"
                 (found tok)))
    | _ -> None
  in
  let written =
    match alias with
    | Some (alias : string Ast.located) -> alias.node
    | None -> name
  in
  let exposing, last =
    match parser.current with
    | { kind = Exposing; _ } ->
        parse_exposing parser ~in_header:false ~module_name:written
    | { kind = LParen; location; _ } ->
        (* [import Shape (area)], as Haskell writes it. *)
        Diagnostics.fail location
          ~hint:(Printf.sprintf "write `import %s exposing (…)`" name)
          "the names that an import brings in follow the word `exposing`"
    | { kind = LowerIdent "hiding"; location; _ }
      when (peek_second parser).kind = Token.LParen ->
        Diagnostics.fail location
          ~hint:
            (Printf.sprintf
               "an import brings in the names it lists and no others: write \
                `import %s exposing (…)`, or `%s.name` where a name is used"
               name written)
          "an import cannot leave names out"
    | _ ->
        ( [],
          match alias with
          | Some alias -> alias.location
          | None -> module_name.location )
  in
  (match parser.current with
  | { kind = As; location; _ } ->
      Diagnostics.fail location
        ~hint:(Printf.sprintf "write `import %s as … exposing (…)`" name)
        "`as` comes before `exposing`"
  | { kind = Comma; location; _ } ->
      (* [import Shape, Palette], as Python lists them. *)
      Diagnostics.fail location
        ~hint:
          (Printf.sprintf
             "write one `import` for each module, each on a line of its own, \
              starting with `import %s`"
             name)
        "an `import` names one module"
  | _ -> ());
  {
    Ast.module_name;
    alias;
    exposing;
    by_default = false;
    location = Location.merge import_tok.location last;
  }

(* A signature without a definition needs all its parameter and result types. *)
let parse_prototype kind parser =
  let keyword = advance parser in
  let what, start, article =
    match kind with
    | `Operation -> ("operation", "fun", "an")
    | `Member -> ("constraint function", "fun", "a")
    | `Foreign -> ("foreign function", "foreign fun", "a")
  in
  let name_tok =
    let tok = peek parser in
    match tok.kind with
    | LowerIdent name when name <> Ast.unused -> advance parser
    | UpperIdent _ ->
        Diagnostics.fail tok.location
          "function names start with a lowercase letter"
    | _ ->
        Diagnostics.fail tok.location
          (Printf.sprintf "expected a function name after `%s`, but found %s"
             start (found tok))
  in
  let name = name_tok.lexeme in
  ignore
    (expect parser Token.LParen
       (Printf.sprintf "`(` after the function name `%s`" name));
  let params = parse_params parser in
  ignore (expect parser Token.RParen "`,` or `)` in this parameter list");
  List.iter
    (fun (param : Ast.param) ->
      if param.annotation = None then
        Diagnostics.fail param.name.location
          ~hint:
            (Printf.sprintf
               "%s %s has no definition for a type to come from: write `%s : \
                Type`"
               article what param.name.node)
          (Printf.sprintf "the parameter `%s` of the %s `%s` needs its type"
             param.name.node what name))
    params;
  if kind = `Member && parser.current.kind = LowerIdent "uses" then
    Diagnostics.fail parser.current.location
      "a constraint function must be pure, with no `uses`";
  if kind = `Operation && parser.current.kind = LowerIdent "uses" then
    Diagnostics.fail parser.current.location
      ~hint:
        "the enclosing `effect` already says which group this operation needs"
      "an operation has no `uses` of its own";
  let uses = parse_uses parser in
  let return_type =
    let tok = peek parser in
    match tok.kind with
    | Colon ->
        ignore (advance parser);
        parse_type ~ends:true parser
    | _ ->
        Diagnostics.fail tok.location
          ~hint:
            (Printf.sprintf
               "%s %s has no definition for a type to come from: write `%s \
                %s(…) : Type`"
               article what start name)
          (Printf.sprintf
             "expected `:` and what the %s `%s` returns, but found %s" what name
             (found tok))
  in
  (keyword, Ast.mk name_tok.location name, params, uses, return_type)

let end_of_signature result constraints =
  match List.rev constraints with
  | Ast.TypeConstraint { constraint_name; _ } :: _ ->
      (Ast.constraint_source constraint_name).location
  | Ast.Fits { allowance; _ } :: _ -> allowance.location
  | [] -> result

let parse_foreign ~doc parser : Ast.foreign_decl =
  let foreign_tok = advance parser in
  let _, written, params, uses, return_type = parse_prototype `Foreign parser in
  let name = written.node in
  let constraints =
    match (peek parser).kind with Where -> parse_constraints parser | _ -> []
  in
  (match parser.current with
  | { kind = Equals; location; _ } ->
      Diagnostics.fail location
        ~hint:
          (Printf.sprintf
             "each backend of the compiler supplies `%s`: remove the `=` and \
              what follows it, or declare the function with `fun` alone"
             name)
        (Printf.sprintf "the foreign function `%s` cannot have a body" name)
  | _ -> ());
  let last = end_of_signature return_type.location constraints in
  {
    Ast.doc;
    keyword = foreign_tok.location;
    name = written;
    params;
    uses;
    return_type;
    constraints;
    location = Location.merge foreign_tok.location last;
  }

let effect_name parser =
  let tok = advance parser in
  match tok.kind with
  | UpperIdent name -> Ast.mk tok.location name
  | LowerIdent _ ->
      Diagnostics.fail tok.location
        "the name of an effect group starts with an uppercase letter"
  | _ -> Diagnostics.fail tok.location "expected the name of an effect group"

let parse_effect ~doc parser : Ast.effect_decl =
  let keyword = advance parser in
  let name = effect_name parser in
  ignore
    (expect parser Token.Equals
       (Printf.sprintf "`=` after the effect group `%s`" name.node));
  let rec operations taken : Ast.effect_decl =
    let next = peek parser in
    match next.kind with
    | Fun ->
        let doc = take_doc parser in
        let start, name, params, _, return_type =
          parse_prototype `Operation parser
        in
        let location = Location.merge start.location return_type.location in
        let operation : Ast.operation =
          { doc; name; params; return_type; location }
        in
        (match parser.current.kind with
        | Equals ->
            Diagnostics.fail parser.current.location
              ~hint:"an `effect` declares only the signatures of its operations"
              (Printf.sprintf "the operation `%s` cannot have a body" name.node)
        | Where ->
            Diagnostics.fail parser.current.location
              "an operation has a fixed signature, with no `where` clause"
        | _ -> ());
        operations (operation :: taken)
    | End when taken <> [] ->
        let close = advance parser in
        {
          doc;
          name;
          operations = List.rev taken;
          location = Location.merge keyword.location close.location;
        }
    | End ->
        Diagnostics.fail next.location
          (Printf.sprintf "the effect group `%s` needs at least one operation"
             name.node)
    | _ ->
        Diagnostics.fail next.location
          ~hint:
            (Printf.sprintf "write `effect %s = fun read() : Int end`" name.node)
          (Printf.sprintf "expected %s in the effect group `%s`, but found %s"
             (if taken = [] then "`fun`" else "`fun` or `end`")
             name.node (found next))
  in
  operations []

let parse_capability ~doc parser : Ast.capability =
  let keyword = advance parser in
  let name =
    let token = advance parser in
    match token.kind with
    | UpperIdent name -> Ast.mk token.location name
    | _ ->
        Diagnostics.fail token.location
          "constraint names start with an uppercase letter"
  in
  ignore
    (expect parser Token.Less "`<` and the type parameter of this constraint");
  let parameter = parse_type_parameter parser in
  ignore (close_angle parser "`>` after the type parameter of this constraint");
  ignore
    (expect parser Token.Equals "`=` before the signature of this constraint");
  if (peek parser).kind <> Fun then
    Diagnostics.fail parser.current.location
      "a constraint declares the signature of one pure `fun`";
  let member =
    let doc = take_doc parser in
    let start, name, params, _, return_type = parse_prototype `Member parser in
    let location = Location.merge start.location return_type.location in
    { Ast.doc; name; params; return_type; location }
  in
  let close =
    expect parser Token.End
      "`end` after the single signature of this constraint"
  in
  {
    doc;
    name;
    parameter;
    member;
    location = Location.merge keyword.location close.location;
  }

let parse_implementation parser : Ast.implementation =
  no_doc parser
    ~hint:"document the type or the function that implements the constraint"
    "an `implement` declaration has no doc comment of its own";
  let keyword = advance parser in
  let capability = parse_constraint_name parser in
  ignore
    (expect parser (Token.LowerIdent "for")
       "`for` and the type implementing this constraint");
  let equality =
    match capability with Constraint { node = "Eq"; _ } -> true | _ -> false
  in
  let target = parse_type ~ends:equality parser in
  let constraints =
    match (peek parser).kind with Where -> parse_constraints parser | _ -> []
  in
  let provider, last =
    if equality && (peek parser).kind <> Equals then
      (None, end_of_signature target.location constraints)
    else begin
      ignore
        (expect parser Token.Equals
           "`=` before the name of the implementing function");
      let token = advance parser in
      match token.kind with
      | LowerIdent name when name <> Ast.unused ->
          (Some (Ast.mk token.location name), token.location)
      | _ ->
          Diagnostics.fail token.location
            "expected the name of a `fun` declared in this file"
    end
  in
  {
    capability;
    target;
    constraints;
    provider;
    location = Location.merge keyword.location last;
  }

let header parser =
  match (peek parser).kind with
  | Module ->
      let doc = take_doc parser in
      Some (module_header ~doc parser)
  | _ -> None

let prelude parser =
  let header = header parser in
  let rec imports parsed =
    match (peek parser).kind with
    | Import ->
        no_doc parser
          ~hint:
            "the doc comment of a module stands directly above its header, \
             `module … exposing (…)`; a comment about an import starts with \
             one `#`"
          "an `import` has no doc comment";
        imports (parse_import parser :: parsed)
    | _ -> List.rev parsed
  in
  (header, imports [])

let program parser : Ast.program =
  let header, imports = prelude parser in
  let rec loop types effects capabilities implementations foreign declarations =
    let tok = peek parser in
    match tok.kind with
    | EOF ->
        no_doc parser
          ~hint:
            "a doc comment stands directly above the declaration it documents; \
             a comment that is not a doc starts with one `#`"
          "this doc comment documents nothing: the file ends after it";
        {
          Ast.header;
          imports;
          types = List.rev types;
          effects = List.rev effects;
          capabilities = List.rev capabilities;
          implementations = List.rev implementations;
          foreign = List.rev foreign;
          declarations = List.rev declarations;
          eof = tok.location;
        }
    | Type ->
        let doc = take_doc parser in
        loop
          (parse_type_declaration ~doc parser :: types)
          effects capabilities implementations foreign declarations
    | LowerIdent "constraint" when group_name (peek_second parser).kind ->
        let doc = take_doc parser in
        loop types effects
          (parse_capability ~doc parser :: capabilities)
          implementations foreign declarations
    | LowerIdent "implement" when group_name (peek_second parser).kind ->
        loop types effects capabilities
          (parse_implementation parser :: implementations)
          foreign declarations
    | LowerIdent "effect" when group_name (peek_second parser).kind ->
        let doc = take_doc parser in
        loop types
          (parse_effect ~doc parser :: effects)
          capabilities implementations foreign declarations
    | LowerIdent "foreign" when (peek_second parser).kind = Type ->
        let doc = take_doc parser in
        let start = advance parser in
        ignore (advance parser);
        let tok = advance parser in
        let name =
          match tok.kind with
          | UpperIdent name -> Ast.mk tok.location name
          | _ ->
              Diagnostics.fail tok.location
                "expected a type name after `foreign type`"
        in
        let decl : Ast.type_decl =
          {
            doc;
            name;
            params = [];
            constructors = [];
            location = Location.merge start.location tok.location;
          }
        in
        loop (decl :: types) effects capabilities implementations foreign
          declarations
    | LowerIdent "foreign" when (peek_second parser).kind = LowerIdent "effect"
      ->
        let doc = take_doc parser in
        let start = advance parser in
        ignore (advance parser);
        let name = effect_name parser in
        let group : Ast.effect_decl =
          {
            doc;
            name;
            operations = [];
            location = Location.merge start.location name.location;
          }
        in
        loop types (group :: effects) capabilities implementations foreign
          declarations
    | LowerIdent "foreign" when (peek_second parser).kind = Token.Fun ->
        let doc = take_doc parser in
        loop types effects capabilities implementations
          (parse_foreign ~doc parser :: foreign)
          declarations
    | LowerIdent _ | Fun ->
        let doc = take_doc parser in
        loop types effects capabilities implementations foreign
          (parse_declaration ~doc parser :: declarations)
    | Let ->
        Diagnostics.fail tok.location
          ~hint:"write `name = …` or `name : Type = …`"
          "top-level values are written without `let`"
    | Module -> (
        match header with
        | Some (header : Ast.header) ->
            Diagnostics.fail tok.location
              ~related:
                [
                  Diagnostics.related header.module_name.location
                    "module declared here";
                ]
              ~hint:"a file holds one module; put this one in a file of its own"
              "this file already has a header"
        | None ->
            Diagnostics.fail tok.location
              ~hint:
                "move it to the top: a file that has a header starts with it"
              "the header of a module comes before everything else in its file")
    | Import ->
        Diagnostics.fail tok.location
          ~hint:
            "move it up: the imports of a file follow its header, if it has \
             one, and come before its first declaration"
          "an `import` comes before the declarations of its file"
    | End when Option.is_some header ->
        (* [module Shape … end], as Elixir and OCaml close a module. *)
        Diagnostics.fail tok.location
          ~hint:
            "a module runs to the end of its file, and nothing closes it; \
             remove this `end`"
          (Printf.sprintf "expected a declaration, but found %s" (found tok))
    | UpperIdent name -> (
        (* [Pair(low, high) = bounds(numbers)], which a [let] block takes.
           What follows the [=] tells it from a type that was declared
           without the word [type], whose constructors are capitalised.
           Nothing is parsed after this, so reading ahead costs nothing. *)
        let ordinary_binding (pattern : Ast.pattern) =
          match (pattern.node, parser.current.kind) with
          | ( (PatternConstructor (_, _ :: _) | PatternQualified (_, _ :: _)),
              Equals ) -> (
              match (peek_second parser).kind with
              | UpperIdent _ | Error _ -> false
              | _ -> true)
          | _ -> false
        in
        let expected_declaration hint =
          Diagnostics.fail tok.location ~hint
            (Printf.sprintf "expected a declaration, but found %s" (found tok))
        in
        match Diagnostics.catch (fun () -> parse_pattern parser) with
        | Ok _ when starts_left_arrow parser.current parser.lexer ->
            Diagnostics.fail (take_left_arrow parser)
              ~hint:
                "give the block a name, as in `answer = let Some(x) <- … in \
                 Some(x)`"
              "`<-` binds a success only inside a `let` block"
        | Ok pattern when ordinary_binding pattern ->
            expected_declaration
              (Printf.sprintf
                 "a pattern takes a value apart only in a `let` block, and a \
                  definition at the top level gives one name: write `name = …` \
                  here, and `let %s = name in …` where the parts are used"
                 (Ast.pattern_source pattern))
        | _ ->
            expected_declaration
              (Printf.sprintf
                 "a type is declared with `type`, as in `type %s = …`; the \
                  names of values and functions start with a lowercase letter"
                 name))
    | Where
      when match (peek_second parser).kind with
           | Equals | Colon -> false
           | _ -> true ->
        (* [total = a + b where a = 1], as Haskell writes it. A [where] that
           is followed by [=] or [:] was meant as a name. *)
        Diagnostics.fail tok.location
          ~hint:
            "`where` states the constraints of a `fun`, between its signature \
             and its `=`; local declarations go before the expression, in a \
             `let … in` block"
          (Printf.sprintf "expected a declaration, but found %s" (found tok))
    | _ ->
        Diagnostics.fail tok.location
          ~hint:
            "a file is a list of declarations: `type Name = …`, `fun name(…) : \
             Type = …` or `name = …`"
          (Printf.sprintf "expected a declaration, but found %s" (found tok))
  in
  loop [] [] [] [] [] []

let expression parser : Ast.expr =
  let expr = parse_expr parser 0 in
  ignore (expect parser Token.EOF "the end of the expression");
  expr

let parse_header ~filename source =
  Diagnostics.catch (fun () -> header (create (Lexer.create source filename)))

let parse_prelude ~filename source =
  Diagnostics.catch (fun () -> prelude (create (Lexer.create source filename)))

let parse_program ~filename source =
  Diagnostics.catch (fun () -> program (create (Lexer.create source filename)))

let parse_written ~filename source =
  Diagnostics.catch (fun () ->
      let written = ref [] in
      let parser = create ~written (Lexer.create source filename) in
      remember parser;
      let program = program parser in
      (program, List.rev !written))

let parse_expression ?padding ~filename source =
  Diagnostics.catch (fun () ->
      expression (create (Lexer.create ?padding source filename)))
