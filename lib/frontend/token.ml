type token_kind =
  | Int of int64
  | Float of float
  | LowerIdent of string
  | UpperIdent of string
  | Fun
  | Fn
  | Let
  | In
  | If
  | Then
  | Else
  | Type
  | Match
  | With
  | End
  | Where
  | And
  | Or
  | Not
  | Xor
  | Div
  | Mod
  | Plus
  | Minus
  | Times
  | PlusDot
  | MinusDot
  | TimesDot
  | DivDot
  | Power
  | PowerDot
  | EqualEqual
  | NotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | LParen
  | RParen
  | Comma
  | Colon
  | Arrow
  | Equals
  | Bar
  | EOF
  | Error of string

type token = {
  kind : token_kind;
  lexeme : string;
  location : Common.Location.t;
}

let keywords =
  [
    ("fun", Fun);
    ("fn", Fn);
    ("let", Let);
    ("in", In);
    ("if", If);
    ("then", Then);
    ("else", Else);
    ("type", Type);
    ("match", Match);
    ("with", With);
    ("end", End);
    ("where", Where);
    ("and", And);
    ("or", Or);
    ("not", Not);
    ("xor", Xor);
    ("div", Div);
    ("mod", Mod);
  ]

let keyword name = List.assoc_opt name keywords

(* The name of the constructor and, for fixed tokens, the text that spells it. *)
let name_and_spelling kind =
  match kind with
  | Int _ -> ("Int", None)
  | Float _ -> ("Float", None)
  | LowerIdent _ -> ("LowerIdent", None)
  | UpperIdent _ -> ("UpperIdent", None)
  | Fun -> ("Fun", Some "fun")
  | Fn -> ("Fn", Some "fn")
  | Let -> ("Let", Some "let")
  | In -> ("In", Some "in")
  | If -> ("If", Some "if")
  | Then -> ("Then", Some "then")
  | Else -> ("Else", Some "else")
  | Type -> ("Type", Some "type")
  | Match -> ("Match", Some "match")
  | With -> ("With", Some "with")
  | End -> ("End", Some "end")
  | Where -> ("Where", Some "where")
  | And -> ("And", Some "and")
  | Or -> ("Or", Some "or")
  | Not -> ("Not", Some "not")
  | Xor -> ("Xor", Some "xor")
  | Div -> ("Div", Some "div")
  | Mod -> ("Mod", Some "mod")
  | Plus -> ("Plus", Some "+")
  | Minus -> ("Minus", Some "-")
  | Times -> ("Times", Some "*")
  | PlusDot -> ("PlusDot", Some "+.")
  | MinusDot -> ("MinusDot", Some "-.")
  | TimesDot -> ("TimesDot", Some "*.")
  | DivDot -> ("DivDot", Some "/.")
  | Power -> ("Power", Some "^")
  | PowerDot -> ("PowerDot", Some "^.")
  | EqualEqual -> ("EqualEqual", Some "==")
  | NotEqual -> ("NotEqual", Some "/=")
  | Less -> ("Less", Some "<")
  | LessEqual -> ("LessEqual", Some "<=")
  | Greater -> ("Greater", Some ">")
  | GreaterEqual -> ("GreaterEqual", Some ">=")
  | LParen -> ("LParen", Some "(")
  | RParen -> ("RParen", Some ")")
  | Comma -> ("Comma", Some ",")
  | Colon -> ("Colon", Some ":")
  | Arrow -> ("Arrow", Some "->")
  | Equals -> ("Equals", Some "=")
  | Bar -> ("Bar", Some "|")
  | EOF -> ("EOF", None)
  | Error _ -> ("Error", None)

let kind_name kind = fst (name_and_spelling kind)

let describe kind =
  match (kind, name_and_spelling kind) with
  | Int n, _ -> Printf.sprintf "the number `%Ld`" n
  | Float f, _ -> Printf.sprintf "the number `%g`" f
  | LowerIdent name, _ | UpperIdent name, _ ->
      Printf.sprintf "the name `%s`" name
  | EOF, _ -> "the end of the file"
  | Error _, _ -> "invalid input"
  | _, (_, Some spelling) -> Printf.sprintf "`%s`" spelling
  | _, (name, None) -> name

let to_string (tok : token) : string =
  let location = Common.Location.to_string tok.location in
  let name = kind_name tok.kind in
  match tok.kind with
  | EOF -> Printf.sprintf "EOF @ %s" location
  | Int n -> Printf.sprintf "Int(%Ld) [%s] @ %s" n tok.lexeme location
  | Float f -> Printf.sprintf "Float(%g) [%s] @ %s" f tok.lexeme location
  | Error message ->
      Printf.sprintf "Error(%s) [%s] @ %s" message tok.lexeme location
  | _ -> Printf.sprintf "%s [%s] @ %s" name tok.lexeme location
