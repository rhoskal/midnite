type token_kind =
  | Int of int64
  | MinIntMagnitude of string
  | Decimal of Decimal_literal.t
  | Float64 of float
  | String of string
  | Char of Uchar.t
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
  | Handle
  | With
  | End
  | Where
  | Module
  | Import
  | Exposing
  | As
  | And
  | Or
  | Not
  | Div
  | Mod
  | Plus
  | Minus
  | Times
  | Slash
  | PlusDot
  | MinusDot
  | TimesDot
  | DivDot
  | Power
  | PowerDot
  | ColonColon
  | PlusPlus
  | LessGreater
  | EqualEqual
  | NotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | LParen
  | RParen
  | LBracket
  | RBracket
  | Comma
  | Colon
  | Arrow
  | Equals
  | Bar
  | Pipe
  | Dot
  | DotDot
  | Tilde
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
    ("handle", Handle);
    ("with", With);
    ("end", End);
    ("where", Where);
    ("module", Module);
    ("import", Import);
    ("exposing", Exposing);
    ("as", As);
    ("and", And);
    ("or", Or);
    ("not", Not);
    ("div", Div);
    ("mod", Mod);
  ]

let keyword name = List.assoc_opt name keywords

let string_literal text =
  let buffer = Buffer.create (String.length text + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\t' -> Buffer.add_string buffer "\\t"
      | '\r' -> Buffer.add_string buffer "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7F ->
          Printf.bprintf buffer "\\u{%X}" (Char.code c)
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let char_literal character =
  let buffer = Buffer.create 8 in
  Buffer.add_char buffer '\'';
  (match Uchar.to_int character with
  | 0x27 -> Buffer.add_string buffer "\\'"
  | 0x5C -> Buffer.add_string buffer "\\\\"
  | 0x0A -> Buffer.add_string buffer "\\n"
  | 0x09 -> Buffer.add_string buffer "\\t"
  | 0x0D -> Buffer.add_string buffer "\\r"
  | code when code < 0x20 || code = 0x7F -> Printf.bprintf buffer "\\u{%X}" code
  | _ -> Buffer.add_utf_8_uchar buffer character);
  Buffer.add_char buffer '\'';
  Buffer.contents buffer

(* The name of the constructor and, for fixed tokens, the text that spells it. *)
let name_and_spelling kind =
  match kind with
  | Int _ -> ("Int", None)
  | MinIntMagnitude _ -> ("MinIntMagnitude", None)
  | Decimal _ -> ("Decimal", None)
  | Float64 _ -> ("Float64", None)
  | String _ -> ("String", None)
  | Char _ -> ("Char", None)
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
  | Handle -> ("Handle", Some "handle")
  | With -> ("With", Some "with")
  | End -> ("End", Some "end")
  | Where -> ("Where", Some "where")
  | Module -> ("Module", Some "module")
  | Import -> ("Import", Some "import")
  | Exposing -> ("Exposing", Some "exposing")
  | As -> ("As", Some "as")
  | And -> ("And", Some "and")
  | Or -> ("Or", Some "or")
  | Not -> ("Not", Some "not")
  | Div -> ("Div", Some "div")
  | Mod -> ("Mod", Some "mod")
  | Plus -> ("Plus", Some "+")
  | Minus -> ("Minus", Some "-")
  | Times -> ("Times", Some "*")
  | Slash -> ("Slash", Some "/")
  | PlusDot -> ("PlusDot", Some "+.")
  | MinusDot -> ("MinusDot", Some "-.")
  | TimesDot -> ("TimesDot", Some "*.")
  | DivDot -> ("DivDot", Some "/.")
  | Power -> ("Power", Some "^")
  | PowerDot -> ("PowerDot", Some "^.")
  | ColonColon -> ("ColonColon", Some "::")
  | PlusPlus -> ("PlusPlus", Some "++")
  | LessGreater -> ("LessGreater", Some "<>")
  | EqualEqual -> ("EqualEqual", Some "==")
  | NotEqual -> ("NotEqual", Some "/=")
  | Less -> ("Less", Some "<")
  | LessEqual -> ("LessEqual", Some "<=")
  | Greater -> ("Greater", Some ">")
  | GreaterEqual -> ("GreaterEqual", Some ">=")
  | LParen -> ("LParen", Some "(")
  | RParen -> ("RParen", Some ")")
  | LBracket -> ("LBracket", Some "[")
  | RBracket -> ("RBracket", Some "]")
  | Comma -> ("Comma", Some ",")
  | Colon -> ("Colon", Some ":")
  | Arrow -> ("Arrow", Some "->")
  | Equals -> ("Equals", Some "=")
  | Bar -> ("Bar", Some "|")
  | Pipe -> ("Pipe", Some "|>")
  | Dot -> ("Dot", Some ".")
  | DotDot -> ("DotDot", Some "..")
  | Tilde -> ("Tilde", Some "~")
  | EOF -> ("EOF", None)
  | Error _ -> ("Error", None)

let kind_name kind = fst (name_and_spelling kind)

let describe (tok : token) =
  match (tok.kind, name_and_spelling tok.kind) with
  | (Int _ | MinIntMagnitude _ | Decimal _ | Float64 _), _ ->
      Printf.sprintf "the number `%s`" tok.lexeme
  | String text, _ -> Printf.sprintf "the string `%s`" (string_literal text)
  | Char character, _ ->
      Printf.sprintf "the character `%s`" (char_literal character)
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
  | Decimal n ->
      Printf.sprintf "Decimal(%s) [%s] @ %s"
        (Decimal_literal.to_string n)
        tok.lexeme location
  | Float64 f -> Printf.sprintf "Float64(%g) [%s] @ %s" f tok.lexeme location
  | String text ->
      Printf.sprintf "String(%s) [%s] @ %s" text tok.lexeme location
  | Char character ->
      Printf.sprintf "Char(U+%04X) [%s] @ %s" (Uchar.to_int character)
        tok.lexeme location
  | Error message ->
      Printf.sprintf "Error(%s) [%s] @ %s" message tok.lexeme location
  | _ -> Printf.sprintf "%s [%s] @ %s" name tok.lexeme location
