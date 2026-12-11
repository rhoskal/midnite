type unary_op = Negate | Not

type binary_op =
  | Or
  | And
  | StrictEqual
  | StrictNotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | Add
  | Subtract
  | Multiply
  | Divide
  | Remainder
  | Exponent

type expr =
  | Number of string
  | Bool of bool
  | String of string
  | Ident of string
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of expr * expr * expr
  | Call of expr * expr list
  | New of expr * expr list
  | Iife of stmt list

and stmt =
  | Const of string * expr
  | Function of string * string list * stmt list
  | Return of expr
  | If of expr * stmt list * stmt list
  | Throw of expr
  | Export of (string * string) list
  | Comment of string

let reserved_words =
  [
    "arguments"; "await"; "break"; "case"; "catch"; "class"; "const";
    "continue"; "debugger"; "default"; "delete"; "do"; "else"; "enum"; "eval";
    "export"; "extends"; "false"; "finally"; "for"; "function"; "if";
    "implements"; "import"; "in"; "instanceof"; "interface"; "let"; "new";
    "null"; "package"; "private"; "protected"; "public"; "return"; "static";
    "super"; "switch"; "this"; "throw"; "true"; "try"; "typeof"; "undefined";
    "var"; "void"; "while"; "with"; "yield";
  ]
[@@ocamlformat "disable"]

let reserved name = List.mem name reserved_words

(* Precedence levels, loosest first. An expression is parenthesized when its
   own level is lower than the level its position requires. *)
let conditional_level = 1
let unary_level = 9
let primary_level = 10

(* [(symbol, own level, level required on the left, level required on the
   right)]. Requiring one level more on the right makes an operator
   left-associative. *)
let binary_info op =
  let left_associative symbol level = (symbol, level, level, level + 1) in
  match op with
  | Or -> left_associative "||" 2
  | And -> left_associative "&&" 3
  | StrictEqual -> left_associative "===" 4
  | StrictNotEqual -> left_associative "!==" 4
  | Less -> left_associative "<" 5
  | LessEqual -> left_associative "<=" 5
  | Greater -> left_associative ">" 5
  | GreaterEqual -> left_associative ">=" 5
  | Add -> left_associative "+" 6
  | Subtract -> left_associative "-" 6
  | Multiply -> left_associative "*" 7
  | Divide -> left_associative "/" 7
  | Remainder -> left_associative "%" 7
  (* [**] is right-associative, and JavaScript rejects a unary operator
     directly on its left: [-a ** b] is a syntax error. *)
  | Exponent -> ("**", 8, primary_level, 8)

let pad indent = String.make (2 * indent) ' '

let string_literal text =
  let buffer = Buffer.create (String.length text + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

(* Print [expression] for a position that requires at least [required]. *)
let rec expr indent required expression =
  let arguments list =
    String.concat ", " (List.map (expr indent conditional_level) list)
  in
  let text, level =
    match expression with
    | Number literal -> (literal, primary_level)
    | Bool value -> (string_of_bool value, primary_level)
    | String text -> (string_literal text, primary_level)
    | Ident name -> (name, primary_level)
    | Unary (op, operand) ->
        let printed = expr indent unary_level operand in
        let printed =
          (* [-(-x)] must not be printed as the decrement operator [--x]. *)
          match (op, operand) with
          | Negate, Unary (Negate, _) -> "(" ^ printed ^ ")"
          | _ -> printed
        in
        ((match op with Negate -> "-" | Not -> "!") ^ printed, unary_level)
    | Binary (op, left, right) ->
        let symbol, level, left_level, right_level = binary_info op in
        ( Printf.sprintf "%s %s %s"
            (expr indent left_level left)
            symbol
            (expr indent right_level right),
          level )
    | Conditional (condition, when_true, when_false) ->
        (* A conditional nested in the "true" branch is legal without
           parentheses but hard to read, so that branch asks for one level
           more. In the "false" branch it reads as an else-if chain. *)
        ( Printf.sprintf "%s ? %s : %s"
            (expr indent (conditional_level + 1) condition)
            (expr indent (conditional_level + 1) when_true)
            (expr indent conditional_level when_false),
          conditional_level )
    | Call (callee, list) ->
        ( Printf.sprintf "%s(%s)"
            (expr indent primary_level callee)
            (arguments list),
          primary_level )
    | New (callee, list) ->
        ( Printf.sprintf "new %s(%s)"
            (expr indent primary_level callee)
            (arguments list),
          primary_level )
    | Iife body ->
        ( Printf.sprintf "(() => {\n%s%s})()"
            (block (indent + 1) body)
            (pad indent),
          primary_level )
  in
  if level < required then "(" ^ text ^ ")" else text

and stmt indent statement =
  let pad = pad indent in
  match statement with
  | Const (name, value) ->
      Printf.sprintf "%sconst %s = %s;\n" pad name
        (expr indent conditional_level value)
  | Function (name, params, body) ->
      Printf.sprintf "%sfunction %s(%s) {\n%s%s}\n" pad name
        (String.concat ", " params)
        (block (indent + 1) body)
        pad
  | Return value ->
      Printf.sprintf "%sreturn %s;\n" pad (expr indent conditional_level value)
  | If _ -> pad ^ if_chain indent statement
  | Throw value ->
      Printf.sprintf "%sthrow %s;\n" pad (expr indent conditional_level value)
  | Export names ->
      let name (local, exported) =
        if local = exported then local
        else Printf.sprintf "%s as %s" local exported
      in
      Printf.sprintf "%sexport { %s };\n" pad
        (String.concat ", " (List.map name names))
  | Comment text -> Printf.sprintf "%s// %s\n" pad text

(* An [if] statement without its leading indentation, so that an [else] holding
   only another [if] can continue on the same line as [else if]. *)
and if_chain indent statement =
  match statement with
  | If (condition, when_true, when_false) -> (
      let head =
        Printf.sprintf "if (%s) {\n%s%s}"
          (expr indent conditional_level condition)
          (block (indent + 1) when_true)
          (pad indent)
      in
      match when_false with
      | [] -> head ^ "\n"
      | [ (If _ as nested) ] -> head ^ " else " ^ if_chain indent nested
      | _ ->
          Printf.sprintf "%s else {\n%s%s}\n" head
            (block (indent + 1) when_false)
            (pad indent))
  | other -> stmt indent other

and block indent statements =
  String.concat "" (List.map (stmt indent) statements)

let to_string program = String.concat "\n" (List.map (stmt 0) program)
