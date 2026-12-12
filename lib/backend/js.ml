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
  | Exponent

type expr =
  | Number of string
  | Bool of bool
  | String of string
  | Ident of string
  | Array of expr list
  | Object of (string * expr) list
  | Member of expr * string
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of expr * expr * expr
  | Call of expr * expr list
  | Arrow of string list * arrow_body

and arrow_body = Expression of expr | Block of stmt list

and stmt =
  | Const of string * expr
  | Function of string * string list * stmt list
  | Return of expr
  | Evaluate of expr
  | If of expr * stmt list * stmt list
  | Export of (string * string) list
  | Comment of string
  | Raw of string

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

(* What JavaScript defines everywhere under a capitalised name. A constructor
   is the only thing a program can give such a name, and one called [Error]
   would take the place of the real one for the whole module, including the
   helpers that throw. *)
let standard_names =
  [
    "AggregateError"; "Array"; "ArrayBuffer"; "Atomics"; "BigInt";
    "BigInt64Array"; "BigUint64Array"; "Boolean"; "DataView"; "Date"; "Error";
    "EvalError"; "FinalizationRegistry"; "Float32Array"; "Float64Array";
    "Function"; "Infinity"; "Int16Array"; "Int32Array"; "Int8Array"; "Intl";
    "Iterator"; "JSON"; "Map"; "Math"; "NaN"; "Number"; "Object"; "Promise";
    "Proxy"; "RangeError"; "ReferenceError"; "Reflect"; "RegExp"; "Set";
    "SharedArrayBuffer"; "String"; "Symbol"; "SyntaxError"; "TypeError";
    "URIError"; "Uint16Array"; "Uint32Array"; "Uint8Array";
    "Uint8ClampedArray"; "WeakMap"; "WeakRef"; "WeakSet"; "WebAssembly";
  ]
[@@ocamlformat "disable"]

let reserved name = List.mem name reserved_words || List.mem name standard_names

(* [text] is UTF-8, and so is the module. Only what would end the literal or
   be invisible in it is escaped: quotes, backslashes, control characters and
   the two line separators that JavaScript once treated as line breaks. *)
let string_literal text =
  let buffer = Buffer.create (String.length text + 2) in
  let length = String.length text in
  let rec copy index =
    if index < length then
      match text.[index] with
      | '"' -> escaped "\\\"" index 1
      | '\\' -> escaped "\\\\" index 1
      | '\n' -> escaped "\\n" index 1
      | '\r' -> escaped "\\r" index 1
      | '\t' -> escaped "\\t" index 1
      | c when Char.code c < 0x20 || c = '\x7F' ->
          escaped (Printf.sprintf "\\u%04X" (Char.code c)) index 1
      | '\xE2'
        when index + 2 < length
             && text.[index + 1] = '\x80'
             && (text.[index + 2] = '\xA8' || text.[index + 2] = '\xA9') ->
          escaped
            (if text.[index + 2] = '\xA8' then "\\u2028" else "\\u2029")
            index 3
      | c ->
          Buffer.add_char buffer c;
          copy (index + 1)
  and escaped written index width =
    Buffer.add_string buffer written;
    copy (index + width)
  in
  Buffer.add_char buffer '"';
  copy 0;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

(* Whether [key] can name a property without quotes. *)
let is_identifier key =
  let starts c =
    ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c = '_' || c = '$'
  in
  key <> ""
  && starts key.[0]
  && String.for_all (fun c -> starts c || ('0' <= c && c <= '9')) key

(* Precedence levels, loosest first. An expression is parenthesized when its
   own level is lower than the level its position requires. *)
let arrow_level = 0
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
  (* [**] is right-associative, and JavaScript rejects a unary operator
     directly on its left: [-a ** b] is a syntax error. *)
  | Exponent -> ("**", 8, primary_level, 8)

let pad indent = String.make (2 * indent) ' '

(* Print [expression] for a position that requires at least [required]. *)
let rec expr indent required expression =
  let arguments list =
    String.concat ", " (List.map (expr indent arrow_level) list)
  in
  let text, level =
    match expression with
    | Number literal -> (literal, primary_level)
    | Bool value -> (string_of_bool value, primary_level)
    | String text -> (string_literal text, primary_level)
    | Ident name -> (name, primary_level)
    | Array items -> ("[" ^ arguments items ^ "]", primary_level)
    | Object [] -> ("{}", primary_level)
    | Object properties ->
        let property (key, value) =
          Printf.sprintf "%s: %s"
            (if is_identifier key then key else string_literal key)
            (expr indent arrow_level value)
        in
        ( Printf.sprintf "{ %s }"
            (String.concat ", " (List.map property properties)),
          primary_level )
    | Member (target, property) ->
        (expr indent primary_level target ^ "." ^ property, primary_level)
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
           more. In the "false" branch it reads as an else-if chain. An arrow
           function is legal in either branch and hard to read in both, so
           both parenthesize it. *)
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
    | Arrow (params, body) ->
        (* An arrow function binds loosest of all. It stands bare as an
           argument, a definition or a returned value, and is parenthesized
           anywhere else, such as where it is called on the spot. *)
        let params = String.concat ", " params in
        ( (match body with
          | Expression (Object _ as value) ->
              (* A brace after the arrow would start a block. *)
              Printf.sprintf "(%s) => (%s)" params
                (expr indent arrow_level value)
          | Expression value ->
              Printf.sprintf "(%s) => %s" params (expr indent arrow_level value)
          | Block statements ->
              Printf.sprintf "(%s) => {\n%s%s}" params
                (block (indent + 1) statements)
                (pad indent)),
          arrow_level )
  in
  if level < required then "(" ^ text ^ ")" else text

and stmt indent statement =
  let pad = pad indent in
  match statement with
  | Const (name, value) ->
      Printf.sprintf "%sconst %s = %s;\n" pad name
        (expr indent arrow_level value)
  | Function (name, params, body) ->
      Printf.sprintf "%sfunction %s(%s) {\n%s%s}\n" pad name
        (String.concat ", " params)
        (block (indent + 1) body)
        pad
  | Return value ->
      Printf.sprintf "%sreturn %s;\n" pad (expr indent arrow_level value)
  | Evaluate value ->
      Printf.sprintf "%s%s;\n" pad (expr indent arrow_level value)
  | If _ -> pad ^ if_chain indent statement
  | Export names ->
      let name (local, exported) =
        if local = exported then local
        else Printf.sprintf "%s as %s" local exported
      in
      Printf.sprintf "%sexport { %s };\n" pad
        (String.concat ", " (List.map name names))
  | Comment text -> Printf.sprintf "%s// %s\n" pad text
  | Raw text -> text

(* An [if] statement without its leading indentation, so that an [else] holding
   only another [if] can continue on the same line as [else if]. *)
and if_chain indent statement =
  match statement with
  | If (condition, when_true, when_false) -> (
      let head =
        Printf.sprintf "if (%s) {\n%s%s}"
          (expr indent arrow_level condition)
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
