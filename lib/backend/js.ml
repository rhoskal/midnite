type unary_op = Negate | Not | BitNot

type binary_op =
  | Or
  | And
  | BitOr
  | BitXor
  | BitAnd
  | StrictEqual
  | StrictNotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | ShiftLeft
  | ShiftRight
  | Add
  | Subtract
  | Multiply
  | Divide
  | Exponent

type expr =
  | Number of string
  | BigInt of string
  | Bool of bool
  | String of string
  | Ident of string
  | Array of expr list
  | Object of (string * expr) list
  | Spread of expr * (string * expr) list
  | Member of expr * string
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of expr * expr * expr
  | Call of expr * expr list
  | Arrow of string list * arrow_body
  | Generator of stmt list
  | Yield of expr
  | Await of expr

and arrow_body = Expression of expr | Block of stmt list

and stmt =
  | Const of string * expr
  | Function of string * string list * stmt list
  | Return of expr
  | Throw_error of string
  | Evaluate of expr
  | If of expr * stmt list * stmt list
  | Loop of stmt list
  | Assign of string * expr
  | Continue
  | Export of (string * string) list
  | Import of (string * string) list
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
let unary_level = 13
let primary_level = 14

(* [(symbol, own level, level required on the left, level required on the
   right)]. Requiring one level more on the right makes an operator
   left-associative. *)
let binary_info op =
  let left_associative symbol level = (symbol, level, level, level + 1) in
  match op with
  | Or -> left_associative "||" 2
  | And -> left_associative "&&" 3
  | BitOr -> left_associative "|" 4
  | BitXor -> left_associative "^" 5
  | BitAnd -> left_associative "&" 6
  | StrictEqual -> left_associative "===" 7
  | StrictNotEqual -> left_associative "!==" 7
  | Less -> left_associative "<" 8
  | LessEqual -> left_associative "<=" 8
  | Greater -> left_associative ">" 8
  | GreaterEqual -> left_associative ">=" 8
  | ShiftLeft -> left_associative "<<" 9
  | ShiftRight -> left_associative ">>" 9
  | Add -> left_associative "+" 10
  | Subtract -> left_associative "-" 10
  | Multiply -> left_associative "*" 11
  | Divide -> left_associative "/" 11
  (* [**] is right-associative, and JavaScript rejects a unary operator
     directly on its left: [-a ** b] is a syntax error. *)
  | Exponent -> ("**", 12, primary_level, 12)

(* How loosely the outermost part of [expression] binds. *)
let level expression =
  match expression with
  | Number _ | BigInt _ | Bool _ | String _ | Ident _ | Array _ | Object _
  | Spread _ | Member _ | Call _ | Generator _ | Yield _ ->
      primary_level
  | Unary _ | Await _ -> unary_level
  | Binary (op, _, _) ->
      let _, level, _, _ = binary_info op in
      level
  | Conditional _ -> conditional_level
  | Arrow _ -> arrow_level

let pad buffer indent = Buffer.add_string buffer (String.make (2 * indent) ' ')

(* The printer writes into one buffer. Making the text of an expression out of
   the texts of its parts would copy the innermost part once for every level
   around it, and a chain of operators is as deep as it is long: the time
   would grow with the square of its length. *)

(* At the start of a statement or just after [=>], a brace starts a block.
   Pass that restriction to the part that prints the first token, unless a
   parenthesis already comes first. *)
let rec expr ?(no_brace = false) buffer indent required expression =
  let add = Buffer.add_string buffer in
  let parenthesized =
    level expression < required
    || match expression with Object _ | Spread _ -> no_brace | _ -> false
  in
  let no_brace = no_brace && not parenthesized in
  if parenthesized then add "(";
  (match expression with
  | Number literal -> add literal
  | BigInt digits ->
      add digits;
      add "n"
  | Bool value -> add (string_of_bool value)
  | String text -> add (string_literal text)
  | Ident name -> add name
  | Array items ->
      add "[";
      arguments buffer indent items;
      add "]"
  | Object [] -> add "{}"
  | Object properties ->
      add "{ ";
      List.iteri
        (fun index (key, value) ->
          if index > 0 then add ", ";
          add (if is_identifier key then key else string_literal key);
          add ": ";
          expr buffer indent arrow_level value)
        properties;
      add " }"
  | Spread (base, properties) ->
      add "{ ...";
      expr buffer indent arrow_level base;
      List.iter
        (fun (key, value) ->
          add ", ";
          add (if is_identifier key then key else string_literal key);
          add ": ";
          expr buffer indent arrow_level value)
        properties;
      add " }"
  | Member (target, property) ->
      expr ~no_brace buffer indent primary_level target;
      add ".";
      add property
  | Unary (op, operand) ->
      add (match op with Negate -> "-" | Not -> "!" | BitNot -> "~");
      (* [-(-x)] must not be printed as the decrement operator [--x]. *)
      let apart =
        match (op, operand) with
        | Negate, Unary (Negate, _) -> true
        | _ -> false
      in
      if apart then add "(";
      expr buffer indent unary_level operand;
      if apart then add ")"
  | Binary (op, left, right) ->
      let symbol, _, left_level, right_level = binary_info op in
      expr ~no_brace buffer indent left_level left;
      add " ";
      add symbol;
      add " ";
      expr buffer indent right_level right
  | Conditional (condition, when_true, when_false) ->
      (* A conditional nested in the "true" branch is legal without
         parentheses but hard to read, so that branch asks for one level more.
         In the "false" branch it reads as an else-if chain. An arrow function
         is legal in either branch and hard to read in both, so both
         parenthesize it. *)
      expr ~no_brace buffer indent (conditional_level + 1) condition;
      add " ? ";
      expr buffer indent (conditional_level + 1) when_true;
      add " : ";
      expr buffer indent conditional_level when_false
  | Call (callee, list) ->
      expr ~no_brace buffer indent primary_level callee;
      add "(";
      arguments buffer indent list;
      add ")"
  | Generator statements ->
      add "(function* () {\n";
      block buffer (indent + 1) statements;
      pad buffer indent;
      add "})()"
  | Yield value ->
      add "(yield ";
      expr buffer indent arrow_level value;
      add ")"
  | Await value ->
      add "await ";
      expr buffer indent unary_level value
  | Arrow (params, body) -> (
      (* An arrow function binds loosest of all. It stands bare as an
         argument, a definition or a returned value, and is parenthesized
         anywhere else, such as where it is called on the spot. *)
      add "(";
      add (String.concat ", " params);
      add ") => ";
      match body with
      | Expression value -> expr ~no_brace:true buffer indent arrow_level value
      | Block statements ->
          add "{\n";
          block buffer (indent + 1) statements;
          pad buffer indent;
          add "}"));
  if parenthesized then add ")"

(* The items of an array or the arguments of a call, between commas. *)
and arguments buffer indent list =
  List.iteri
    (fun index item ->
      if index > 0 then Buffer.add_string buffer ", ";
      expr buffer indent arrow_level item)
    list

and stmt buffer indent statement =
  let add = Buffer.add_string buffer in
  match statement with
  | Const (name, value) ->
      pad buffer indent;
      add "const ";
      add name;
      add " = ";
      expr buffer indent arrow_level value;
      add ";\n"
  | Function (name, params, body) ->
      pad buffer indent;
      add "function ";
      add name;
      add "(";
      add (String.concat ", " params);
      add ") {\n";
      block buffer (indent + 1) body;
      pad buffer indent;
      add "}\n"
  | Return value ->
      pad buffer indent;
      add "return ";
      expr buffer indent arrow_level value;
      add ";\n"
  | Throw_error message ->
      pad buffer indent;
      add "throw new Error(";
      add (string_literal message);
      add ");\n"
  | Evaluate value ->
      pad buffer indent;
      expr ~no_brace:true buffer indent arrow_level value;
      add ";\n"
  | If _ ->
      pad buffer indent;
      if_chain buffer indent statement
  | Loop body ->
      pad buffer indent;
      add "while (true) {\n";
      block buffer (indent + 1) body;
      pad buffer indent;
      add "}\n"
  | Assign (name, value) ->
      pad buffer indent;
      add name;
      add " = ";
      expr buffer indent arrow_level value;
      add ";\n"
  | Continue ->
      pad buffer indent;
      add "continue;\n"
  | Export names ->
      let name (local, exported) =
        if local = exported then local
        else Printf.sprintf "%s as %s" local exported
      in
      pad buffer indent;
      add "export { ";
      add (String.concat ", " (List.map name names));
      add " };\n"
  | Import modules ->
      List.iter
        (fun (name, path) ->
          pad buffer indent;
          add "import * as ";
          add name;
          add " from ";
          add (string_literal path);
          add ";\n")
        modules
  | Comment text ->
      pad buffer indent;
      add "// ";
      add text;
      add "\n"
  | Raw text -> add text

(* An [if] statement without its leading indentation, so that an [else] holding
   only another [if] can continue on the same line as [else if]. *)
and if_chain buffer indent statement =
  let add = Buffer.add_string buffer in
  match statement with
  | If (condition, when_true, when_false) -> (
      add "if (";
      expr buffer indent arrow_level condition;
      add ") {\n";
      block buffer (indent + 1) when_true;
      pad buffer indent;
      add "}";
      match when_false with
      | [] -> add "\n"
      | [ (If _ as nested) ] ->
          add " else ";
          if_chain buffer indent nested
      | _ ->
          add " else {\n";
          block buffer (indent + 1) when_false;
          pad buffer indent;
          add "}\n")
  | other -> stmt buffer indent other

and block buffer indent statements = List.iter (stmt buffer indent) statements

let to_string program =
  let buffer = Buffer.create 4096 in
  List.iteri
    (fun index statement ->
      if index > 0 then Buffer.add_char buffer '\n';
      stmt buffer 0 statement)
    program;
  Buffer.contents buffer
