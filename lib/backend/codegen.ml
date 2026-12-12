open Common
open Frontend
open Semantics

(* The largest integer a JavaScript number represents exactly: 2^53 - 1. *)
let max_safe_integer = 9007199254740991L

type context = {
  mutable helpers : Runtime.helper list;
      (** The runtime helpers the program needs. *)
  structural : (int * int, unit) Hashtbl.t;
      (** Where the [==] and [/=] expressions that compare values of a declared
          type start and stop in the source. *)
  alone : (string, unit) Hashtbl.t;
      (** The constructors that are the only one of their type. A value of such
          a type needs no test to know how it was built. *)
  mutable temporaries : int;
      (** How many names have been made up in the declaration being compiled. *)
}

(* Refer to a runtime helper, noting that the module has to include it. *)
let helper context (wanted : Runtime.helper) : Js.expr =
  let rec need helper =
    if not (List.mem helper context.helpers) then begin
      context.helpers <- helper :: context.helpers;
      List.iter need (Runtime.requires helper)
    end
  in
  need wanted;
  Js.Ident (Runtime.name wanted)

(* Midnite names are valid JavaScript names unless JavaScript reserves them. A
   [$] cannot appear in a Midnite name, so the suffix cannot clash. *)
let name identifier =
  if Js.reserved identifier then identifier ^ "$" else identifier

(* The JavaScript names of the parameters of a function. One that is not used
   still needs a name, and JavaScript wants them all to differ. *)
let parameters (params : Ast.param list) =
  let _, names =
    List.fold_left
      (fun (unused, names) (param : Ast.param) ->
        if param.name.node = Ast.unused then
          ( unused + 1,
            (if unused = 0 then "_" else Printf.sprintf "_$%d" unused) :: names
          )
        else (unused, name param.name.node :: names))
      (0, []) params
  in
  List.rev names

(* A value of a declared type is an object: its constructor under [$], and the
   arguments of that constructor under [$0], [$1] and so on. A list is one of
   those, built by the two constructors that {!Semantics.Coverage} names. *)
let tag = "$"
let field index = Printf.sprintf "$%d" index

(* Whether [target] was built by [constructor]. *)
let built_by target constructor =
  Js.Binary (Js.StrictEqual, Js.Member (target, tag), Js.String constructor)

(* An integer literal. [n] can only be negative in a pattern. *)
let integer (location : Location.t) n : Js.expr =
  if Int64.compare (Int64.abs n) max_safe_integer > 0 then
    Diagnostics.fail location
      ~hint:
        (Printf.sprintf
           "an Int is a JavaScript number for now, which is exact only up to \
            %Ld"
           max_safe_integer)
      (Printf.sprintf "the integer %Ld is too large for the JavaScript backend"
         n);
  if Int64.compare n 0L < 0 then
    Js.Unary (Js.Negate, Js.Number (Int64.to_string (Int64.neg n)))
  else Js.Number (Int64.to_string n)

let float_literal value =
  if value = Float.infinity then "Infinity"
  else if Float.is_integer value && Float.abs value < 1e15 then
    Printf.sprintf "%.1f" value
  else
    (* The shortest text that reads back as the same float. *)
    let rec shortest precision =
      let text = Printf.sprintf "%.*g" precision value in
      if precision >= 17 || float_of_string text = value then text
      else shortest (precision + 1)
    in
    shortest 1

(* A binary operator compiles to a JavaScript operator, or to a call of a
   runtime helper when JavaScript has no operator with the right meaning: its
   [/] and [**] leave the integers, and its [%] gives [NaN] for zero. *)
type compiled_op = Operator of Js.binary_op | Helper of Runtime.helper

let binary_op (op : Ast.binary_op) : compiled_op =
  match op with
  | Add | AddFloat -> Operator Add
  | Sub | SubFloat -> Operator Subtract
  | Mul | MulFloat -> Operator Multiply
  | DivFloat -> Operator Divide
  | PowFloat -> Operator Exponent
  | Div -> Helper Div
  | Mod -> Helper Mod
  | Pow -> Helper Pow
  | Eq -> Operator StrictEqual
  | NotEq | Xor -> Operator StrictNotEqual
  | Lt -> Operator Less
  | LtEq -> Operator LessEqual
  | Gt -> Operator Greater
  | GtEq -> Operator GreaterEqual
  | And -> Operator And
  | Or -> Operator Or
  | Concat -> Operator Add
  | Cons -> Helper Cons
  | Append -> Helper Append

(* A call to a built-in function is compiled in place rather than as a call by
   name. *)
let builtin_call context (builtin : Type_checker.builtin) arguments : Js.expr =
  let whole math_function =
    Js.Call
      ( helper context Runtime.To_int,
        [ Js.Call (Js.Member (Js.Ident "Math", math_function), arguments) ] )
  in
  match (builtin, arguments) with
  | To_float, [ int ] ->
      (* Every Int is already a JavaScript number. Adding zero only turns the
         negative zero that Int arithmetic can produce into a plain zero. *)
      Js.Binary (Js.Add, int, Js.Number "0")
  | To_float, _ -> invalid_arg "Codegen: to_float takes one argument"
  | Round, _ -> Js.Call (helper context Runtime.Round, arguments)
  | Floor, _ -> whole "floor"
  | Ceiling, _ -> whole "ceil"
  | Truncate, _ -> whole "trunc"
  | Int_to_string, _ ->
      (* The digits of a whole number, and [0] for the negative zero that Int
         arithmetic can produce. *)
      Js.Call (Js.Ident "String", arguments)
  | Float_to_string, _ ->
      Js.Call (helper context Runtime.Float_to_string, arguments)

(* A built-in function used as a value. It has no JavaScript function of its
   own to refer to, so one is written on the spot around the code that a call
   compiles to. Every built-in takes one argument so far. *)
let builtin_value context (builtin : Type_checker.builtin) : Js.expr =
  let parameter = "x" in
  Js.Arrow
    ( [ parameter ],
      Js.Expression (builtin_call context builtin [ Js.Ident parameter ]) )

(* Whether an expression in return position has to be compiled as statements. *)
let rec needs_statements (expr : Ast.expr) =
  match expr.node with
  | Let _ | Match _ -> true
  | If (_, then_branch, else_branch) ->
      needs_statements then_branch || needs_statements else_branch
  | _ -> false

(* What has to hold for [pattern] to match [target], and the names that the
   pattern gives to parts of it. The tests are in the order they have to be
   made in: a part is only looked at once the value is known to have it. *)
let rec pattern_tests context (target : Js.expr) (pattern : Ast.pattern) :
    Js.expr list * Js.stmt list =
  match pattern.node with
  | PatternWildcard -> ([], [])
  | PatternName identifier -> ([], [ Js.Const (name identifier, target) ])
  | PatternInt n ->
      ([ Js.Binary (Js.StrictEqual, target, integer pattern.location n) ], [])
  | PatternString text ->
      ([ Js.Binary (Js.StrictEqual, target, Js.String text) ], [])
  | PatternConstructor ({ node = "True"; _ }, _) -> ([ target ], [])
  | PatternConstructor ({ node = "False"; _ }, _) ->
      ([ Js.Unary (Js.Not, target) ], [])
  | PatternConstructor (constructor, arguments) ->
      parts context target
        (if Hashtbl.mem context.alone constructor.node then []
         else [ built_by target constructor.node ])
        arguments
  | PatternList [] -> ([ built_by target Coverage.empty_list ], [])
  | PatternList (first :: rest) ->
      (* A first element, and a list of the others. *)
      parts context target
        [ built_by target Coverage.cons ]
        [ first; Ast.mk pattern.location (Ast.PatternList rest) ]
  | PatternCons (first, rest) ->
      parts context target [ built_by target Coverage.cons ] [ first; rest ]

(* The tests and the names for a value that passes [tests] and whose parts
   are matched by [patterns], in order. *)
and parts context target tests (patterns : Ast.pattern list) =
  List.fold_left
    (fun (tests, names) (index, pattern) ->
      let more_tests, more_names =
        pattern_tests context (Js.Member (target, field index)) pattern
      in
      (tests @ more_tests, names @ more_names))
    (tests, [])
    (List.mapi (fun index pattern -> (index, pattern)) patterns)

let rec expression context (expr : Ast.expr) : Js.expr =
  match expr.node with
  | Int n -> integer expr.location n
  | Float value -> Js.Number (float_literal value)
  | String text -> Js.String text
  | List [] -> helper context Runtime.Empty
  | List elements ->
      Js.Call
        ( helper context Runtime.List,
          [ Js.Array (List.map (expression context) elements) ] )
  | Var identifier -> (
      (* A built-in name cannot be redefined, so the name alone tells. *)
      match Type_checker.builtin identifier with
      | Some builtin -> builtin_value context builtin
      | None -> Js.Ident (name identifier))
  | Constructor "True" -> Js.Bool true
  | Constructor "False" -> Js.Bool false
  | Constructor identifier ->
      (* A function when it takes arguments and a value when it does not, as
         in Midnite. *)
      Js.Ident (name identifier)
  | Unary ((Negate | NegateFloat), operand) ->
      Js.Unary (Js.Negate, expression context operand)
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
  | Binary (((Eq | NotEq) as op), left, right)
    when Hashtbl.mem context.structural
           (expr.location.span.start, expr.location.span.stop) ->
      let equal =
        Js.Call
          ( helper context Runtime.Equal,
            [ expression context left; expression context right ] )
      in
      if op = Eq then equal else Js.Unary (Js.Not, equal)
  | Binary (Concat, _, _) -> (
      (* [<>] groups from the right and JavaScript's [+] from the left.
         Joining strings gives the same text either way, so the parts are
         joined in the order they are written, without parentheses. *)
      let rec parts (expr : Ast.expr) after =
        match expr.node with
        | Binary (Concat, left, right) -> parts left (parts right after)
        | _ -> expr :: after
      in
      match List.map (expression context) (parts expr []) with
      | first :: rest ->
          List.fold_left
            (fun text part -> Js.Binary (Js.Add, text, part))
            first rest
      | [] -> invalid_arg "Codegen: nothing to join")
  | Binary (op, left, right) -> (
      let left = expression context left in
      let right = expression context right in
      match binary_op op with
      | Operator op -> Js.Binary (op, left, right)
      | Helper wanted -> Js.Call (helper context wanted, [ left; right ]))
  | Call (callee, arguments) -> (
      let arguments = List.map (expression context) arguments in
      let builtin =
        match callee.node with
        | Var identifier -> Type_checker.builtin identifier
        | _ -> None
      in
      match builtin with
      | Some builtin -> builtin_call context builtin arguments
      | None -> Js.Call (expression context callee, arguments))
  | If (condition, then_branch, else_branch) ->
      Js.Conditional
        ( expression context condition,
          expression context then_branch,
          expression context else_branch )
  | Let _ | Match _ ->
      (* Statements standing in for an expression: an arrow function that is
         called on the spot. *)
      Js.Call (Js.Arrow ([], Js.Block (body context expr)), [])
  | Lambda (params, definition) ->
      Js.Arrow
        ( parameters params,
          if needs_statements definition then Js.Block (body context definition)
          else Js.Expression (expression context definition) )

(* Compile an expression whose value is returned: the body of a function, or
   of an arrow function with a block for a body. *)
and body context (expr : Ast.expr) : Js.stmt list =
  match expr.node with
  | Let (declarations, rest) ->
      List.map (declaration context) declarations @ body context rest
  | If (condition, then_branch, else_branch) when needs_statements expr ->
      [
        Js.If
          ( expression context condition,
            body context then_branch,
            body context else_branch );
      ]
  | Match { subject; branches; _ } ->
      (* The value is looked at many times, so it needs a name. *)
      let target, named =
        match subject.node with
        | Var identifier when Type_checker.builtin identifier = None ->
            (Js.Ident (name identifier), [])
        | _ ->
            context.temporaries <- context.temporaries + 1;
            let temporary = Printf.sprintf "$m%d" context.temporaries in
            ( Js.Ident temporary,
              [ Js.Const (temporary, expression context subject) ] )
      in
      (* The branches are tried in order. The type checker has made sure that
         one of them matches, so the last one is not tested. *)
      let rec chain (branches : Ast.branch list) =
        match branches with
        | [] -> invalid_arg "Codegen: a match without branches"
        | branch :: rest -> (
            let tests, names = pattern_tests context target branch.pattern in
            let chosen = names @ body context branch.body in
            match (tests, rest) with
            | [], _ | _, [] -> chosen
            | first :: more, _ ->
                [
                  Js.If
                    ( List.fold_left
                        (fun all test -> Js.Binary (Js.And, all, test))
                        first more,
                      chosen,
                      chain rest );
                ])
      in
      named @ chain branches
  | _ -> [ Js.Return (expression context expr) ]

and declaration context (decl : Ast.decl) : Js.stmt =
  match decl.node with
  | Value { name = { node = identifier; _ }; body = definition; _ } ->
      Js.Const (name identifier, expression context definition)
  | Function { name = { node = identifier; _ }; params; body = definition; _ }
    ->
      Js.Function (name identifier, parameters params, body context definition)

(* A constructor that takes arguments is a function that builds the object. One
   that takes none is that object, built once. *)
let constructor ((identifier, arguments) : string * Type_checker.ty list) :
    Js.stmt =
  let built_by = (tag, Js.String identifier) in
  match arguments with
  | [] -> Js.Const (name identifier, Js.Object [ built_by ])
  | _ ->
      let fields = List.mapi (fun index _ -> field index) arguments in
      Js.Function
        ( name identifier,
          fields,
          [
            Js.Return
              (Js.Object
                 (built_by
                 :: List.map (fun field -> (field, Js.Ident field)) fields));
          ] )

let program ?(needs = []) (checked : Type_checker.checked) : Js.stmt list =
  let context =
    {
      helpers = [];
      structural = Hashtbl.create 16;
      alone = Hashtbl.create 16;
      temporaries = 0;
    }
  in
  List.iter
    (fun (location : Location.t) ->
      Hashtbl.replace context.structural
        (location.span.start, location.span.stop)
        ())
    checked.structural_equalities;
  List.iter
    (fun (declaration : Type_checker.type_declaration) ->
      match declaration.constructors with
      | [ (only, _) ] -> Hashtbl.replace context.alone only ()
      | _ -> ())
    checked.type_declarations;
  let constructors =
    List.concat_map
      (fun (declaration : Type_checker.type_declaration) ->
        declaration.constructors)
      checked.type_declarations
  in
  let declarations = checked.functions @ checked.values in
  let compiled =
    List.map
      (fun decl ->
        context.temporaries <- 0;
        declaration context decl)
      declarations
  in
  (* What is wrapped around the module can call helpers too. *)
  List.iter (fun wanted -> ignore (helper context wanted)) needs;
  let helpers =
    Runtime.all
    |> List.filter (fun helper -> List.mem helper context.helpers)
    |> List.map (fun helper -> Js.Raw (Runtime.source helper))
  in
  let exports =
    List.map
      (fun identifier -> (name identifier, identifier))
      (List.map fst constructors
      @ List.map (fun decl -> (Ast.decl_name decl).node) declarations)
  in
  [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
  @ helpers
  @ List.map constructor constructors
  @ compiled @ [ Js.Export exports ]

let generate checked =
  Diagnostics.catch (fun () -> Js.to_string (program checked))

(* What JavaScript says when the stack is full, and what to say instead. *)
let stack_is_full = "the recursion went too deep for the JavaScript stack"

(* Node.js glue around the module. A failure while the module loads would
   otherwise print a stack trace into the generated file.

   The glue shares a scope with the program, and a top-level Midnite name can
   spell any lowercase JavaScript global: a value named [console] replaces the
   real one for the whole script. So the glue reaches Node.js only through
   names that start with [$], which cannot appear in a Midnite name. The
   capitalised globals it uses, such as [String], could only be taken by a
   constructor, and {!Js.reserved} has a constructor of such a name compiled
   under another one. *)
let runner_prelude =
  {|import $console from "node:console";
import $process from "node:process";

$process.on("uncaughtException", (error) => {
  const full = error instanceof RangeError && /call stack/.test(error.message);
  $console.error("runtime error: " + (full ? "|}
  ^ stack_is_full ^ {|" : error.message));
  $process.exit(1);
});
|}

(* Writes a value the way it is written in Midnite. JavaScript cannot tell an
   [Int] from a [Float] or say what a constructor carries, so the type comes
   along, as {!described} puts it, with what every type of the program
   declares. The type of what a constructor carries can mention the parameters
   of its type by number; [fill] puts the arguments of [type] in their place.

   A string is written as a literal, with its quotes and with the escapes that
   {!Frontend.Token.string_literal} writes. A list is walked in a loop, so
   that its length costs no stack. *)
let show =
  {|function $show(value, type, types) {
  if (type === "Int") {
    return String(value);
  }
  if (type === "Float") {
    return $float_to_string(value);
  }
  if (type === "Bool") {
    return value ? "True" : "False";
  }
  if (type === "String") {
    const escapes = { '"': '\\"', "\\": "\\\\", "\n": "\\n", "\t": "\\t", "\r": "\\r" };
    const escape = (character) =>
      escapes[character] ??
      "\\u{" + character.charCodeAt(0).toString(16).toUpperCase() + "}";
    return '"' + value.replace(/["\\\x00-\x1f\x7f]/g, escape) + '"';
  }
  if (type === "Function") {
    return "<function>";
  }
  if (type[0] === "List") {
    const elements = [];
    for (let rest = value; rest.$ === "::"; rest = rest.$1) {
      elements.push($show(rest.$0, type[1], types));
    }
    return "[" + elements.join(", ") + "]";
  }
  const fill = (part) => {
    if (typeof part === "number") {
      return type[part + 1];
    }
    return typeof part === "string" ? part : part.map(fill);
  };
  const carried = types[type[0]][value.$].map((part, index) =>
    $show(value["$" + index], fill(part), types),
  );
  if (carried.length === 0) {
    return value.$;
  }
  return value.$ + "(" + carried.join(", ") + ")";
}
|}

(* A type as [$show] reads it: a string for a type that is built in, a list of
   the name and the arguments for a declared type or for a list, and for a
   parameter of the type being declared, its place among [parameters]. *)
let rec described ~parameters (ty : Type_checker.ty) : Js.expr =
  match ty with
  | Int -> Js.String "Int"
  | Float -> Js.String "Float"
  | String -> Js.String "String"
  | Named ("Bool", []) -> Js.String "Bool"
  | Function _ -> Js.String "Function"
  | Named (identifier, arguments) ->
      Js.Array
        (Js.String identifier :: List.map (described ~parameters) arguments)
  | Variable identifier -> (
      match List.find_index (String.equal identifier) parameters with
      | Some index -> Js.Number (string_of_int index)
      | None -> invalid_arg "Codegen: a type variable that is not a parameter")

(* A [main] that is a [String] is what the program has to say, so the text
   itself is printed. Anything else is printed the way it is written, a string
   inside it included. *)
let print_main (checked : Type_checker.checked) =
  match checked.main_type with
  | Int -> {|$console.log(String(main));|}
  | Named ("Bool", []) -> {|$console.log(main ? "True" : "False");|}
  | Float -> {|$console.log($float_to_string(main));|}
  | String -> {|$console.log(main);|}
  | Named _ as ty ->
      let types =
        Js.Object
          (List.map
             (fun (declaration : Type_checker.type_declaration) ->
               ( declaration.name,
                 Js.Object
                   (List.map
                      (fun (identifier, arguments) ->
                        ( identifier,
                          Js.Array
                            (List.map
                               (described ~parameters:declaration.parameters)
                               arguments) ))
                      declaration.constructors) ))
             checked.type_declarations)
      in
      (* The printer ends a module with a newline, and so does the script. *)
      show ^ "\n"
      ^ String.trim
          (Js.to_string
             [
               Js.Evaluate
                 (Js.Call
                    ( Js.Member (Js.Ident "$console", "log"),
                      [
                        Js.Call
                          ( Js.Ident "$show",
                            [
                              Js.Ident "main";
                              described ~parameters:[] ty;
                              types;
                            ] );
                      ] ));
             ])
  | Function _ -> invalid_arg "Codegen: main cannot be a function"
  | Variable _ -> invalid_arg "Codegen: the type of main is not known"

let generate_runnable (checked : Type_checker.checked) =
  (* Printing a [Float], on its own or inside another value, goes through the
     helper that [float_to_string] compiles to. *)
  let needs =
    match checked.main_type with
    | Named ("Bool", []) | Int | String | Function _ | Variable _ -> []
    | Float | Named _ -> [ Runtime.Float_to_string ]
  in
  Result.map
    (fun javascript ->
      String.concat "\n" [ runner_prelude; javascript; print_main checked; "" ])
    (Diagnostics.catch (fun () -> Js.to_string (program ~needs checked)))
