open Common
open Frontend
open Semantics

(* The largest integer a JavaScript number represents exactly: 2^53 - 1. *)
let max_safe_integer = 9007199254740991L

type context = {
  mutable helpers : Runtime.helper list;
      (** The runtime helpers the program needs. *)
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
  | Let _ -> true
  | If (_, then_branch, else_branch) ->
      needs_statements then_branch || needs_statements else_branch
  | _ -> false

let rec expression context (expr : Ast.expr) : Js.expr =
  match expr.node with
  | Int n ->
      if Int64.compare n max_safe_integer > 0 then
        Diagnostics.fail expr.location
          ~hint:
            (Printf.sprintf
               "an Int is a JavaScript number for now, which is exact only up \
                to %Ld"
               max_safe_integer)
          (Printf.sprintf
             "the integer %Ld is too large for the JavaScript backend" n);
      Js.Number (Int64.to_string n)
  | Float value -> Js.Number (float_literal value)
  | Var identifier -> (
      (* A built-in name cannot be redefined, so the name alone tells. *)
      match Type_checker.builtin identifier with
      | Some builtin -> builtin_value context builtin
      | None -> Js.Ident (name identifier))
  | Constructor "True" -> Js.Bool true
  | Constructor "False" -> Js.Bool false
  | Constructor other -> invalid_arg ("Codegen: unknown constructor " ^ other)
  | Unary ((Negate | NegateFloat), operand) ->
      Js.Unary (Js.Negate, expression context operand)
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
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
  | Let _ ->
      (* Statements standing in for an expression: an arrow function that is
         called on the spot. *)
      Js.Call (Js.Arrow ([], Js.Block (body context expr)), [])
  | Lambda (params, definition) ->
      Js.Arrow
        ( List.map (fun (param : Ast.param) -> name param.name.node) params,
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
  | _ -> [ Js.Return (expression context expr) ]

and declaration context (decl : Ast.decl) : Js.stmt =
  match decl.node with
  | Value { name = { node = identifier; _ }; body = definition; _ } ->
      Js.Const (name identifier, expression context definition)
  | Function { name = { node = identifier; _ }; params; body = definition; _ }
    ->
      Js.Function
        ( name identifier,
          List.map (fun (param : Ast.param) -> name param.name.node) params,
          body context definition )

let program (checked : Type_checker.checked) : Js.stmt list =
  let context = { helpers = [] } in
  let declarations = checked.functions @ checked.values in
  let compiled = List.map (declaration context) declarations in
  let helpers =
    Runtime.all
    |> List.filter (fun helper -> List.mem helper context.helpers)
    |> List.map (fun helper -> Js.Raw (Runtime.source helper))
  in
  let exports =
    List.map
      (fun decl ->
        let identifier = (Ast.decl_name decl).node in
        (name identifier, identifier))
      declarations
  in
  [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
  @ helpers @ compiled @ [ Js.Export exports ]

let generate checked =
  Diagnostics.catch (fun () -> Js.to_string (program checked))

(* Node.js glue around the module. A failure while the module loads would
   otherwise print a stack trace into the generated file.

   The glue shares a scope with the program, and a top-level Midnite name can
   spell any lowercase JavaScript global: a value named [console] replaces the
   real one for the whole script. So the glue reaches Node.js only through
   names that start with [$], which cannot appear in a Midnite name. The
   capitalised globals it uses, such as [String], cannot be Midnite values
   either. *)
let runner_prelude =
  {|import $console from "node:console";
import $process from "node:process";

$process.on("uncaughtException", (error) => {
  $console.error("runtime error: " + error.message);
  $process.exit(1);
});
|}

let print_main (ty : Type_checker.ty) =
  match ty with
  | Int -> {|$console.log(String(main));|}
  | Bool -> {|$console.log(main ? "True" : "False");|}
  | Float ->
      {|$console.log(Number.isInteger(main) ? main.toFixed(1) : String(main));|}
  | Function _ -> invalid_arg "Codegen: main cannot be a function"
  | Variable _ -> invalid_arg "Codegen: the type of main is not known"

let generate_runnable (checked : Type_checker.checked) =
  Result.map
    (fun javascript ->
      String.concat "\n"
        [ runner_prelude; javascript; print_main checked.main_type; "" ])
    (generate checked)
