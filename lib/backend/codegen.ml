open Common
open Frontend
open Semantics

(* The largest integer a JavaScript number represents exactly: 2^53 - 1. *)
let max_safe_integer = 9007199254740991L

type context = {
  mutable uses_mod : bool;  (** Whether the [$mod] helper must be emitted. *)
}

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

let binary_op (op : Ast.binary_op) : Js.binary_op =
  match op with
  | Add | AddFloat -> Add
  | Sub | SubFloat -> Subtract
  | Mul | MulFloat -> Multiply
  | Div | DivFloat -> Divide
  | Mod -> Remainder
  | Pow -> Exponent
  | Eq -> StrictEqual
  | NotEq | Xor -> StrictNotEqual
  | Lt -> Less
  | LtEq -> LessEqual
  | Gt -> Greater
  | GtEq -> GreaterEqual
  | And -> And
  | Or -> Or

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
  | Var identifier -> Js.Ident (name identifier)
  | Constructor "True" -> Js.Bool true
  | Constructor "False" -> Js.Bool false
  | Constructor other -> invalid_arg ("Codegen: unknown constructor " ^ other)
  | Unary ((Negate | NegateFloat), operand) ->
      Js.Unary (Js.Negate, expression context operand)
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
  | Binary (Mod, left, right) ->
      (* [%] by zero is NaN, which is not an Int, so [mod] goes through a
         helper that fails instead. *)
      context.uses_mod <- true;
      Js.Call
        (Js.Ident "$mod", [ expression context left; expression context right ])
  | Binary (op, left, right) ->
      Js.Binary (binary_op op, expression context left, expression context right)
  | Call (callee, arguments) ->
      Js.Call
        (expression context callee, List.map (expression context) arguments)
  | If (condition, then_branch, else_branch) ->
      Js.Conditional
        ( expression context condition,
          expression context then_branch,
          expression context else_branch )
  | Let _ -> Js.Iife (body context expr)

(* Compile an expression whose value is returned: the body of a function, or
   of an immediately-invoked arrow function. *)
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

let mod_helper =
  Js.Function
    ( "$mod",
      [ "a"; "b" ],
      [
        Js.If
          ( Js.Binary (Js.StrictEqual, Js.Ident "b", Js.Number "0"),
            [
              Js.Throw (Js.New (Js.Ident "Error", [ Js.String "mod by zero" ]));
            ],
            [] );
        Js.Return (Js.Binary (Js.Remainder, Js.Ident "a", Js.Ident "b"));
      ] )

let program (checked : Type_checker.checked) : Js.stmt list =
  let context = { uses_mod = false } in
  let declarations = checked.functions @ checked.values in
  let compiled = List.map (declaration context) declarations in
  let exports =
    List.map
      (fun decl ->
        let identifier = (Ast.decl_name decl).node in
        (name identifier, identifier))
      declarations
  in
  [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
  @ (if context.uses_mod then [ mod_helper ] else [])
  @ compiled @ [ Js.Export exports ]

let generate checked =
  Diagnostics.catch (fun () -> Js.to_string (program checked))

(* Node.js glue around the module. A failure while the module loads would
   otherwise print a stack trace into the generated file. *)
let runner_prelude =
  {|process.on("uncaughtException", (error) => {
  console.error("runtime error: " + error.message);
  process.exit(1);
});
|}

let print_main (ty : Type_checker.ty) =
  match ty with
  | Int -> {|console.log(String(main));|}
  | Bool -> {|console.log(main ? "True" : "False");|}
  | Float ->
      {|console.log(Number.isInteger(main) ? main.toFixed(1) : String(main));|}

let generate_runnable (checked : Type_checker.checked) =
  Result.map
    (fun javascript ->
      String.concat "\n"
        [ runner_prelude; javascript; print_main checked.main_type; "" ])
    (generate checked)
