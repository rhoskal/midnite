open Common
open Frontend
module Names = Map.Make (String)
module Name_set = Set.Make (String)

type ty = Int | Float | Bool | Function of ty list * ty

type checked = {
  functions : Ast.decl list;
  values : Ast.decl list;
  main_type : ty;
}

type builtin = To_float | Round | Floor | Ceiling | Truncate

let builtins =
  [
    ("to_float", To_float);
    ("round", Round);
    ("floor", Floor);
    ("ceiling", Ceiling);
    ("truncate", Truncate);
  ]

let builtin name = List.assoc_opt name builtins

let builtin_type builtin =
  match builtin with
  | To_float -> Function ([ Int ], Float)
  | Round | Floor | Ceiling | Truncate -> Function ([ Float ], Int)

type binding =
  | Value of ty
      (** Anything whose type is known. A function is a value like any other. *)
  | Unresolved  (** A top-level value whose type has not been worked out yet. *)

type entry = { binding : binding; defined_at : Location.t }

(* Everything in scope, by name. Shadowing is not allowed, so one flat map is
   enough. *)
type env = entry Names.t

(* The result of a function type is a whole type, so a function that returns
   a function needs no parentheses: [(Int) -> (Int) -> Int]. *)
let rec string_of_ty ty =
  match ty with
  | Int -> "Int"
  | Float -> "Float"
  | Bool -> "Bool"
  | Function (params, result) ->
      Printf.sprintf "(%s) -> %s"
        (String.concat ", " (List.map string_of_ty params))
        (string_of_ty result)

(* A type with its article, for messages: "an Int", "a Float". *)
let a ty =
  match ty with
  | Int -> "an Int"
  | Float -> "a Float"
  | Bool -> "a Bool"
  | Function _ -> Printf.sprintf "a function of type `%s`" (string_of_ty ty)

let plural count noun = if count = 1 then noun else noun ^ "s"

let rec resolve_type (annotation : Ast.type_expr) : ty =
  match annotation.node with
  | TypeName "Int" -> Int
  | TypeName "Float" -> Float
  | TypeName "Bool" -> Bool
  | TypeName name ->
      Diagnostics.fail annotation.location
        ~hint:"the types available so far are `Int`, `Float` and `Bool`"
        (Printf.sprintf "there is no type named `%s`" name)
  | TypeFunction (params, result) ->
      let params = List.map resolve_type params in
      Function (params, resolve_type result)

(* The parameter types and the result type that a [fun] declares. *)
let declared_type (params : Ast.param list) (return_type : Ast.type_expr) =
  let params =
    List.map (fun (param : Ast.param) -> resolve_type param.annotation) params
  in
  (params, resolve_type return_type)

(* What [name] refers to: a declaration in scope or, failing that, a built-in
   function. Built-in names cannot be redefined, so the order is not
   observable. *)
let lookup (env : env) name : binding option =
  match Names.find_opt name env with
  | Some entry -> Some entry.binding
  | None ->
      Option.map (fun builtin -> Value (builtin_type builtin)) (builtin name)

(* Fail if [name] is already in scope. *)
let ensure_new (env : env) (name : string Ast.located) =
  if builtin name.node <> None then
    Diagnostics.fail name.location
      ~hint:
        (Printf.sprintf
           "`%s` is a built-in function, and a name cannot be redefined while \
            another definition of it is in scope"
           name.node)
      (Printf.sprintf "`%s` is already defined" name.node);
  match Names.find_opt name.node env with
  | None -> ()
  | Some existing ->
      Diagnostics.fail name.location
        ~hint:
          (Printf.sprintf
             "`%s` is also defined on line %d, and a name cannot be redefined \
              while another definition of it is in scope"
             name.node existing.defined_at.position.line)
        (Printf.sprintf "`%s` is already defined" name.node)

(* How an operator's operands and result are typed. *)
type rule =
  | Fixed of ty * ty
      (** Both operands have the first type; result is the second. *)
  | Equality  (** Operands of the same type, whatever it is. *)
  | Ordering  (** Two [Int]s or two [Float]s. *)

let rule_of (op : Ast.binary_op) =
  match op with
  | Add | Sub | Mul | Div | Mod | Pow -> Fixed (Int, Int)
  | AddFloat | SubFloat | MulFloat | DivFloat | PowFloat -> Fixed (Float, Float)
  | And | Or | Xor -> Fixed (Bool, Bool)
  | Eq | NotEq -> Equality
  | Lt | LtEq | Gt | GtEq -> Ordering

(* The operator that does the same job for the other number type. *)
let counterpart (op : Ast.binary_op) : Ast.binary_op option =
  match op with
  | Add -> Some AddFloat
  | Sub -> Some SubFloat
  | Mul -> Some MulFloat
  | Div -> Some DivFloat
  | Pow -> Some PowFloat
  | AddFloat -> Some Add
  | SubFloat -> Some Sub
  | MulFloat -> Some Mul
  | DivFloat -> Some Div
  | PowFloat -> Some Pow
  | _ -> None

(* How to turn [expr], an Int, into a Float. *)
let to_float_advice (expr : Ast.expr) =
  match expr.node with
  | Int n -> Printf.sprintf "write this number as `%Ld.0`" n
  | _ -> "convert this Int with `to_float(…)`"

(* What to do about [expr] when it is one kind of number and the other kind is
   needed. Nothing converts between them implicitly. *)
let conversion_hint (expr : Ast.expr) ~expected ~actual =
  match (expected, actual) with
  | Float, Int -> Some (to_float_advice expr)
  | Int, Float ->
      Some
        "convert this Float with `round(…)`, `floor(…)`, `ceiling(…)` or \
         `truncate(…)`"
  | _ -> None

let operand_hint (op : Ast.binary_op) (operand : Ast.expr) ~expected ~actual =
  match (expected, actual, counterpart op) with
  | Int, Float, Some other ->
      Some
        (Printf.sprintf "`%s` works on Ints; use `%s` for Floats"
           (Ast.binary_op_symbol op)
           (Ast.binary_op_symbol other))
  | Float, Int, Some other ->
      Some
        (Printf.sprintf "`%s` works on Floats; use `%s` for Ints, or %s"
           (Ast.binary_op_symbol op)
           (Ast.binary_op_symbol other)
           (to_float_advice operand))
  | _ -> None

(* Fail because [param], a parameter of the anonymous function [lambda], has
   no annotation and the type that [lambda]'s context expects does not supply
   one. *)
let missing_parameter_type ?expected (lambda : Ast.expr)
    (params : Ast.lambda_param list) (param : Ast.lambda_param) =
  match expected with
  | None ->
      Diagnostics.fail param.name.location
        ~hint:
          (Printf.sprintf
             "nothing around this `fn` says what `%s` is; write `%s : Int`, \
              for example"
             param.name.node param.name.node)
        (Printf.sprintf "the parameter `%s` needs a type" param.name.node)
  | Some (Function _ as expected) ->
      let count = List.length params in
      Diagnostics.fail lambda.location
        (Printf.sprintf "this function takes %d %s, but %s is expected here"
           count (plural count "parameter") (a expected))
  | Some expected ->
      Diagnostics.fail lambda.location
        (Printf.sprintf "this is a function, but %s is expected here"
           (a expected))

(* The type of [expr]. [expected] is the type its context asks for, where the
   context states one. Its only use is to give types to the parameters of an
   [fn] that leaves them out: whoever passes [expected] still compares it with
   the result, and words the mismatch. This is as far as inference goes for
   now. *)
let rec infer ?expected (env : env) (expr : Ast.expr) : ty =
  match expr.node with
  | Int _ -> Int
  | Float _ -> Float
  | Constructor ("True" | "False") -> Bool
  | Constructor name ->
      Diagnostics.fail expr.location
        ~hint:"the constructors available so far are `True` and `False`"
        (Printf.sprintf "there is no constructor named `%s`" name)
  | Var name -> (
      match lookup env name with
      | Some (Value ty) -> ty
      | Some Unresolved ->
          (* Values are checked in dependency order, so this is unreachable
             unless that ordering is wrong. *)
          Diagnostics.fail expr.location
            (Printf.sprintf "the type of `%s` is not known at this point" name)
      | None ->
          Diagnostics.fail expr.location
            (Printf.sprintf "there is no value named `%s` in scope" name))
  | Unary (op, operand) ->
      let expected =
        match op with Negate -> Int | NegateFloat -> Float | Not -> Bool
      in
      let actual = infer env operand in
      if actual <> expected then
        Diagnostics.fail operand.location
          ?hint:
            (match (op, actual) with
            | Negate, Float -> Some "use `-.` to negate a Float"
            | NegateFloat, Int ->
                Some
                  (Printf.sprintf "use `-` to negate an Int, or %s"
                     (to_float_advice operand))
            | _ -> None)
          (Printf.sprintf "`%s` needs %s, but this is %s"
             (Ast.unary_op_symbol op) (a expected) (a actual));
      expected
  | Binary (op, left, right) -> infer_binary env op left right
  | Call (callee, arguments) -> infer_call env expr callee arguments
  | If (condition, then_branch, else_branch) ->
      let condition_type = infer env condition in
      if condition_type <> Bool then
        Diagnostics.fail condition.location
          (Printf.sprintf
             "the condition of an `if` must be a Bool, but this is %s"
             (a condition_type));
      let then_type = infer ?expected env then_branch in
      let else_type = infer ?expected env else_branch in
      if then_type <> else_type then
        Diagnostics.fail else_branch.location
          (Printf.sprintf
             "both branches of an `if` must have the same type, but the `then` \
              branch is %s and the `else` branch is %s"
             (a then_type) (a else_type));
      then_type
  | Let (declarations, body) ->
      let env = List.fold_left check_local env declarations in
      infer ?expected env body
  | Lambda (params, body) -> infer_lambda ?expected env expr params body

and infer_lambda ?expected env (lambda : Ast.expr)
    (params : Ast.lambda_param list) (body : Ast.expr) : ty =
  (* What the context says about each parameter and about the result. It says
     nothing unless it expects a function with this many parameters. *)
  let expected_params, expected_result =
    match expected with
    | Some (Function (expected_params, result))
      when List.compare_lengths expected_params params = 0 ->
        (List.map Option.some expected_params, Some result)
    | _ -> (List.map (fun _ -> None) params, None)
  in
  let env, param_types =
    List.fold_left2
      (fun (env, types) (param : Ast.lambda_param) expected_param ->
        ensure_new env param.name;
        let ty =
          match (param.annotation, expected_param) with
          | Some annotation, _ -> resolve_type annotation
          | None, Some ty -> ty
          | None, None -> missing_parameter_type ?expected lambda params param
        in
        ( Names.add param.name.node
            { binding = Value ty; defined_at = param.name.location }
            env,
          ty :: types ))
      (env, []) params expected_params
  in
  let result = infer ?expected:expected_result env body in
  Function (List.rev param_types, result)

and infer_binary env op (left : Ast.expr) (right : Ast.expr) : ty =
  let symbol = Ast.binary_op_symbol op in
  let left_type = infer env left in
  let right_type = infer env right in
  match rule_of op with
  | Fixed (expected, result) ->
      let check_operand (operand : Ast.expr) actual =
        if actual <> expected then
          Diagnostics.fail operand.location
            ?hint:(operand_hint op operand ~expected ~actual)
            (Printf.sprintf "`%s` needs %s on each side, but this is %s" symbol
               (a expected) (a actual))
      in
      check_operand left left_type;
      check_operand right right_type;
      result
  | (Equality | Ordering) as rule ->
      (if rule = Ordering then
         match left_type with
         | Int | Float -> ()
         | Bool | Function _ ->
             Diagnostics.fail left.location
               (Printf.sprintf "`%s` compares numbers, but this is %s" symbol
                  (a left_type)));
      if rule = Equality then (
        (* Whether two functions are the same has no answer that every
            backend would agree on, so the question cannot be asked. *)
        let can_be_compared (operand : Ast.expr) ty =
          match ty with
          | Int | Float | Bool -> ()
          | Function _ ->
              Diagnostics.fail operand.location
                ~hint:
                  "two functions cannot be tested for being the same; to \
                   compare what a function returns, call it first"
                (Printf.sprintf "`%s` cannot compare functions, but this is %s"
                   symbol (a ty))
        in
        can_be_compared left left_type;
        can_be_compared right right_type);
      if left_type <> right_type then
        Diagnostics.fail right.location
          (Printf.sprintf
             "`%s` compares two values of the same type, but the left side is \
              %s and the right side is %s"
             symbol (a left_type) (a right_type));
      Bool

and infer_call env (call : Ast.expr) (callee : Ast.expr) arguments : ty =
  (* Anything that is a function can be called. Messages name it when it has a
     name. *)
  let name = match callee.node with Var name -> Some name | _ -> None in
  let described =
    match name with
    | Some name -> Printf.sprintf "`%s`" name
    | None -> "this function"
  in
  let callee_type =
    match name with
    | Some name when lookup env name = None ->
        Diagnostics.fail callee.location
          (Printf.sprintf "there is no function named `%s` in scope" name)
    | _ -> infer env callee
  in
  match callee_type with
  | Function (params, result) ->
      let expected = List.length params in
      let actual = List.length arguments in
      if expected <> actual then
        Diagnostics.fail call.location
          (Printf.sprintf "%s takes %d %s, but this call passes %d" described
             expected
             (plural expected "argument")
             actual);
      let converts =
        (* All the built-ins are conversions so far. *)
        match name with
        | Some name -> builtin name <> None
        | None -> false
      in
      List.iteri
        (fun index (param, (argument : Ast.expr)) ->
          let argument_type = infer ~expected:param env argument in
          if argument_type <> param then
            Diagnostics.fail argument.location
              ?hint:
                (if converts && argument_type = result then
                   Some
                     (Printf.sprintf
                        "this is already %s, so there is nothing to convert"
                        (a result))
                 else
                   conversion_hint argument ~expected:param
                     ~actual:argument_type)
              (Printf.sprintf "argument %d of %s must be %s, but this is %s"
                 (index + 1) described (a param) (a argument_type)))
        (List.combine params arguments);
      result
  | ty ->
      Diagnostics.fail callee.location
        (Printf.sprintf "%s is %s, not a function, so it cannot be called"
           (match name with
           | Some name -> Printf.sprintf "`%s`" name
           | None -> "this")
           (a ty))

(* Check the definition of a value and return its type. *)
and check_value env (name : string Ast.located) annotation (body : Ast.expr) =
  match annotation with
  | None -> infer env body
  | Some annotation ->
      let expected = resolve_type annotation in
      let actual = infer ~expected env body in
      if actual <> expected then
        Diagnostics.fail body.location
          ?hint:(conversion_hint body ~expected ~actual)
          (Printf.sprintf "`%s` is annotated as %s, but its definition is %s"
             name.node (a expected) (a actual));
      expected

(* Check a function body. [env] must already contain the function itself, so
   that it can be recursive. *)
and check_function env (name : string Ast.located) (params : Ast.param list)
    (param_types, result) (body : Ast.expr) =
  let env =
    List.fold_left2
      (fun env (param : Ast.param) ty ->
        ensure_new env param.name;
        Names.add param.name.node
          { binding = Value ty; defined_at = param.name.location }
          env)
      env params param_types
  in
  let actual = infer ~expected:result env body in
  if actual <> result then
    Diagnostics.fail body.location
      ?hint:(conversion_hint body ~expected:result ~actual)
      (Printf.sprintf "`%s` is declared to return %s, but its body is %s"
         name.node (a result) (a actual))

(* Check a declaration inside a [let] block and bring it into scope. *)
and check_local env (decl : Ast.decl) : env =
  match decl.node with
  | Value { name; annotation; body } ->
      ensure_new env name;
      let ty = check_value env name annotation body in
      Names.add name.node { binding = Value ty; defined_at = name.location } env
  | Function { name; params; return_type; body } ->
      ensure_new env name;
      let param_types, result = declared_type params return_type in
      let env =
        Names.add name.node
          {
            binding = Value (Function (param_types, result));
            defined_at = name.location;
          }
          env
      in
      check_function env name params (param_types, result) body;
      env

let decl_body (decl : Ast.decl) =
  match decl.node with Value { body; _ } | Function { body; _ } -> body

(* The expressions directly inside [expr]. *)
let children (expr : Ast.expr) : Ast.expr list =
  match expr.node with
  | Int _ | Float _ | Var _ | Constructor _ -> []
  | Unary (_, operand) -> [ operand ]
  | Binary (_, left, right) -> [ left; right ]
  | Call (callee, arguments) -> callee :: arguments
  | If (condition, then_branch, else_branch) ->
      [ condition; then_branch; else_branch ]
  | Let (declarations, body) -> List.map decl_body declarations @ [ body ]
  | Lambda (_, body) -> [ body ]

(* The top-level names an expression mentions, in any position. Shadowing is
   not allowed, so a name that exists at the top level always means that
   declaration. *)
let rec references (top_level : env) (expr : Ast.expr) found =
  match expr.node with
  | Var name when Names.mem name top_level -> Name_set.add name found
  | _ ->
      List.fold_left
        (fun found child -> references top_level child found)
        found (children expr)

(* Whether [expr] mentions [name] in the body of an [fn]. *)
let mentions_inside_fn name (expr : Ast.expr) =
  let rec anywhere (expr : Ast.expr) =
    match expr.node with
    | Var other -> other = name
    | _ -> List.exists anywhere (children expr)
  in
  let rec inside_fn (expr : Ast.expr) =
    match expr.node with
    | Lambda (_, body) -> anywhere body
    | _ -> List.exists inside_fn (children expr)
  in
  inside_fn expr

let is_value (decl : Ast.decl) =
  match decl.node with Value _ -> true | Function _ -> false

(* Order the top-level values so that each comes after the values it needs.

   A value needs every value its definition mentions, and every value mentioned
   by a function it can reach, because evaluating the definition may call that
   function. A value that needs itself can never be computed.

   Mentioning a function counts as reaching it, called or not, and the body of
   an [fn] counts as part of the definition it is written in. That is what
   keeps the order right now that functions are values: a function can only be
   called where it was passed to, and it can only be passed from somewhere
   that mentions it, or that mentions the value or the [fn] it came from. The
   price is that a function which is only passed along, and not called until
   later, still has to come after everything it mentions. *)
let initialization_order (top_level : env) (declarations : Ast.decl list) =
  let by_name =
    List.fold_left
      (fun map (decl : Ast.decl) ->
        Names.add (Ast.decl_name decl).node decl map)
      Names.empty declarations
  in
  let mentions =
    Names.map
      (fun decl -> references top_level (decl_body decl) Name_set.empty)
      by_name
  in
  let needs name =
    let rec visit (values, seen_functions) name =
      if is_value (Names.find name by_name) then
        (Name_set.add name values, seen_functions)
      else if Name_set.mem name seen_functions then (values, seen_functions)
      else
        Name_set.fold
          (fun mentioned state -> visit state mentioned)
          (Names.find name mentions)
          (values, Name_set.add name seen_functions)
    in
    let values, _ =
      Name_set.fold
        (fun mentioned state -> visit state mentioned)
        (Names.find name mentions)
        (Name_set.empty, Name_set.empty)
    in
    values
  in
  let ordered = ref [] in
  let finished = ref Name_set.empty in
  (* [path] holds the values currently being placed, innermost first. *)
  let rec place path (decl : Ast.decl) =
    let name = Ast.decl_name decl in
    if not (Name_set.mem name.node !finished) then begin
      if List.mem name.node path then begin
        let rec cycle_from path members =
          match path with
          | [] -> members
          | member :: rest ->
              if member = name.node then member :: members
              else cycle_from rest (member :: members)
        in
        match cycle_from path [] with
        | [ _ ] | [] ->
            Diagnostics.fail name.location
              ~hint:
                (if mentions_inside_fn name.node (decl_body decl) then
                   Printf.sprintf
                     "`%s` is used inside an `fn`, and that counts as using it \
                      straight away; a function that calls itself is declared \
                      with `fun`"
                     name.node
                 else
                   Printf.sprintf
                     "computing `%s` would need `%s` itself, either directly \
                      or through a function it uses"
                     name.node name.node)
              (Printf.sprintf "the value `%s` is defined in terms of itself"
                 name.node)
        | members ->
            Diagnostics.fail name.location
              ~hint:"each of them needs another one to be computed first"
              (Printf.sprintf
                 "these values are defined in terms of each other: %s"
                 (String.concat ", " (List.map (Printf.sprintf "`%s`") members)))
      end;
      let path = name.node :: path in
      (* Visit dependencies in source order to keep the result stable. *)
      let needed = needs name.node in
      List.iter
        (fun (other : Ast.decl) ->
          if Name_set.mem (Ast.decl_name other).node needed then
            place path other)
        (List.filter is_value declarations);
      finished := Name_set.add name.node !finished;
      ordered := decl :: !ordered
    end
  in
  List.iter (place []) (List.filter is_value declarations);
  List.rev !ordered

let check_program (program : Ast.program) : checked =
  (* Bring every top-level name into scope first, so declarations can refer to
     each other in any order. *)
  let top_level =
    List.fold_left
      (fun env (decl : Ast.decl) ->
        let name = Ast.decl_name decl in
        ensure_new env name;
        let binding =
          match decl.node with
          | Value _ -> Unresolved
          | Function { params; return_type; _ } ->
              let params, result = declared_type params return_type in
              Value (Function (params, result))
        in
        Names.add name.node { binding; defined_at = name.location } env)
      Names.empty program.declarations
  in
  let values = initialization_order top_level program.declarations in
  let functions =
    List.filter (fun decl -> not (is_value decl)) program.declarations
  in
  let env =
    List.fold_left
      (fun env (decl : Ast.decl) ->
        match decl.node with
        | Value { name; annotation; body } ->
            let ty = check_value env name annotation body in
            Names.add name.node
              { binding = Value ty; defined_at = name.location }
              env
        | Function _ -> env)
      top_level values
  in
  List.iter
    (fun (decl : Ast.decl) ->
      match decl.node with
      | Function { name; params; return_type; body } ->
          check_function env name params (declared_type params return_type) body
      | Value _ -> ())
    functions;
  let main_type =
    match Names.find_opt "main" env with
    | Some { binding = Value (Function _ as ty); defined_at } ->
        let declared_with_fun =
          List.exists (fun decl -> (Ast.decl_name decl).node = "main") functions
        in
        Diagnostics.fail defined_at
          ~hint:
            (if declared_with_fun then
               "write `main : Int = …` instead of `fun main() …`"
             else
               Printf.sprintf
                 "this `main` is %s; call the function, so that `main` is what \
                  it returns"
                 (a ty))
          "`main` must be a value, not a function"
    | Some { binding = Value ty; _ } -> ty
    | Some { binding = Unresolved; _ } | None ->
        Diagnostics.fail program.eof
          ~hint:"add an entry point, for example `main : Int = 42`"
          "this file has no `main`"
  in
  { functions; values; main_type }

let check program = Diagnostics.catch (fun () -> check_program program)
