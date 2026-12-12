open Common
open Frontend
open Types
module Names = Map.Make (String)
module Name_set = Set.Make (String)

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

let builtin_type builtin : Types.t =
  match builtin with
  | To_float -> Function ([ Int ], Float)
  | Round | Floor | Ceiling | Truncate -> Function ([ Float ], Int)

let builtin_types : (string * Types.t) list =
  [ ("Int", Int); ("Float", Float); ("Bool", Bool) ]

type binding =
  | Value of Types.t
      (** Anything whose type is known. A function is a value like any other,
          and a generic one has quantified variables in its type. *)
  | Unresolved
      (** A top-level declaration whose type has not been worked out yet. *)

(* Whether the type of a name can have been settled by an earlier use of it,
   which is worth saying when a later use does not fit. *)
type origin =
  | Stated  (** Its declaration says what it is. *)
  | Parameter  (** A parameter without an annotation. *)
  | Open_value
      (** A local value whose definition left part of its type unknown. *)
  | In_progress of bool list
      (** A [fun] with an incomplete signature, seen from its own definition or
          from a function that is checked with it: it has one type there. The
          list says which of its parameters are annotated. *)

type entry = { binding : binding; defined_at : Location.t; origin : origin }

(* A type variable in scope, and the [fun] whose signature introduced it. *)
type type_variable = { variable : Types.t; owner : string }

(* A comparison whose operands had no known type when it was checked. *)
type comparison = {
  op : Ast.binary_op;
  left : Ast.expr;
  right : Ast.expr;
  compared : Types.t;  (** The type of both operands. *)
  written_in : string list;
      (** The declarations around the comparison, innermost first. *)
}

(* A [fun] whose body has not been checked yet. *)
type unfinished = {
  name : string Ast.located;
  params : Ast.param list;
  returns_as_declared : bool;  (** Whether the signature has a return type. *)
  body : Ast.expr;
  type_variables : type_variable Names.t;
      (** The type variables in scope in the body. *)
  param_types : Types.t list;
  result : Types.t;
  own_type : Types.t;
      (** How the function is seen from its own body and from the functions
          checked with it. *)
  own_origin : origin;
      (** [Stated] when the signature is complete, and [own_type] is then the
          type the function has for everyone. *)
}

type env = {
  names : entry Names.t;
      (** Everything in scope, by name. Shadowing is not allowed, so one flat
          map is enough. *)
  type_variables : type_variable Names.t;
      (** The type variables of the [fun]s around this point. *)
  level : int;
      (** How deep in declarations that can be generic; see {!Types}. *)
  inside : string list;  (** The declarations around, innermost first. *)
  waiting : comparison list ref;
      (** Comparisons that are waiting for the type of their operands, most
          recent first. *)
}

(* A type with its article, for messages: "an Int", "a Float". [show] writes
   the type itself. *)
let with_article show ty =
  match resolve ty with
  | Int -> "an Int"
  | Float -> "a Float"
  | Bool -> "a Bool"
  | Function _ -> Printf.sprintf "a function of type `%s`" (show ty)
  | Variable _ -> Printf.sprintf "a value of type `%s`" (show ty)

(* The same, for a message that mentions all of [types]: a type variable keeps
   one name throughout the message. *)
let describing types = with_article (Types.printer types)
let a ty = describing [ ty ] ty
let plural count noun = if count = 1 then noun else noun ^ "s"

(* The first hint there is. More specific hints go first. *)
let first_hint hints = List.find_map Fun.id hints

(* The type an annotation spells. [variable] says what a type variable means
   where the annotation is written. *)
let rec resolve_type ~variable (annotation : Ast.type_expr) : Types.t =
  match annotation.node with
  | TypeName name -> (
      match List.assoc_opt name builtin_types with
      | Some ty -> ty
      | None ->
          Diagnostics.fail annotation.location
            ~hint:"the types available so far are `Int`, `Float` and `Bool`"
            (Printf.sprintf "there is no type named `%s`" name))
  | TypeVariable name
    when List.mem_assoc (String.capitalize_ascii name) builtin_types ->
      (* A lowercase name is a type variable, so [int] would quietly make a
         function generic. *)
      Diagnostics.fail annotation.location
        ~hint:
          (Printf.sprintf "type names start with an uppercase letter, like `%s`"
             (String.capitalize_ascii name))
        (Printf.sprintf "expected a type, but found the name `%s`" name)
  | TypeVariable name -> variable (Ast.mk annotation.location name)
  | TypeFunction (params, result) ->
      let params = List.map (resolve_type ~variable) params in
      Function (params, resolve_type ~variable result)

(* What a type variable means in the annotation of a value or of an [fn]
   parameter: the variable of that name in scope. Only the signature of a
   [fun] introduces one. *)
let type_variable_in_scope env ~hint (name : string Ast.located) =
  match Names.find_opt name.node env.type_variables with
  | Some { variable; _ } -> variable
  | None ->
      Diagnostics.fail name.location ~hint
        (Printf.sprintf "there is no type variable named `%s` in scope"
           name.node)

(* What the signature of the [fun] called [name] states: the type of each
   parameter and of the result, where it is written, and the type variables in
   scope in the body. A type variable that is not in scope yet is introduced
   here, as a variable that stands for any type while the body is checked. *)
let signature env ~level (name : string Ast.located) (params : Ast.param list)
    return_type =
  let scope = ref env.type_variables in
  let variable (written : string Ast.located) =
    match Names.find_opt written.node !scope with
    | Some { variable; _ } -> variable
    | None ->
        let variable = Types.rigid ~level written.node in
        scope := Names.add written.node { variable; owner = name.node } !scope;
        variable
  in
  let stated annotation = Option.map (resolve_type ~variable) annotation in
  let params =
    List.map (fun (param : Ast.param) -> stated param.annotation) params
  in
  let result = stated return_type in
  (!scope, params, result)

(* The type of a [fun] whose signature leaves nothing out. That is its type
   for everyone, whatever its body turns out to be, so it is known before
   anything is checked and the function can be used at more than one type even
   inside its own definition. *)
let declared_type env (name : string Ast.located) params return_type =
  let _, params, result =
    signature env ~level:(env.level + 1) name params return_type
  in
  match result with
  | Some result when List.for_all Option.is_some params ->
      let ty = Function (List.filter_map Fun.id params, result) in
      Types.generalize ~level:env.level ty;
      Some ty
  | _ -> None

(* What [name] refers to: a declaration in scope or, failing that, a built-in
   function. Built-in names cannot be redefined, so the order is not
   observable. *)
let lookup (env : env) name : binding option =
  match Names.find_opt name env.names with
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
  match Names.find_opt name.node env.names with
  | None -> ()
  | Some existing ->
      Diagnostics.fail name.location
        ~hint:
          (Printf.sprintf
             "`%s` is also defined on line %d, and a name cannot be redefined \
              while another definition of it is in scope"
             name.node existing.defined_at.position.line)
        (Printf.sprintf "`%s` is already defined" name.node)

(* Bring [name] into scope with a type. *)
let bind (env : env) (name : string Ast.located) ty origin =
  {
    env with
    names =
      Names.add name.node
        { binding = Value ty; defined_at = name.location; origin }
        env.names;
  }

(* How an operator's operands and result are typed. *)
type rule =
  | Fixed of Types.t * Types.t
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
  match (resolve expected, resolve actual) with
  | Float, Int -> Some (to_float_advice expr)
  | Int, Float ->
      Some
        "convert this Float with `round(…)`, `floor(…)`, `ceiling(…)` or \
         `truncate(…)`"
  | _ -> None

let operand_hint (op : Ast.binary_op) (operand : Ast.expr) ~expected ~actual =
  match (resolve expected, resolve actual, counterpart op) with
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

(* The name of the type variable that [ty] is, if it is one that a signature
   introduced and that is still being checked against. *)
let rigid_name ty =
  match resolve ty with
  | Variable { contents = Rigid (name, _) } -> Some name
  | _ -> None

(* " of `f`", for the [fun] whose signature introduced the type variable. *)
let of_owner env name =
  match Names.find_opt name env.type_variables with
  | Some { owner; _ } -> Printf.sprintf " of `%s`" owner
  | None -> ""

(* What to say when one side of a mismatch is a type variable from a
   signature: it is a promise to the callers, so the body cannot treat it as
   any type in particular. *)
let type_variable_hint env ~expected ~actual =
  let show = Types.printer [ expected; actual ] in
  let explain name ty other =
    match (rigid_name other, resolve other) with
    | Some other_name, _ when other_name = name ->
        (* Only functions that are checked together can bring two variables
           of one name face to face. *)
        Some
          (Printf.sprintf
             "each `fun` has its own `%s`, and the two can stand for different \
              types; functions that call each other can only use one another \
              at any type when the signature of the one used is complete"
             name)
    | Some _, _ ->
        Some
          (Printf.sprintf
             "`%s` and `%s` are type variables, and each can stand for a \
              different type"
             (show expected) (show actual))
    | None, (Int | Float | Bool) ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type; write \
              `%s` instead of `%s` if it is always %s"
             (show ty) (of_owner env name) (show other) (show ty) (a other))
    | None, Variable { contents = Unsolved _ } ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type, but \
              what it meets here has one type, decided outside that function"
             (show ty) (of_owner env name))
    | None, _ ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type, and \
              nothing can be assumed about it"
             (show ty) (of_owner env name))
  in
  match (rigid_name expected, rigid_name actual) with
  | Some name, _ -> explain name expected actual
  | None, Some name -> explain name actual expected
  | None, None -> None

(* What to say when [expr] has a type that does not fit and it is a name whose
   type an earlier use settled, rather than its declaration. *)
let settled_hint env (expr : Ast.expr) =
  match expr.node with
  | Var name -> (
      match Names.find_opt name env.names with
      | Some
          { binding = Value ty; origin = (Parameter | Open_value) as origin; _ }
        -> (
          match resolve ty with
          | Variable { contents = Unsolved _ } -> None
          | _ ->
              Some
                (match origin with
                | Parameter ->
                    Printf.sprintf
                      "`%s` has no annotation, so its type comes from how it \
                       is used, and an earlier use made it %s"
                      name (a ty)
                | Open_value | Stated | In_progress _ ->
                    Printf.sprintf
                      "`%s` is a value, so it has one type, and an earlier use \
                       made it %s; only a `fun` can work for more than one \
                       type"
                      name (a ty)))
      | _ -> None)
  | _ -> None

(* What to say when argument number [index] does not fit [callee] because
   [callee] is a [fun] that is still being checked. Until that is done it has
   one type, and a parameter without an annotation takes its type from the
   first use. Whether the function could be generic there is not known yet, so
   the hint says how to state that it is. *)
let in_progress_hint env (callee : Ast.expr) index param =
  let in_progress name =
    match Names.find_opt name env.names with
    | Some { origin = In_progress annotated; _ } -> Some annotated
    | _ -> None
  in
  match callee.node with
  | Var name -> (
      match in_progress name with
      | Some annotated when not (List.nth annotated index) ->
          let where, whose =
            if List.mem name env.inside then
              ( Printf.sprintf "inside its own definition `%s` has one type" name,
                "" )
            else
              ( (match
                   List.find_opt
                     (fun other -> in_progress other <> None)
                     env.inside
                 with
                | Some other ->
                    Printf.sprintf
                      "`%s` and `%s` depend on each other, so `%s` has one \
                       type inside `%s`"
                      name other name other
                | None -> Printf.sprintf "`%s` has one type here" name),
                Printf.sprintf " of `%s`" name )
          in
          Some
            (Printf.sprintf
               "%s, and an earlier use made this parameter %s; to use it at \
                more than one type there, annotate every parameter and the \
                result%s"
               where (a param) whose)
      | _ -> None)
  | _ -> None

(* The hint for a mismatch at [expr] that nothing more specific explains. *)
let mismatch_hint env (expr : Ast.expr) ~expected ~actual =
  first_hint [ type_variable_hint env ~expected ~actual; settled_hint env expr ]

(* Fail because the types at [at] could only be the same if [variable] stood
   for [ty], which contains it. *)
let infinite_type (at : Location.t) variable ty =
  let show = Types.printer [ variable; ty ] in
  Diagnostics.fail at
    ~hint:
      "no type contains itself; this usually comes from a function that is \
       passed to itself or returned from itself, so look for a call that is \
       missing its arguments"
    (Printf.sprintf
       "this would need a type that contains itself: `%s` would have to be `%s`"
       (show variable) (show ty))

(* Make [actual] the same type as [expected], solving what is still unknown in
   either. [otherwise] reports a mismatch, which every place words in its own
   way; [at] is the expression whose type is [actual]. *)
let unify_at (at : Location.t) ~expected ~actual ~otherwise =
  match Types.unify expected actual with
  | Ok () -> ()
  | Error Mismatch -> otherwise ()
  | Error (Infinite (variable, ty)) -> infinite_type at variable ty

(* Fail if [ty], the type of [operand], is known and is one that the
   comparison [op] cannot work on. *)
let check_comparable env (op : Ast.binary_op) (operand : Ast.expr) ty =
  let symbol = Ast.binary_op_symbol op in
  match (rule_of op, resolve ty) with
  | Ordering, (Bool | Function _) ->
      Diagnostics.fail operand.location
        (Printf.sprintf "`%s` compares numbers, but this is %s" symbol (a ty))
  | Equality, Function _ ->
      (* Whether two functions are the same has no answer that every backend
         would agree on, so the question cannot be asked. *)
      Diagnostics.fail operand.location
        ~hint:
          "two functions cannot be tested for being the same; to compare what \
           a function returns, call it first"
        (Printf.sprintf "`%s` cannot compare functions, but this is %s" symbol
           (a ty))
  | Ordering, Variable { contents = Rigid (name, _) } ->
      Diagnostics.fail operand.location
        ~hint:
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type; write \
              `Int` or `Float` instead of `%s`"
             name (of_owner env name) name)
        (Printf.sprintf "`%s` compares two Ints or two Floats, but this is %s"
           symbol (a ty))
  | Equality, Variable { contents = Rigid (name, _) } ->
      Diagnostics.fail operand.location
        ~hint:
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type, even a \
              function; write a type such as `Int` instead of `%s`"
             name (of_owner env name) name)
        (Printf.sprintf
           "`%s` needs to know the type of what it compares, but this is %s"
           symbol (a ty))
  | _ -> ()

(* Fail because nothing in the declaration called [owner] says what
   [comparison] compares. A function's type comes from its definition alone, so
   its callers cannot be what settles it. *)
let unsettled_comparison (comparison : comparison) ~owner ~is_function =
  let symbol = Ast.binary_op_symbol comparison.op in
  let operand_name =
    List.find_map
      (fun (operand : Ast.expr) ->
        match operand.node with Var name -> Some name | _ -> None)
      [ comparison.left; comparison.right ]
  in
  let what_to_write =
    match operand_name with
    | Some name -> Printf.sprintf "write `%s : Int`, for example" name
    | None -> "an annotation has to say, as in `x : Int` on a parameter"
  in
  Diagnostics.fail comparison.left.location
    ~hint:
      (if is_function then
         Printf.sprintf "how `%s` is called does not count; %s" owner
           what_to_write
       else what_to_write)
    (match rule_of comparison.op with
    | Ordering ->
        Printf.sprintf
          "`%s` compares two Ints or two Floats, but nothing in `%s` says \
           which these are"
          symbol owner
    | Equality | Fixed _ ->
        Printf.sprintf
          "`%s` needs to know the type of what it compares, but nothing in \
           `%s` says what these are"
          symbol owner)

(* Look again at the comparisons that are waiting, now that the declarations
   called [owners] have been checked. [env] is where those are declared. A
   comparison whose type has been found since is checked. One whose type is
   still unknown is an error if only [owners] could have settled it, and keeps
   waiting if the type belongs to a declaration further out. *)
let settle_comparisons env ~owners ~are_functions =
  let keeps_waiting (comparison : comparison) =
    match resolve comparison.compared with
    | Variable { contents = Unsolved level } when level <= env.level -> true
    | Variable { contents = Unsolved _ } ->
        let owner =
          match
            List.find_opt
              (fun name -> List.mem name owners)
              comparison.written_in
          with
          | Some owner -> owner
          | None -> List.hd owners
        in
        unsettled_comparison comparison ~owner ~is_function:are_functions
    | _ ->
        check_comparable env comparison.op comparison.left comparison.compared;
        false
  in
  env.waiting := List.rev (List.filter keeps_waiting (List.rev !(env.waiting)))

(* The type of [expr]. Anything not known yet is a variable that later uses
   solve.

   [expected] is the type its context asks for, where the context has one. It
   never decides whether a program is accepted: whoever passes [expected] still
   unifies it with the result, and words the mismatch. It is here for the
   messages, so that an [fn] with the wrong number of parameters, or one
   written where no function belongs, is reported as that. *)
let rec infer ?expected (env : env) (expr : Ast.expr) : Types.t =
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
      | Some (Value ty) ->
          (* Each use of a generic function gets its own copy of the type. *)
          Types.instantiate ~level:env.level ty
      | Some Unresolved ->
          (* Declarations are checked after the ones they mention, so this is
             unreachable unless that ordering is wrong. *)
          Diagnostics.fail expr.location
            (Printf.sprintf "the type of `%s` is not known at this point" name)
      | None ->
          Diagnostics.fail expr.location
            (Printf.sprintf "there is no value named `%s` in scope" name))
  | Unary (op, operand) ->
      let expected : Types.t =
        match op with Negate -> Int | NegateFloat -> Float | Not -> Bool
      in
      let actual = infer env operand in
      unify_at operand.location ~expected ~actual ~otherwise:(fun () ->
          Diagnostics.fail operand.location
            ?hint:
              (match (op, resolve actual) with
              | Negate, Float -> Some "use `-.` to negate a Float"
              | NegateFloat, Int ->
                  Some
                    (Printf.sprintf "use `-` to negate an Int, or %s"
                       (to_float_advice operand))
              | _ -> mismatch_hint env operand ~expected ~actual)
            (Printf.sprintf "`%s` needs %s, but this is %s"
               (Ast.unary_op_symbol op) (a expected) (a actual)));
      expected
  | Binary (op, left, right) -> infer_binary env op left right
  | Call (callee, arguments) -> infer_call env expr callee arguments
  | If (condition, then_branch, else_branch) ->
      let condition_type = infer env condition in
      unify_at condition.location ~expected:Bool ~actual:condition_type
        ~otherwise:(fun () ->
          Diagnostics.fail condition.location
            ?hint:
              (mismatch_hint env condition ~expected:Bool ~actual:condition_type)
            (Printf.sprintf
               "the condition of an `if` must be a Bool, but this is %s"
               (a condition_type)));
      let then_type = infer ?expected env then_branch in
      let else_type = infer ?expected env else_branch in
      unify_at else_branch.location ~expected:then_type ~actual:else_type
        ~otherwise:(fun () ->
          let a = describing [ then_type; else_type ] in
          Diagnostics.fail else_branch.location
            ?hint:
              (mismatch_hint env else_branch ~expected:then_type
                 ~actual:else_type)
            (Printf.sprintf
               "both branches of an `if` must have the same type, but the \
                `then` branch is %s and the `else` branch is %s"
               (a then_type) (a else_type)));
      then_type
  | Let (declarations, body) ->
      let env = List.fold_left check_local env declarations in
      infer ?expected env body
  | Lambda (params, body) -> infer_lambda ?expected env expr params body

and infer_lambda ?expected env (lambda : Ast.expr) (params : Ast.param list)
    (body : Ast.expr) : Types.t =
  let expected = Option.map resolve expected in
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
      (fun (env, types) (param : Ast.param) expected_param ->
        ensure_new env param.name;
        let ty, origin =
          match (param.annotation, expected_param, expected) with
          | Some annotation, _, _ ->
              let variable =
                type_variable_in_scope env
                  ~hint:
                    "only the signature of a `fun` introduces a type variable; \
                     write a type such as `Int`, or leave the annotation out"
              in
              (resolve_type ~variable annotation, Stated)
          | None, Some ty, _ -> (
              (* A type that the context states is as good as an annotation.
                 One that it leaves open is settled by how the parameter is
                 used. *)
              match resolve ty with
              | Variable { contents = Unsolved _ } -> (ty, Parameter)
              | _ -> (ty, Stated))
          | None, None, Some (Function _ as expected) ->
              let count = List.length params in
              Diagnostics.fail lambda.location
                (Printf.sprintf
                   "this function takes %d %s, but %s is expected here" count
                   (plural count "parameter") (a expected))
          | None, None, (None | Some (Variable { contents = Unsolved _ })) ->
              (Types.fresh ~level:env.level, Parameter)
          | None, None, Some expected ->
              Diagnostics.fail lambda.location
                (Printf.sprintf "this is a function, but %s is expected here"
                   (a expected))
        in
        (bind env param.name ty origin, ty :: types))
      (env, []) params expected_params
  in
  let result = infer ?expected:expected_result env body in
  Function (List.rev param_types, result)

and infer_binary env op (left : Ast.expr) (right : Ast.expr) : Types.t =
  let symbol = Ast.binary_op_symbol op in
  (* The left operand is checked before the right one is looked at. What the
     left one says about a name is then known on the right, and a mistake is
     reported where a reader first meets it. *)
  match rule_of op with
  | Fixed (expected, result) ->
      let check_operand (operand : Ast.expr) =
        let actual = infer env operand in
        unify_at operand.location ~expected ~actual ~otherwise:(fun () ->
            Diagnostics.fail operand.location
              ?hint:
                (first_hint
                   [
                     operand_hint op operand ~expected ~actual;
                     mismatch_hint env operand ~expected ~actual;
                   ])
              (Printf.sprintf "`%s` needs %s on each side, but this is %s"
                 symbol (a expected) (a actual)))
      in
      check_operand left;
      check_operand right;
      result
  | (Equality | Ordering) as rule ->
      let left_type = infer env left in
      check_comparable env op left left_type;
      let right_type = infer env right in
      if rule = Equality then check_comparable env op right right_type;
      unify_at right.location ~expected:left_type ~actual:right_type
        ~otherwise:(fun () ->
          let a = describing [ left_type; right_type ] in
          Diagnostics.fail right.location
            (Printf.sprintf
               "`%s` compares two values of the same type, but the left side \
                is %s and the right side is %s"
               symbol (a left_type) (a right_type)));
      (* If the left side was unknown until now, the right side is what says
         what is compared. *)
      check_comparable env op right left_type;
      (* The type may not be known yet: the operands can be parameters whose
         types a later part of this declaration settles. The comparison waits
         for the end of the declaration. *)
      (match resolve left_type with
      | Variable { contents = Unsolved _ } ->
          env.waiting :=
            { op; left; right; compared = left_type; written_in = env.inside }
            :: !(env.waiting)
      | _ -> ());
      Bool

and infer_call env (call : Ast.expr) (callee : Ast.expr) arguments : Types.t =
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
    | Some name when Option.is_none (lookup env name) ->
        Diagnostics.fail callee.location
          (Printf.sprintf "there is no function named `%s` in scope" name)
    | _ -> infer env callee
  in
  let params, result =
    match resolve callee_type with
    | Function (params, result) -> (params, result)
    | Variable { contents = Unsolved _ } -> (
        (* Nothing is known about the callee yet, so this call is what says
           that it is a function, and of how many parameters. *)
        let params =
          List.map (fun _ -> Types.fresh ~level:env.level) arguments
        in
        let result = Types.fresh ~level:env.level in
        match Types.unify callee_type (Function (params, result)) with
        | Ok () -> (params, result)
        | Error _ -> invalid_arg "Type_checker: fresh variables did not unify")
    | _ ->
        Diagnostics.fail callee.location
          ?hint:
            (first_hint
               [
                 Option.map
                   (fun name ->
                     Printf.sprintf
                       "`%s` is a type variable%s, so it can stand for any \
                        type, and nothing can be assumed about it"
                       name (of_owner env name))
                   (rigid_name callee_type);
                 settled_hint env callee;
               ])
          (Printf.sprintf "%s is %s, not a function, so it cannot be called"
             (match name with
             | Some name -> Printf.sprintf "`%s`" name
             | None -> "this")
             (a callee_type))
  in
  let expected = List.length params in
  let actual = List.length arguments in
  if expected <> actual then
    Diagnostics.fail call.location ?hint:(settled_hint env callee)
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
      unify_at argument.location ~expected:param ~actual:argument_type
        ~otherwise:(fun () ->
          let already_converted =
            match (resolve argument_type, resolve result) with
            | Int, Int | Float, Float -> converts
            | _ -> false
          in
          let a = describing [ param; argument_type ] in
          Diagnostics.fail argument.location
            ?hint:
              (if already_converted then
                 Some
                   (Printf.sprintf
                      "this is already %s, so there is nothing to convert"
                      (a result))
               else
                 first_hint
                   [
                     conversion_hint argument ~expected:param
                       ~actual:argument_type;
                     mismatch_hint env argument ~expected:param
                       ~actual:argument_type;
                     settled_hint env callee;
                     in_progress_hint env callee index param;
                   ])
            (Printf.sprintf "argument %d of %s must be %s, but this is %s"
               (index + 1) described (a param) (a argument_type))))
    (List.combine params arguments);
  result

(* Check the definition of a value and return its type. *)
and check_value env (name : string Ast.located) annotation (body : Ast.expr) :
    Types.t =
  match annotation with
  | None -> infer env body
  | Some annotation ->
      let variable =
        type_variable_in_scope env
          ~hint:
            "a value has one type, so its annotation cannot introduce a type \
             variable; only the signature of a `fun` can"
      in
      let expected = resolve_type ~variable annotation in
      let actual = infer ~expected env body in
      unify_at body.location ~expected ~actual ~otherwise:(fun () ->
          let a = describing [ expected; actual ] in
          Diagnostics.fail body.location
            ?hint:
              (first_hint
                 [
                   conversion_hint body ~expected ~actual;
                   mismatch_hint env body ~expected ~actual;
                 ])
            (Printf.sprintf "`%s` is annotated as %s, but its definition is %s"
               name.node (a expected) (a actual)));
      expected

(* Check [fun]s that can call each other, and bring them into [env] with the
   types they have for everyone else. A function is generic in whatever its
   definition leaves open, and it becomes so only here, once all the bodies
   have been checked: among themselves, functions that are not fully annotated
   have one type each. The names are already known to be new. *)
and check_functions env (declarations : Ast.decl list) : env =
  let level = env.level + 1 in
  let functions =
    List.filter_map
      (fun (decl : Ast.decl) ->
        match decl.node with
        | Function { name; params; return_type; body } ->
            let type_variables, stated_params, stated_result =
              signature env ~level name params return_type
            in
            (* A variable stands for whatever the signature leaves out. *)
            let or_unknown stated =
              match stated with Some ty -> ty | None -> Types.fresh ~level
            in
            let param_types = List.map or_unknown stated_params in
            let result = or_unknown stated_result in
            let own_type, own_origin =
              match declared_type env name params return_type with
              | Some declared -> (declared, Stated)
              | None ->
                  ( Function (param_types, result),
                    In_progress
                      (List.map
                         (fun (param : Ast.param) ->
                           Option.is_some param.annotation)
                         params) )
            in
            Some
              {
                name;
                params;
                returns_as_declared = Option.is_some return_type;
                body;
                type_variables;
                param_types;
                result;
                own_type;
                own_origin;
              }
        | Value _ -> None)
      declarations
  in
  let with_functions =
    List.fold_left
      (fun env (fn : unfinished) -> bind env fn.name fn.own_type fn.own_origin)
      env functions
  in
  List.iter
    (fun (fn : unfinished) ->
      let env =
        {
          with_functions with
          type_variables = fn.type_variables;
          level;
          inside = fn.name.node :: env.inside;
        }
      in
      let env =
        List.fold_left2
          (fun env (param : Ast.param) ty ->
            ensure_new env param.name;
            bind env param.name ty
              (if Option.is_none param.annotation then Parameter else Stated))
          env fn.params fn.param_types
      in
      let expected = fn.result in
      let actual = infer ~expected env fn.body in
      unify_at fn.body.location ~expected ~actual ~otherwise:(fun () ->
          let a = describing [ expected; actual ] in
          if fn.returns_as_declared then
            Diagnostics.fail fn.body.location
              ?hint:
                (first_hint
                   [
                     conversion_hint fn.body ~expected ~actual;
                     mismatch_hint env fn.body ~expected ~actual;
                   ])
              (Printf.sprintf
                 "`%s` is declared to return %s, but its body is %s"
                 fn.name.node (a expected) (a actual))
          else
            (* With no return type written, the only thing the body can
               disagree with is a use of the function inside its own
               definition, or in a function that it calls and that calls it
               back. *)
            Diagnostics.fail fn.body.location
              ~hint:
                (Printf.sprintf
                   "`%s` has no return type, so until its body is checked the \
                    type comes from how it is used; write `fun %s(…) : %s = \
                    …`, and the use that disagrees is reported instead"
                   fn.name.node fn.name.node
                   (Types.printer [ actual ] actual))
              (Printf.sprintf
                 "`%s` is used as if it returned %s, but its body is %s"
                 fn.name.node (a expected) (a actual))))
    functions;
  settle_comparisons env
    ~owners:(List.map (fun (fn : unfinished) -> fn.name.node) functions)
    ~are_functions:true;
  List.fold_left
    (fun env (fn : unfinished) ->
      Types.generalize ~level:env.level fn.own_type;
      bind env fn.name fn.own_type Stated)
    env functions

(* Check a declaration inside a [let] block and bring it into scope. *)
and check_local env (decl : Ast.decl) : env =
  match decl.node with
  | Value { name; annotation; body } ->
      ensure_new env name;
      let ty =
        check_value
          { env with inside = name.node :: env.inside }
          name annotation body
      in
      (* A value is never generic: what its definition leaves open is settled
         by the rest of the declaration it is in. *)
      let origin =
        if Option.is_none annotation && Types.unsolved ty <> [] then Open_value
        else Stated
      in
      bind env name ty origin
  | Function { name; _ } ->
      ensure_new env name;
      check_functions env [ decl ]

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
let rec references (top_level : entry Names.t) (expr : Ast.expr) found =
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
let initialization_order ~mentions (declarations : Ast.decl list) =
  let by_name =
    List.fold_left
      (fun map (decl : Ast.decl) ->
        Names.add (Ast.decl_name decl).node decl map)
      Names.empty declarations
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

(* The order in which to work out the types of the top-level declarations, as
   groups: each group comes after the groups it needs, and the declarations in
   one group need each other. [needs name] is the declarations whose types
   have to be known before the type of [name] can be.

   This is Tarjan's algorithm for strongly connected components, which hands
   out the components in exactly that order. Declarations are visited in
   source order, so the result does not depend on anything else. *)
let dependency_groups ~needs (declarations : Ast.decl list) =
  let name (decl : Ast.decl) = (Ast.decl_name decl).node in
  (* When each declaration was first reached, and the earliest declaration
     still on the stack that it can get back to. *)
  let reached = Hashtbl.create 16 in
  let earliest = Hashtbl.create 16 in
  let stack = ref [] in
  let groups = ref [] in
  let rec visit (decl : Ast.decl) =
    let number = Hashtbl.length reached in
    Hashtbl.replace reached (name decl) number;
    Hashtbl.replace earliest (name decl) number;
    stack := decl :: !stack;
    let gets_back_to number =
      if number < Hashtbl.find earliest (name decl) then
        Hashtbl.replace earliest (name decl) number
    in
    let needed = needs (name decl) in
    List.iter
      (fun (other : Ast.decl) ->
        if Name_set.mem (name other) needed then
          if not (Hashtbl.mem reached (name other)) then begin
            visit other;
            gets_back_to (Hashtbl.find earliest (name other))
          end
          else if List.memq other !stack then
            gets_back_to (Hashtbl.find reached (name other)))
      declarations;
    if Hashtbl.find earliest (name decl) = number then begin
      (* Nothing above [decl] on the stack reaches further back than [decl],
         so together they are one group. *)
      let rec pop members =
        match !stack with
        | [] -> members
        | top :: rest ->
            stack := rest;
            if top == decl then top :: members else pop (top :: members)
      in
      let members = pop [] in
      let in_source_order =
        List.filter (fun decl -> List.memq decl members) declarations
      in
      groups := in_source_order :: !groups
    end
  in
  List.iter
    (fun decl -> if not (Hashtbl.mem reached (name decl)) then visit decl)
    declarations;
  List.rev !groups

(* Fail if [ty], the type of [main], is a function type. *)
let main_is_a_value ~declared_with_fun (defined_at : Location.t) ty =
  match resolve ty with
  | Function _ ->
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
  | _ -> ()

(* Fail because the definition of the top-level value [name] leaves
   [variables] in its type, [ty]. A value is never generic, and nothing but
   its definition decides its type. *)
let unsettled_value (name : string Ast.located) ty variables =
  let show = Types.printer [ ty ] in
  let quoted = List.map (fun ty -> Printf.sprintf "`%s`" (show ty)) variables in
  let what =
    match List.rev quoted with
    | [] | [ _ ] -> String.concat "" quoted ^ " is"
    | last :: rest ->
        Printf.sprintf "%s and %s are" (String.concat ", " (List.rev rest)) last
  in
  let message =
    Printf.sprintf "`%s` is %s, but nothing says what %s" name.node
      (describing [ ty ] ty) what
  in
  let is_function = match resolve ty with Function _ -> true | _ -> false in
  (* An annotation that would do, with [Int] for everything left open. Nothing
     is checked after this, so the variables can be solved for the occasion. *)
  List.iter (fun variable -> ignore (Types.unify variable Int)) variables;
  let example = Types.printer [ ty ] ty in
  Diagnostics.fail name.location
    ~hint:
      (if is_function then
         Printf.sprintf
           "a value has one type: annotate it, as in `%s : %s = …`, or declare \
            it with `fun`, which can work for any type"
           name.node example
       else
         Printf.sprintf "a value has one type: annotate it, as in `%s : %s = …`"
           name.node example)
    message

(* Work out the types of one group of top-level declarations and bring them
   into scope. A group is one value, or [fun]s that call each other; a value
   that needs itself was rejected before this. *)
let check_group env (group : Ast.decl list) : env =
  match group with
  | [ { node = Value { name; annotation; body }; _ } ] ->
      let ty =
        check_value
          { env with level = env.level + 1; inside = [ name.node ] }
          name annotation body
      in
      settle_comparisons env ~owners:[ name.node ] ~are_functions:false;
      if name.node = "main" then
        main_is_a_value ~declared_with_fun:false name.location ty;
      (match Types.unsolved ty with
      | [] -> ()
      | variables -> unsettled_value name ty variables);
      bind env name ty Stated
  | functions ->
      if List.exists is_value functions then
        invalid_arg "Type_checker: a value in a group of declarations";
      check_functions env functions

(* Check every declaration of [program]. The result is the top-level scope,
   with the type of each declaration, and the top-level values in the order
   they are computed. *)
let check_declarations (program : Ast.program) =
  (* Bring every top-level name into scope first, so declarations can refer to
     each other in any order. Only a [fun] whose signature says everything has
     a type at this point. *)
  let empty =
    {
      names = Names.empty;
      type_variables = Names.empty;
      level = 0;
      inside = [];
      waiting = ref [];
    }
  in
  let top_level =
    List.fold_left
      (fun env (decl : Ast.decl) ->
        let name = Ast.decl_name decl in
        ensure_new env name;
        let binding =
          match decl.node with
          | Value _ -> Unresolved
          | Function { name; params; return_type; _ } -> (
              match declared_type env name params return_type with
              | Some ty -> Value ty
              | None -> Unresolved)
        in
        {
          env with
          names =
            Names.add name.node
              { binding; defined_at = name.location; origin = Stated }
              env.names;
        })
      empty program.declarations
  in
  let mentions =
    List.fold_left
      (fun map (decl : Ast.decl) ->
        Names.add (Ast.decl_name decl).node
          (references top_level.names (decl_body decl) Name_set.empty)
          map)
      Names.empty program.declarations
  in
  (* This also rejects a value that is defined in terms of itself, so from
     here on a declaration that needs itself is a [fun]. *)
  let values = initialization_order ~mentions program.declarations in
  (* The type of a declaration depends on the types of the declarations it
     mentions, except for the ones that are known already. *)
  let needs name =
    Name_set.filter
      (fun mentioned ->
        match (Names.find mentioned top_level.names).binding with
        | Unresolved -> true
        | Value _ -> false)
      (Names.find name mentions)
  in
  let groups = dependency_groups ~needs program.declarations in
  (List.fold_left check_group top_level groups, values)

(* What the rest of the compiler sees. *)

type ty = Int | Float | Bool | Function of ty list * ty | Variable of string

type checked = {
  functions : Ast.decl list;
  values : Ast.decl list;
  types : (string * ty) list;
  main_type : ty;
}

let rec string_of_ty (ty : ty) =
  match ty with
  | Int -> "Int"
  | Float -> "Float"
  | Bool -> "Bool"
  | Variable name -> name
  | Function (params, result) ->
      Printf.sprintf "(%s) -> %s"
        (String.concat ", " (List.map string_of_ty params))
        (string_of_ty result)

(* A type as inference left it, written out. Its variables get the names that
   messages would show. *)
let export (ty : Types.t) : ty =
  let show = Types.printer [ ty ] in
  let rec convert (part : Types.t) : ty =
    match Types.resolve part with
    | Types.Int -> Int
    | Types.Float -> Float
    | Types.Bool -> Bool
    | Types.Function (params, result) ->
        Function (List.map convert params, convert result)
    | Types.Variable _ as variable -> Variable (show variable)
  in
  convert ty

let check_program (program : Ast.program) : checked =
  let env, values = check_declarations program in
  let functions =
    List.filter (fun decl -> not (is_value decl)) program.declarations
  in
  let type_of (name : string) =
    match Names.find_opt name env.names with
    | Some { binding = Value ty; defined_at; _ } -> Some (ty, defined_at)
    | Some { binding = Unresolved; _ } | None -> None
  in
  let main_type =
    match type_of "main" with
    | Some (ty, defined_at) ->
        main_is_a_value
          ~declared_with_fun:
            (List.exists
               (fun decl -> (Ast.decl_name decl).node = "main")
               functions)
          defined_at ty;
        export ty
    | None ->
        Diagnostics.fail program.eof
          ~hint:"add an entry point, for example `main : Int = 42`"
          "this file has no `main`"
  in
  let types =
    List.filter_map
      (fun decl ->
        let name = (Ast.decl_name decl).node in
        Option.map (fun (ty, _) -> (name, export ty)) (type_of name))
      program.declarations
  in
  { functions; values; types; main_type }

let check program = Diagnostics.catch (fun () -> check_program program)

let signatures (checked : checked) =
  let declarations = checked.functions @ checked.values in
  List.map
    (fun (name, ty) ->
      let decl =
        List.find_opt
          (fun decl -> (Ast.decl_name decl).node = name)
          declarations
      in
      match (decl, ty) with
      | Some { node = Function { params; _ }; _ }, Function (param_types, result)
        when List.compare_lengths params param_types = 0 ->
          Printf.sprintf "fun %s(%s) : %s" name
            (String.concat ", "
               (List.map2
                  (fun (param : Ast.param) ty ->
                    Printf.sprintf "%s : %s" param.name.node (string_of_ty ty))
                  params param_types))
            (string_of_ty result)
      | _ -> Printf.sprintf "%s : %s" name (string_of_ty ty))
    checked.types
