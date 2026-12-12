open Common
open Frontend
open Types
module Names = Map.Make (String)
module Name_set = Set.Make (String)

type builtin =
  | To_float
  | Round
  | Floor
  | Ceiling
  | Truncate
  | Int_to_string
  | Float_to_string

let builtins =
  [
    ("to_float", To_float);
    ("round", Round);
    ("floor", Floor);
    ("ceiling", Ceiling);
    ("truncate", Truncate);
    ("int_to_string", Int_to_string);
    ("float_to_string", Float_to_string);
  ]

let builtin name = List.assoc_opt name builtins

let builtin_type builtin : Types.t =
  match builtin with
  | To_float -> Function ([ Int ], Float)
  | Round | Floor | Ceiling | Truncate -> Function ([ Float ], Int)
  | Int_to_string -> Function ([ Int ], String)
  | Float_to_string -> Function ([ Float ], String)

(* The types that no declaration could describe. Every other type, [Bool]
   and [List] included, is a list of constructors. *)
let primitive_types : (string * Types.t) list =
  [ ("Int", Int); ("Float", Float); ("String", String) ]

(* Why two values of a declared type cannot be tested for being equal: one of
   its constructors carries a function, or a value of another type of which
   the same is true. *)
type holds_function = { constructor : string; inside : string option }

(* A type that a [type] declaration introduces. [Bool] and [List] are declared
   before the file starts. *)
type declared = {
  parameters : string list;
  constructors : string list;  (** In the order the declaration lists them. *)
  defined_at : Location.t option;  (** [None] for a built-in type. *)
  holds_function : holds_function option;
}

type constructor = {
  of_type : string;
  arity : int;  (** How many arguments it takes. *)
  scheme : Types.t;
      (** [Function (arguments, result)], also for a constructor that takes no
          arguments. The parameters of the type are quantified variables in it,
          so every use and every pattern gets its own copy. *)
  declared_at : Location.t option;  (** [None] for [True] and [False]. *)
}

(* A list is a value of a type with two constructors, as if a program could
   write [type List(a) = [] | a :: List(a)]. Neither has a name that a program
   can spell as a constructor, so everything that goes by the constructors of
   a type, the coverage check first of all, works for lists as it is. *)
let builtin_declarations =
  Names.empty
  |> Names.add "Bool"
       {
         parameters = [];
         constructors = [ "True"; "False" ];
         defined_at = None;
         holds_function = None;
       }
  |> Names.add "List"
       {
         parameters = [ "a" ];
         constructors = [ Coverage.empty_list; Coverage.cons ];
         defined_at = None;
         holds_function = None;
       }

let builtin_constructors =
  let element = Types.quantified "a" in
  let list = Types.list element in
  List.fold_left
    (fun constructors name ->
      Names.add name
        {
          of_type = "Bool";
          arity = 0;
          scheme = Function ([], Types.bool);
          declared_at = None;
        }
        constructors)
    Names.empty [ "True"; "False" ]
  |> Names.add Coverage.empty_list
       {
         of_type = "List";
         arity = 0;
         scheme = Function ([], list);
         declared_at = None;
       }
  |> Names.add Coverage.cons
       {
         of_type = "List";
         arity = 2;
         scheme = Function ([ element; list ], list);
         declared_at = None;
       }

(* Whether [ty] is known to be a list, of whatever. *)
let is_a_list ty =
  match resolve ty with Named ("List", [ _ ]) -> true | _ -> false

(* Whether nothing is known about [ty] yet. *)
let is_unknown ty =
  match resolve ty with
  | Variable { contents = Unsolved _ } -> true
  | _ -> false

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
type type_variable = {
  variable : Types.t;
  owner : string;
  owner_has_where : bool;
      (** Whether that signature has a [where] clause, which decides how a hint
          says to add a constraint. *)
}

(* What asks something of a type that was not known when it was checked. *)
type asker =
  | Comparison of {
      op : Ast.binary_op;
      left : Ast.expr;
      right : Ast.expr;
      compared : Types.t;  (** The type of both operands. *)
    }
  | Use of {
      name : string Ast.located;
          (** A [fun] whose type has constraints, where it is mentioned. *)
      used_as : Types.t;  (** The type it has for this mention. *)
      asked : (Types.t * Types.need) list;
          (** The type that stands in for each of its constrained type variables
              here, with the constraint. *)
    }

(* An {!asker} that is waiting for the end of the declaration it is in. *)
type waiting = {
  asker : asker;
  written_in : string list;  (** The declarations around it, innermost first. *)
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
  types : declared Names.t;  (** The declared types of the file, by name. *)
  constructors : constructor Names.t;
      (** Every constructor of the file, by name. A constructor belongs to one
          type. *)
  names : entry Names.t;
      (** Everything in scope, by name. Shadowing is not allowed, so one flat
          map is enough. *)
  type_variables : type_variable Names.t;
      (** The type variables of the [fun]s around this point. *)
  level : int;
      (** How deep in declarations that can be generic; see {!Types}. *)
  inside : string list;  (** The declarations around, innermost first. *)
  waiting : waiting list ref;
      (** What is waiting for a type to be known, most recent first. *)
  equalities : (Location.t * Types.t) list ref;
      (** Every [==] and [/=] of the file, with the type of what it compares.
          The backend compares values of a declared type differently. *)
}

(* What to call a type that is not known, except for what it has to be able
   to do. *)
let in_words ty =
  match resolve ty with
  | Variable { contents = Unsolved (_, Some Comparable) } ->
      Some "an Int or a Float"
  | Variable { contents = Unsolved (_, Some Eq) } ->
      Some "a value that `==` can compare"
  | _ -> None

(* A printer for a message that mentions all of [types]: a type variable keeps
   one name throughout the message. A type that the message puts in words
   uses up no name. *)
let printer_for types =
  Types.printer (List.filter (fun ty -> Option.is_none (in_words ty)) types)

(* A type with its article, for messages: "an Int", "a Float". [show] writes
   the type itself. *)
let with_article show ty =
  match (resolve ty, in_words ty) with
  | _, Some words -> words
  | Int, None -> "an Int"
  | Float, None -> "a Float"
  | String, None -> "a String"
  | Named _, None ->
      let text = show ty in
      let is_vowel c = String.contains "AEIOUaeiou" c in
      (* "an Option", but "a Unit" and "a User": that U sounds like "you". *)
      let sounds_like_you =
        String.length text >= 3
        && text.[0] = 'U'
        && (not (is_vowel text.[1]))
        && is_vowel text.[2]
      in
      Printf.sprintf "%s %s"
        (if is_vowel text.[0] && not sounds_like_you then "an" else "a")
        text
  | Function _, None -> Printf.sprintf "a function of type `%s`" (show ty)
  | Variable _, None -> Printf.sprintf "a value of type `%s`" (show ty)

(* The same, for a message that mentions all of [types]. *)
let describing types = with_article (printer_for types)
let a ty = describing [ ty ] ty
let plural count noun = if count = 1 then noun else noun ^ "s"

(* A constraint as a [where] clause names it. *)
let constraint_name (need : Types.need) =
  match need with Eq -> "Eq" | Comparable -> "Comparable"

(* Whether [ty] is the variable [variable], and not a type that it stands
   for. *)
let is_variable variable ty =
  match (variable, ty) with
  | Variable one, Variable other -> one == other
  | _ -> false

(* Names in a sentence: "`a`", "`a` and `b`", "`a`, `b` and `c`". *)
let listed names =
  let quoted = List.map (Printf.sprintf "`%s`") names in
  match List.rev quoted with
  | [] | [ _ ] -> String.concat "" quoted
  | last :: rest ->
      Printf.sprintf "%s and %s" (String.concat ", " (List.rev rest)) last

(* "the constructors of `Shape` are `Circle` and `Rectangle`" *)
let its_constructors env type_name =
  let names = (Names.find type_name env.types).constructors in
  Printf.sprintf "the %s of `%s` %s %s"
    (plural (List.length names) "constructor")
    type_name
    (if List.length names = 1 then "is" else "are")
    (listed names)

(* The first hint there is. More specific hints go first. *)
let first_hint hints = List.find_map Fun.id hints

(* The type an annotation spells. [variable] says what a type variable means
   where the annotation is written, and [in_a_type] is whether that is in a
   [type] declaration, where a type variable is a parameter of the type. *)
let rec resolve_type ?(in_a_type = false) ~(types : declared Names.t) ~owner_of
    ~variable (annotation : Ast.type_expr) : Types.t =
  let resolve_type = resolve_type ~in_a_type ~types ~owner_of ~variable in
  let is_a_type name =
    List.mem_assoc name primitive_types || Names.mem name types
  in
  match annotation.node with
  | TypeName (name, arguments) ->
      let takes =
        match Names.find_opt name types with
        | Some declared -> List.length declared.parameters
        | None when List.mem_assoc name primitive_types -> 0
        | None ->
            Diagnostics.fail annotation.location
              ~hint:
                (match owner_of name with
                | Some owner ->
                    Printf.sprintf
                      "`%s` is a constructor, not a type; the type it belongs \
                       to is `%s`"
                      name owner
                | None -> (
                    match name with
                    | "Char" | "Character" | "Rune" ->
                        "there is no type for a single character; one \
                         character is a String, such as `\"a\"`"
                    | "Str" | "Text" -> "the type of a string is `String`"
                    | "Array" | "Vec" | "Vector" | "Seq" | "Sequence" ->
                        "the type of a list is `List`, as in `List(Int)`"
                    | _ ->
                        "the built-in types are `Int`, `Float`, `Bool`, \
                         `String` and `List`; any other type is declared with \
                         `type`"))
              (Printf.sprintf "there is no type named `%s`" name)
      in
      let given = List.length arguments in
      if takes = 0 && given > 0 then
        Diagnostics.fail annotation.location
          ~hint:(Printf.sprintf "write `%s` on its own" name)
          (Printf.sprintf "`%s` takes no type arguments, but this gives it %d"
             name given);
      if given = 0 && takes > 0 then
        Diagnostics.fail annotation.location
          ~hint:
            (Printf.sprintf
               "say what it holds, as in `%s(%s)`; %s, as in `%s(%s)`" name
               (String.concat ", " (List.init takes (fun _ -> "Int")))
               (if in_a_type then "a parameter of the type will do as well"
                else "in the signature of a `fun` a type variable will do")
               name
               (String.concat ", "
                  (List.init takes (fun index ->
                       String.make 1 (Char.chr (Char.code 'a' + (index mod 26)))))))
          (Printf.sprintf "`%s` takes %d type %s, but none is given here" name
             takes (plural takes "argument"));
      if given <> takes then
        Diagnostics.fail annotation.location
          (Printf.sprintf "`%s` takes %d type %s, but this gives it %d" name
             takes (plural takes "argument") given);
      let arguments = List.map resolve_type arguments in
      Option.value
        (List.assoc_opt name primitive_types)
        ~default:(Named (name, arguments))
  | TypeVariable name when is_a_type (String.capitalize_ascii name) ->
      (* A lowercase name is a type variable, so [int] would quietly make a
         function generic. *)
      Diagnostics.fail annotation.location
        ~hint:
          (Printf.sprintf "type names start with an uppercase letter, like `%s`"
             (String.capitalize_ascii name))
        (Printf.sprintf "expected a type, but found the name `%s`" name)
  | TypeVariable name -> variable (Ast.mk annotation.location name)
  | TypeFunction (params, result) ->
      let params = List.map resolve_type params in
      Function (params, resolve_type result)

(* The type that [annotation] spells where [env] is in scope. *)
let annotated_type env ~variable annotation =
  resolve_type ~types:env.types
    ~owner_of:(fun name ->
      Option.map
        (fun constructor -> constructor.of_type)
        (Names.find_opt name env.constructors))
    ~variable annotation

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

(* How to state, in the signature that introduced the type variable [name],
   that it has [need]. *)
let where_advice env name need =
  let stated = Printf.sprintf "%s : %s" name (constraint_name need) in
  match Names.find_opt name env.type_variables with
  | Some { owner; owner_has_where = true; _ } ->
      Printf.sprintf "add `%s` to the `where` clause of `%s`" stated owner
  | Some { owner; _ } ->
      Printf.sprintf "add `where %s` to the signature of `%s`" stated owner
  | None ->
      Printf.sprintf "state `%s` in the `where` clause of its signature" stated

(* The constraint that [name] spells. *)
let resolve_constraint env (name : string Ast.located) : Types.need =
  match name.node with
  | "Eq" -> Eq
  | "Comparable" -> Comparable
  | other ->
      Diagnostics.fail name.location
        ~hint:
          (match other with
          | "Ord" | "PartialOrd" | "Ordered" | "Orderable" ->
              "the constraint for a type whose values have an order is \
               `Comparable`"
          | "Equal" | "PartialEq" | "Equatable" | "Eql" ->
              "the constraint for a type whose values can be tested for being \
               equal is `Eq`"
          | _
            when List.mem_assoc other primitive_types
                 || Names.mem other env.types ->
              Printf.sprintf
                "`%s` is a type, not a constraint; the constraints are `Eq` \
                 and `Comparable`"
                other
          | _ ->
              "the constraints are `Eq`, for a type whose values can be tested \
               for being equal, and `Comparable`, for a type whose values have \
               an order")
        (Printf.sprintf "there is no constraint named `%s`" other)

(* What the signature of the [fun] called [name] states: the type of each
   parameter and of the result, where it is written, and the type variables in
   scope in the body. A type variable that is not in scope yet is introduced
   here, as a variable that stands for any type while the body is checked, or
   for any type that meets the constraint the [where] clause states for it. *)
let signature env ~level (name : string Ast.located) (params : Ast.param list)
    return_type (constraints : Ast.constraint_decl list) =
  let scope = ref env.type_variables in
  let variable (written : string Ast.located) =
    match Names.find_opt written.node !scope with
    | Some { variable; _ } -> variable
    | None ->
        let variable = Types.rigid ~level written.node in
        scope :=
          Names.add written.node
            { variable; owner = name.node; owner_has_where = constraints <> [] }
            !scope;
        variable
  in
  let stated annotation =
    Option.map (annotated_type env ~variable) annotation
  in
  let params =
    List.map (fun (param : Ast.param) -> stated param.annotation) params
  in
  let result = stated return_type in
  ignore
    (List.fold_left
       (fun earlier (constraint_ : Ast.constraint_decl) ->
         let written = constraint_.variable in
         let variable =
           match Names.find_opt written.node !scope with
           | Some { variable; owner; _ } when owner = name.node -> variable
           | Some { owner; _ } ->
               (* It is a promise that the enclosing function made to its own
                  callers, and nothing here can add to it. *)
               Diagnostics.fail written.location
                 ~hint:
                   (Printf.sprintf
                      "a constraint is stated where its type variable is \
                       introduced: %s"
                      (where_advice env written.node
                         (resolve_constraint env constraint_.constraint_name)))
                 (Printf.sprintf
                    "`%s` is a type variable of `%s`, so `%s` cannot state a \
                     constraint for it"
                    written.node owner name.node)
           | None ->
               Diagnostics.fail written.location
                 ~hint:
                   (Printf.sprintf
                      "a constraint is about a type variable that a parameter \
                       or the return type of `%s` mentions"
                      name.node)
                 (Printf.sprintf
                    "there is no type variable named `%s` in the signature of \
                     `%s`"
                    written.node name.node)
         in
         let need = resolve_constraint env constraint_.constraint_name in
         (match List.assoc_opt written.node earlier with
         | Some stated ->
             Diagnostics.fail written.location
               ~hint:
                 (if stated = need then
                    Printf.sprintf "`%s : %s` is stated twice" written.node
                      (constraint_name need)
                  else
                    Printf.sprintf
                      "a type variable takes one constraint, and `Comparable` \
                       includes `Eq`; keep `%s : Comparable`"
                      written.node)
               (Printf.sprintf "`%s` already has a constraint" written.node)
         | None -> ());
         Types.add_need variable need;
         (written.node, need) :: earlier)
       [] constraints);
  (!scope, params, result)

(* The type of a [fun] whose signature leaves nothing out. That is its type
   for everyone, whatever its body turns out to be, so it is known before
   anything is checked and the function can be used at more than one type even
   inside its own definition. *)
let declared_type env (name : string Ast.located) params return_type constraints
    =
  let _, params, result =
    signature env ~level:(env.level + 1) name params return_type constraints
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

(* Fail if [name] is already in scope. A name in a pattern gets a hint of its
   own: in some languages it would compare with the value in scope. *)
let ensure_new ?(in_pattern = false) (env : env) (name : string Ast.located) =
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
          (if in_pattern then
             Printf.sprintf
               "`%s` is also defined on line %d, and a name in a pattern \
                always introduces a new value; to test for being equal to \
                `%s`, match another name and compare the two in the branch"
               name.node existing.defined_at.position.line name.node
           else
             Printf.sprintf
               "`%s` is also defined on line %d, and a name cannot be \
                redefined while another definition of it is in scope"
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
  | In_front
      (** An element on the left and a list of such elements on the right; the
          result is a list of the same type. *)
  | Appended  (** Two lists of one type; the result is another. *)

let rule_of (op : Ast.binary_op) =
  match op with
  | Add | Sub | Mul | Div | Mod | Pow -> Fixed (Int, Int)
  | AddFloat | SubFloat | MulFloat | DivFloat | PowFloat -> Fixed (Float, Float)
  | And | Or | Xor -> Fixed (Types.bool, Types.bool)
  | Concat -> Fixed (String, String)
  | Eq | NotEq -> Equality
  | Lt | LtEq | Gt | GtEq -> Ordering
  | Cons -> In_front
  | Append -> Appended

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
  | String, Int -> Some "convert this Int with `int_to_string(…)`"
  | String, Float -> Some "convert this Float with `float_to_string(…)`"
  | _ -> None

(* What `<>` is for, and what to write where it was meant the way SQL and
   OCaml mean it. *)
let differ_hint =
  "`<>` joins two Strings; to test that two values differ, write `/=`"

(* What to say about [operand] of [op], which is not of the type that [op]
   works on. [beside] is the type of the other operand when [operand] is the
   left one, the first to be checked, and the type can be found. *)
let operand_hint (op : Ast.binary_op) (operand : Ast.expr) ~beside ~expected
    ~actual =
  let symbol = Ast.binary_op_symbol op in
  let works_on = if op = AddFloat then "Floats" else "Ints" in
  match (resolve expected, resolve actual, counterpart op) with
  | (Int | Float), String, _ when op = Add || op = AddFloat || op = Pow ->
      (* [+], as most languages join strings, and [^], as OCaml does. *)
      Some
        (Printf.sprintf "`%s` works on %s; use `<>` to join Strings" symbol
           works_on)
  | (Int | Float), Named ("List", _), _ when op = Add || op = AddFloat ->
      (* [+], as Python appends lists. *)
      Some
        (Printf.sprintf "`%s` works on %s; use `++` to append lists" symbol
           works_on)
  | String, Named ("List", _), _ ->
      Some "`<>` joins Strings; use `++` to append lists"
  | String, other, _ -> (
      match Option.map resolve beside with
      | Some String | None -> conversion_hint operand ~expected ~actual:other
      | Some _ ->
          (* [a <> b], as SQL and OCaml write "not equal": neither side is a
             String, so nothing was meant to be joined. *)
          Some differ_hint)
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
  | Variable { contents = Rigid (name, _, _) } -> Some name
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
    | None, (Int | Float | Named _) ->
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
          | Variable { contents = Unsolved (_, None) } -> None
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

(* What to say when [expr] does not fit because it is a constructor that was
   not given its arguments. Where a function is wanted, the constructor is
   meant as one, and it is its type that does not fit. *)
let unapplied_hint (expr : Ast.expr) ~expected ~actual =
  match (expr.node, resolve actual, resolve expected) with
  | Constructor _, _, (Function _ | Variable { contents = Rigid _ }) -> None
  | Constructor name, Function (arguments, _), _ ->
      let count = List.length arguments in
      Some
        (Printf.sprintf
           "`%s` is a constructor that takes %d %s, so on its own it is a \
            function; write `%s(…)` to build a value"
           name count (plural count "argument") name)
  | _ -> None

(* What to say when [expr] does not fit because it joins two Strings where a
   Bool is wanted: [a <> b] as "not equal". *)
let joined_hint (expr : Ast.expr) ~expected ~actual =
  match (expr.node, resolve expected, resolve actual) with
  | Binary (Concat, _, _), Named ("Bool", []), String -> Some differ_hint
  | _ -> None

(* The hint for a mismatch at [expr] that nothing more specific explains.
   [unmet] is what {!unify_at} has to say when the two types differ only
   because of a constraint. *)
let mismatch_hint env (expr : Ast.expr) unmet ~expected ~actual =
  first_hint
    [
      unapplied_hint expr ~expected ~actual;
      joined_hint expr ~expected ~actual;
      unmet;
      type_variable_hint env ~expected ~actual;
      settled_hint env expr;
    ]

(* Fail because the types at [at] could only be the same if [variable] stood
   for [ty], which contains it. *)
let infinite_type (at : Location.t) variable ty =
  let show = Types.printer [ variable; ty ] in
  let rec has_function ty =
    match resolve ty with
    | Function _ -> true
    | Named (_, arguments) -> List.exists has_function arguments
    | Int | Float | String | Variable _ -> false
  in
  Diagnostics.fail at
    ~hint:
      (if has_function ty then
         "no type contains itself; this usually comes from a function that is \
          passed to itself or returned from itself, so look for a call that is \
          missing its arguments"
       else
         "no type contains itself; this usually comes from using a whole value \
          where a part of it is meant, or a part where the whole is")
    (Printf.sprintf
       "this would need a type that contains itself: `%s` would have to be `%s`"
       (show variable) (show ty))

let same_question = "two functions cannot be tested for being the same"

(* Why the declared type [name] has no [==]: what [holds] says, in words. *)
let holder_reason name { constructor; inside } =
  match inside with
  | None ->
      Printf.sprintf "the constructor `%s` of `%s` carries a function, and %s"
        constructor name same_question
  | Some other ->
      Printf.sprintf
        "the constructor `%s` of `%s` carries a value of `%s`, which holds a \
         function, and %s"
        constructor name other same_question

(* Why a type variable whose signature says [Eq] cannot be put in order. *)
let only_eq_reason name =
  Printf.sprintf
    "`%s : Eq` says that values of type `%s` can be tested for being equal, \
     not that they have an order; write `%s : Comparable`, which says both"
    name name name

(* Why a type variable whose signature states no constraint cannot be
   compared, and what to add to the signature. *)
let unconstrained_reason env name (need : Types.need) =
  match need with
  | Eq ->
      Printf.sprintf
        "`%s` is a type variable%s, so it can stand for any type, even a \
         function; to leave functions out, %s"
        name (of_owner env name)
        (where_advice env name need)
  | Comparable ->
      Printf.sprintf
        "`%s` is a type variable%s, so it can stand for any type; %s, or write \
         `Int` or `Float` instead of `%s`"
        name (of_owner env name)
        (where_advice env name need)
        name

(* What to say when [expected] and [actual] differ only because of a
   constraint: the variable [needed_by] has [need], and it would have to stand
   for a type in which [lacking] does not meet it. The message at hand shows
   both types. This is the reason, where they do not give it away. *)
let unmet_hint env ~expected ~actual (need : Types.need) ~needed_by ~lacking =
  let reason =
    match (need, resolve lacking) with
    | _, Variable { contents = Rigid (name, _, Some _) } ->
        (* The signature says [Eq], and it takes [Comparable]. *)
        Some (only_eq_reason name)
    | _, Variable { contents = Rigid (name, _, None) } ->
        Some (unconstrained_reason env name need)
    | Eq, Named (name, _) ->
        Option.map (holder_reason name)
          (Names.find name env.types).holds_function
    | Eq, _ -> Some same_question
    | Comparable, _ -> None
  in
  (* Whether the variable is all there is on its side. The message then
     describes it by what it has to be, and otherwise shows it by name. *)
  let whole =
    is_variable needed_by (resolve expected)
    || is_variable needed_by (resolve actual)
  in
  if whole then reason
  else
    let has_to_be =
      Printf.sprintf "`%s` has to be `%s`"
        (printer_for [ expected; actual ] needed_by)
        (constraint_name need)
    in
    Some
      (match reason with
      | Some reason -> Printf.sprintf "%s, but %s" has_to_be reason
      | None -> has_to_be ^ ", and only `Int` and `Float` are")

(* Whether two values of the declared type [name] can be tested for being
   equal, provided the types it is applied to can. *)
let has_equality env name =
  Option.is_none (Names.find name env.types).holds_function

(* Make [actual] the same type as [expected], solving what is still unknown in
   either. [otherwise] reports a mismatch, which every place words in its own
   way. It is given a hint when the types differ only because of a constraint,
   and nothing otherwise. [at] is the expression whose type is [actual]. *)
let unify_at env (at : Location.t) ~expected ~actual ~otherwise =
  match Types.unify ~has_equality:(has_equality env) expected actual with
  | Ok () -> ()
  | Error Mismatch -> otherwise None
  | Error (Infinite (variable, ty)) -> infinite_type at variable ty
  | Error (Unmet { need; needed_by; lacking }) ->
      otherwise (unmet_hint env ~expected ~actual need ~needed_by ~lacking)

(* What stands in the way of testing two values of a type for being equal. *)
type obstacle =
  | A_function  (** A function type somewhere in the type. *)
  | A_holder of string * holds_function
      (** A declared type, given by name, that carries a function. *)
  | A_type_variable of string
      (** A type variable from a signature that states no constraint for it, so
          that it can stand for a function. *)

(* The first thing in [ty] that rules out [==], if anything does. What is
   still unknown is not an obstacle yet. *)
let rec obstacle env ty =
  match resolve ty with
  | Int | Float | String -> None
  | Function _ -> Some A_function
  | Named (name, arguments) -> (
      match (Names.find name env.types).holds_function with
      | Some holds -> Some (A_holder (name, holds))
      | None -> List.find_map (obstacle env) arguments)
  | Variable { contents = Rigid (name, _, None) } -> Some (A_type_variable name)
  | Variable _ -> None

(* Fail if [ty], the type of [operand], is known and is one that the
   comparison [op] cannot work on. *)
let check_comparable env (op : Ast.binary_op) (operand : Ast.expr) ty =
  let symbol = Ast.binary_op_symbol op in
  match (rule_of op, resolve ty, obstacle env ty) with
  | Ordering, ((Named _ | Function _ | String) as known), _ ->
      Diagnostics.fail operand.location
        ?hint:
          (match known with
          | String ->
              Some
                "only Ints and Floats have an order; two Strings can be tested \
                 for being equal, with `==`, but not for which comes first"
          | Named ("List", _) ->
              Some
                "only Ints and Floats have an order; to order two lists, take \
                 them apart with `match` and compare the numbers inside"
          | Named (name, _) when name <> "Bool" ->
              Some
                (Printf.sprintf
                   "only Ints and Floats have an order; to order two values of \
                    `%s`, take them apart with `match` and compare the numbers \
                    inside"
                   name)
          | _ -> None)
        (Printf.sprintf "`%s` compares numbers, but this is %s" symbol (a ty))
  | Equality, Function _, _ ->
      (* Whether two functions are the same has no answer that every backend
         would agree on, so the question cannot be asked. *)
      Diagnostics.fail operand.location
        ~hint:
          "two functions cannot be tested for being the same; to compare what \
           a function returns, call it first"
        (Printf.sprintf "`%s` cannot compare functions, but this is %s" symbol
           (a ty))
  | Equality, _, Some A_function ->
      Diagnostics.fail operand.location
        ~hint:(same_question ^ ", so neither can two values that hold one")
        (Printf.sprintf
           "`%s` cannot compare functions, but this is %s, which holds one"
           symbol (a ty))
  | Equality, _, Some (A_holder (name, holds)) ->
      Diagnostics.fail operand.location ~hint:(holder_reason name holds)
        (Printf.sprintf
           "`%s` cannot compare functions, but this is %s, which holds one"
           symbol (a ty))
  | Ordering, Variable { contents = Rigid (name, _, stated) }, _
    when not (Types.covers stated Comparable) ->
      (* A type variable is a promise to the callers, and what the type can do
         is part of the promise: the signature has to state it. *)
      Diagnostics.fail operand.location
        ~hint:
          (match stated with
          | Some _ -> only_eq_reason name
          | None -> unconstrained_reason env name Comparable)
        (Printf.sprintf "`%s` compares two Ints or two Floats, but this is %s"
           symbol (a ty))
  | Equality, known, Some (A_type_variable name) ->
      Diagnostics.fail operand.location
        ~hint:(unconstrained_reason env name Eq)
        (match known with
        | Variable _ ->
            Printf.sprintf
              "`%s` cannot compare functions, but this is %s, which can stand \
               for one"
              symbol (a ty)
        | _ ->
            Printf.sprintf
              "`%s` cannot compare functions, but this is %s, and `%s` can \
               stand for one"
              symbol (a ty) name)
  | _ -> ()

(* [ty] with [Int] for everything it leaves open, as it is written in source:
   an annotation that would do. The variables are solved for the occasion, so
   this is for a message after which nothing is checked. *)
let with_ints ty =
  List.iter
    (fun variable ->
      ignore (Types.unify ~has_equality:(fun _ -> true) variable Int))
    (Types.unsolved ty);
  Types.printer [ ty ] ty

(* Fail because nothing in the declaration called [owner] says what the type
   variables [unknown] are, each of which [waiting] asks something of. A
   function's type comes from its definition alone, so its callers cannot be
   what settles them. *)
let unsettled (waiting : waiting) unknown ~owner ~is_function =
  let hint what_to_write =
    if is_function then
      Printf.sprintf "how `%s` is called does not count; %s" owner what_to_write
    else what_to_write
  in
  match waiting.asker with
  | Comparison { op; left; right; compared } ->
      let symbol = Ast.binary_op_symbol op in
      let operand_name =
        List.find_map
          (fun (operand : Ast.expr) ->
            match operand.node with Var name -> Some name | _ -> None)
          [ left; right ]
      in
      (* Part of the type can be known, as in [None == None], which compares
         two [Option(a)]s without saying what [a] is. *)
      let partly_known =
        match resolve compared with Variable _ -> false | _ -> true
      in
      let show = Types.printer [ compared ] in
      let message =
        match rule_of op with
        | Ordering ->
            Printf.sprintf
              "`%s` compares two Ints or two Floats, but nothing in `%s` says \
               which these are"
              symbol owner
        | (Equality | Fixed _ | In_front | Appended) when partly_known ->
            let unknown =
              List.map (fun (variable, _) -> show variable) unknown
            in
            Printf.sprintf
              "`%s` needs to know the type of what it compares, but nothing in \
               `%s` says what %s %s in `%s`"
              symbol owner (listed unknown)
              (if List.length unknown = 1 then "is" else "are")
              (show compared)
        | Equality | Fixed _ | In_front | Appended ->
            Printf.sprintf
              "`%s` needs to know the type of what it compares, but nothing in \
               `%s` says what these are"
              symbol owner
      in
      let example = with_ints compared in
      let what_to_write =
        match operand_name with
        | Some name when partly_known ->
            Printf.sprintf
              "write `%s : %s`, for example, or use `match` instead of \
               comparing"
              name example
        | Some name ->
            Printf.sprintf "write `%s : %s`, for example" name example
        | None when partly_known ->
            "use `match` instead of comparing, or compare with a value whose \
             type is known"
        | None -> "an annotation has to say, as in `x : Int` on a parameter"
      in
      Diagnostics.fail left.location ~hint:(hint what_to_write) message
  | Use { name; used_as; _ } ->
      let show = Types.printer [ used_as ] in
      let names = List.map (fun (variable, _) -> show variable) unknown in
      let needs_to_know =
        match unknown with
        | (_, (Comparable : Types.need)) :: _ ->
            "whether it compares Ints or Floats"
        | _ -> "the type of what it compares"
      in
      let message =
        Printf.sprintf
          "`%s` needs to know %s, but nothing in `%s` says what %s %s in `%s`"
          name.node needs_to_know owner (listed names)
          (if List.length names = 1 then "is" else "are")
          (show used_as)
      in
      (* What an annotation could say: the type of the first parameter that
         mentions one of the variables, or else the type of the result. *)
      let mentions ty =
        List.exists
          (fun (variable, _) ->
            List.exists (is_variable variable) (Types.unsolved ty))
          unknown
      in
      let to_annotate =
        match resolve used_as with
        | Function (params, result) ->
            Option.value (List.find_opt mentions params) ~default:result
        | ty -> ty
      in
      Diagnostics.fail name.location
        ~hint:
          (hint
             (Printf.sprintf "an annotation has to say, as in `x : %s`"
                (with_ints to_annotate)))
        message

(* Look again at what is waiting, now that the declarations called [owners]
   have been checked. [env] is where those are declared, [left_open] is the
   variables that their types leave unsolved, and [scopes] is the type
   variables in scope in each of them that is a [fun], for the messages.

   A type that has been found since is checked. A type variable that is still
   unknown, and that only [owners] could have settled, is fine where a [fun]
   is generic in it: what is asked of the variable becomes a constraint of
   that function, and each caller answers for it. Anywhere else nothing will
   ever say what it is, which is an error. What belongs to a declaration
   further out keeps waiting. *)
let settle env ~owners ~left_open ~scopes ~are_functions =
  let belongs_here ty =
    match resolve ty with
    | Variable { contents = Unsolved (level, _) } -> level > env.level
    | _ -> false
  in
  let is_left_open variable = List.exists (is_variable variable) left_open in
  let keeps_waiting (waiting : waiting) =
    let asked =
      match waiting.asker with
      | Comparison { op; left; compared; _ } ->
          (* What is known by now may already rule the comparison out. *)
          let type_variables =
            Option.value
              (List.find_map
                 (fun name -> List.assoc_opt name scopes)
                 waiting.written_in)
              ~default:env.type_variables
          in
          check_comparable { env with type_variables } op left compared;
          [
            ( compared,
              match rule_of op with
              | Ordering -> Types.Comparable
              | Equality | Fixed _ | In_front | Appended -> Types.Eq );
          ]
      | Use { asked; _ } -> asked
    in
    let unknown =
      List.concat_map
        (fun (ty, need) ->
          List.map (fun variable -> (variable, need)) (Types.unsolved ty))
        asked
    in
    let here, further_out =
      List.partition (fun (variable, _) -> belongs_here variable) unknown
    in
    let generic, undecided =
      List.partition
        (fun (variable, _) -> are_functions && is_left_open variable)
        here
    in
    match (undecided, waiting.asker) with
    | [], _ ->
        List.iter (fun (variable, need) -> Types.add_need variable need) generic;
        further_out <> []
    | _, Use _
      when List.for_all (fun (variable, _) -> is_left_open variable) undecided
      ->
        (* A value that leaves part of its own type open is reported as that,
           which says more than this use could. *)
        false
    | _ ->
        let owner =
          match
            List.find_opt (fun name -> List.mem name owners) waiting.written_in
          with
          | Some owner -> owner
          | None -> List.hd owners
        in
        unsettled waiting undecided ~owner ~is_function:are_functions
  in
  env.waiting := List.rev (List.filter keeps_waiting (List.rev !(env.waiting)))

(* Fail because no constructor is called [name]. [matched] is the type of the
   value that the constructor was meant to build or to take apart, where that
   is known: its constructors are the ones to choose from. *)
let unknown_constructor env (name : string Ast.located) ~matched =
  Diagnostics.fail name.location
    ~hint:
      (if name.node = "String" then
         "`String` is a type, not a constructor; `int_to_string(…)` and \
          `float_to_string(…)` turn a number into a String"
       else if List.mem_assoc name.node primitive_types then
         Printf.sprintf "`%s` is a type, not a constructor" name.node
       else if name.node = "List" then
         "`List` is a type, not a constructor; a list is written in brackets, \
          as in `[1, 2, 3]`"
       else if Names.mem name.node env.types then
         Printf.sprintf "`%s` is a type, not a constructor; %s" name.node
           (its_constructors env name.node)
       else
         (* [Nil] and [Cons], as other languages name what a list is built
            from. *)
         let empty = "the empty list is written `[]`" in
         let in_front =
           "a list with a first element is written `first :: rest`"
         in
         match (name.node, Option.map resolve matched) with
         | ("Nil" | "Empty"), (Some (Named ("List", _)) | None) -> empty
         | "Cons", (Some (Named ("List", _)) | None) -> in_front
         | _, Some (Named ("List", _)) ->
             "a list has no constructors with names: it is `[]`, or it is \
              `first :: rest`"
         | _, Some (Named (type_name, _)) -> its_constructors env type_name
         | "Nil", _ -> empty
         | "Cons", _ -> in_front
         | _ ->
             "a constructor is declared by a `type`, as in `type Shape = \
              Circle(Float)`; `True` and `False` are built in")
    (Printf.sprintf "there is no constructor named `%s`" name.node)

(* The type of a constructor for one use of it: the types of its arguments,
   and the type of the value it builds. Each use gets its own copy, as each
   use of a generic function does. *)
let instantiate_constructor env (constructor : constructor) =
  match fst (Types.instantiate ~level:env.level constructor.scheme) with
  | Function (arguments, result) -> (arguments, result)
  | _ -> invalid_arg "Type_checker: the type of a constructor is not a function"

(* Fail because a constructor that carries nothing was given something, in a
   call or in a pattern. *)
let takes_no_arguments (at : Location.t) name =
  Diagnostics.fail at
    ~hint:(Printf.sprintf "write `%s`" name)
    (Printf.sprintf
       "`%s` is a constructor without data, so it takes no arguments" name)

(* Check [pattern] against [matched], the type of the value it takes apart,
   and bring the names it introduces into scope. A pattern says what type it
   matches, so this is also where an unknown [matched] is settled. [subject]
   is the expression that the value comes from, for the pattern of a whole
   branch. *)
let rec check_pattern ?subject env (pattern : Ast.pattern) matched : env =
  (* Why the value is not what the pattern takes apart, where that can be
     said. *)
  let why () =
    first_hint
      [
        Option.map
          (fun name ->
            Printf.sprintf
              "`%s` is a type variable%s, so it can stand for any type, and \
               nothing can be assumed about it"
              name (of_owner env name))
          (rigid_name matched);
        Option.bind subject (settled_hint env);
      ]
  in
  (* The type of the elements, for a pattern that takes a list apart: the
     value has to be a list. *)
  let element_type () =
    let element = Types.fresh ~level:env.level in
    unify_at env pattern.location ~expected:matched ~actual:(Types.list element)
      ~otherwise:(fun unmet ->
        Diagnostics.fail pattern.location
          ?hint:
            (first_hint
               [
                 (match resolve matched with
                 | String ->
                     Some
                       "a String is not a list of characters, and there is no \
                        pattern for a part of one"
                 | _ -> None);
                 unmet;
                 why ();
               ])
          (Printf.sprintf
             "this pattern is a list, but the value matched here is %s"
             (a matched)));
    element
  in
  match pattern.node with
  | PatternWildcard -> env
  | PatternName name ->
      let name = Ast.mk pattern.location name in
      ensure_new ~in_pattern:true env name;
      (* A type that the pattern states is as good as an annotation. One that
         it leaves open is settled by how the name is used. *)
      bind env name matched
        (match resolve matched with
        | Variable { contents = Unsolved _ } -> Parameter
        | _ -> Stated)
  | PatternInt _ ->
      unify_at env pattern.location ~expected:matched ~actual:Int
        ~otherwise:(fun unmet ->
          Diagnostics.fail pattern.location
            ?hint:
              (first_hint
                 [
                   (match resolve matched with
                   | Float ->
                       Some
                         "a Float cannot be matched against a number; match a \
                          name and compare it in the branch"
                   | _ -> None);
                   unmet;
                   why ();
                 ])
            (Printf.sprintf
               "this pattern is an Int, but the value matched here is %s"
               (a matched)));
      env
  | PatternString _ ->
      unify_at env pattern.location ~expected:matched ~actual:String
        ~otherwise:(fun unmet ->
          Diagnostics.fail pattern.location
            ?hint:(first_hint [ unmet; why () ])
            (Printf.sprintf
               "this pattern is a String, but the value matched here is %s"
               (a matched)));
      env
  | PatternList elements ->
      let element = element_type () in
      List.fold_left
        (fun env part -> check_pattern env part element)
        env elements
  | PatternCons (first, rest) ->
      let element = element_type () in
      let env = check_pattern env first element in
      check_pattern env rest (Types.list element)
  | PatternConstructor (name, arguments) ->
      let constructor =
        match Names.find_opt name.node env.constructors with
        | Some constructor -> constructor
        | None -> unknown_constructor env name ~matched:(Some matched)
      in
      let argument_types, result = instantiate_constructor env constructor in
      unify_at env pattern.location ~expected:matched ~actual:result
        ~otherwise:(fun unmet ->
          Diagnostics.fail name.location
            ?hint:(first_hint [ unmet; why () ])
            (Printf.sprintf
               "`%s` is a constructor of `%s`, but the value matched here is %s"
               name.node constructor.of_type (a matched)));
      let takes = constructor.arity in
      let given = List.length arguments in
      if takes = 0 && given > 0 then
        takes_no_arguments pattern.location name.node;
      if given = 0 && takes > 0 then
        Diagnostics.fail pattern.location
          ~hint:
            (Printf.sprintf "write `%s(%s)` to match whatever it holds"
               name.node
               (String.concat ", " (List.init takes (fun _ -> Ast.unused))))
          (Printf.sprintf "`%s` takes %d %s, but this pattern has none"
             name.node takes (plural takes "argument"));
      if given <> takes then
        Diagnostics.fail pattern.location
          (Printf.sprintf "`%s` takes %d %s, but this pattern has %d" name.node
             takes (plural takes "argument") given);
      List.fold_left2
        (fun env argument ty -> check_pattern env argument ty)
        env arguments argument_types

(* A pattern as {!Coverage} sees it. *)
let rec simplified (pattern : Ast.pattern) : Coverage.pattern =
  match pattern.node with
  | PatternWildcard | PatternName _ -> Anything
  | PatternInt number -> Number number
  | PatternString text -> Text text
  | PatternConstructor (name, arguments) ->
      Constructed (name.node, List.map simplified arguments)
  | PatternList elements ->
      List.fold_right
        (fun element rest ->
          Coverage.Constructed (Coverage.cons, [ simplified element; rest ]))
        elements
        (Coverage.Constructed (Coverage.empty_list, []))
  | PatternCons (first, rest) ->
      Constructed (Coverage.cons, [ simplified first; simplified rest ])

(* Fail if a branch of the [match] at [keyword] can never be chosen, or if
   some value gets past all of them. The patterns have been checked. *)
let check_coverage env (keyword : Location.t) (branches : Ast.branch list) =
  let siblings name =
    let constructor = Names.find name env.constructors in
    List.map
      (fun sibling -> (sibling, (Names.find sibling env.constructors).arity))
      (Names.find constructor.of_type env.types).constructors
  in
  let patterns =
    List.fold_left
      (fun earlier (branch : Ast.branch) ->
        let pattern = simplified branch.pattern in
        if
          Coverage.unreachable ~siblings ~earlier:(List.map snd earlier) pattern
        then begin
          (* One branch that is enough to hide this one, if there is one. *)
          let alone =
            List.find_opt
              (fun (_, other) ->
                Coverage.unreachable ~siblings ~earlier:[ other ] pattern)
              earlier
          in
          Diagnostics.fail branch.pattern.location
            ~hint:
              (match alone with
              | Some ((first : Ast.pattern), _) ->
                  Printf.sprintf
                    "`%s` on line %d comes first and already matches \
                     everything this pattern does"
                    (Ast.pattern_source first) first.location.position.line
              | None ->
                  "between them, the branches above already match everything \
                   this pattern does")
            "this branch can never be chosen"
        end;
        earlier @ [ (branch.pattern, pattern) ])
      [] branches
  in
  match Coverage.missing ~siblings (List.map snd patterns) with
  | None -> ()
  | Some example ->
      let rec has (wanted : Coverage.pattern -> bool)
          (pattern : Coverage.pattern) =
        wanted pattern
        ||
        match pattern with
        | Number _ | Text _ | Anything -> false
        | Constructed (_, arguments) -> List.exists (has wanted) arguments
      in
      let has_number =
        has (fun pattern -> match pattern with Number _ -> true | _ -> false)
      in
      let has_text =
        has (fun pattern -> match pattern with Text _ -> true | _ -> false)
      in
      Diagnostics.fail keyword
        ~hint:
          (if has_number example then
             "no list of numbers covers every Int; match the rest with a name \
              or with `_`, as in `| _ -> …`"
           else if has_text example then
             "no list of strings covers every String; match the rest with a \
              name or with `_`, as in `| _ -> …`"
           else
             "add a branch for it, or finish with `| _ -> …` to match whatever \
              is left")
        (Printf.sprintf
           "this `match` does not cover every case: nothing matches `%s`"
           (Coverage.to_string example))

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
  | String _ -> String
  | List elements -> infer_list ?expected env elements
  | Constructor name -> (
      match Names.find_opt name env.constructors with
      | Some constructor -> (
          match instantiate_constructor env constructor with
          | [], result -> result
          | arguments, result -> Function (arguments, result))
      | None ->
          unknown_constructor env (Ast.mk expr.location name) ~matched:expected)
  | Var name -> (
      match lookup env name with
      | Some (Value ty) ->
          (* Each use of a generic function gets its own copy of the type.
             What the function asks of its type variables, this use has to
             answer for by the end of the declaration it is in. *)
          let ty, asked = Types.instantiate ~level:env.level ty in
          if asked <> [] then
            env.waiting :=
              {
                asker =
                  Use { name = Ast.mk expr.location name; used_as = ty; asked };
                written_in = env.inside;
              }
              :: !(env.waiting);
          ty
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
        match op with Negate -> Int | NegateFloat -> Float | Not -> Types.bool
      in
      let actual = infer env operand in
      unify_at env operand.location ~expected ~actual ~otherwise:(fun unmet ->
          Diagnostics.fail operand.location
            ?hint:
              (match (op, resolve actual) with
              | Negate, Float -> Some "use `-.` to negate a Float"
              | NegateFloat, Int ->
                  Some
                    (Printf.sprintf "use `-` to negate an Int, or %s"
                       (to_float_advice operand))
              | _ -> mismatch_hint env operand unmet ~expected ~actual)
            (Printf.sprintf "`%s` needs %s, but this is %s"
               (Ast.unary_op_symbol op) (a expected) (a actual)));
      expected
  | Binary (op, left, right) -> infer_binary env expr op left right
  | Call (callee, arguments) -> infer_call ?expected env expr callee arguments
  | If (condition, then_branch, else_branch) ->
      let condition_type = infer env condition in
      unify_at env condition.location ~expected:Types.bool
        ~actual:condition_type ~otherwise:(fun unmet ->
          Diagnostics.fail condition.location
            ?hint:
              (mismatch_hint env condition unmet ~expected:Types.bool
                 ~actual:condition_type)
            (Printf.sprintf
               "the condition of an `if` must be a Bool, but this is %s"
               (a condition_type)));
      let then_type = infer ?expected env then_branch in
      let else_type = infer ?expected env else_branch in
      unify_at env else_branch.location ~expected:then_type ~actual:else_type
        ~otherwise:(fun unmet ->
          let a = describing [ then_type; else_type ] in
          Diagnostics.fail else_branch.location
            ?hint:
              (mismatch_hint env else_branch unmet ~expected:then_type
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
  | Match { keyword; subject; branches } ->
      infer_match ?expected env keyword subject branches

(* Every element is checked against the type of the first one, the way the
   branches of a [match] are. An empty list is a list of anything, for the
   code around it to settle. *)
and infer_list ?expected env (elements : Ast.expr list) : Types.t =
  match elements with
  | [] -> Types.list (Types.fresh ~level:env.level)
  | first :: rest ->
      let expected =
        match Option.map resolve expected with
        | Some (Named ("List", [ element ])) -> Some element
        | _ -> None
      in
      let first_type = infer ?expected env first in
      List.iter
        (fun (element : Ast.expr) ->
          let actual = infer ~expected:first_type env element in
          unify_at env element.location ~expected:first_type ~actual
            ~otherwise:(fun unmet ->
              let a = describing [ first_type; actual ] in
              Diagnostics.fail element.location
                ?hint:
                  (first_hint
                     [
                       conversion_hint element ~expected:first_type ~actual;
                       mismatch_hint env element unmet ~expected:first_type
                         ~actual;
                     ])
                (Printf.sprintf
                   "the elements of a list must have the same type, but the \
                    first is %s and this one is %s"
                   (a first_type) (a actual))))
        rest;
      Types.list first_type

(* Every branch is checked against the type of the first one, the way the
   [else] of an [if] is checked against its [then]. *)
and infer_match ?expected env keyword (subject : Ast.expr)
    (branches : Ast.branch list) : Types.t =
  let matched = infer env subject in
  let result =
    List.fold_left
      (fun first (branch : Ast.branch) ->
        let env = check_pattern ~subject env branch.pattern matched in
        let actual = infer ?expected env branch.body in
        match first with
        | None -> Some actual
        | Some first_type ->
            unify_at env branch.body.location ~expected:first_type ~actual
              ~otherwise:(fun unmet ->
                let a = describing [ first_type; actual ] in
                Diagnostics.fail branch.body.location
                  ?hint:
                    (mismatch_hint env branch.body unmet ~expected:first_type
                       ~actual)
                  (Printf.sprintf
                     "the branches of a `match` must have the same type, but \
                      the first branch is %s and this one is %s"
                     (a first_type) (a actual)));
            first)
      None branches
  in
  check_coverage env keyword branches;
  match result with
  | Some ty -> ty
  | None -> invalid_arg "Type_checker: a match without branches"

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
        let is_used = param.name.node <> Ast.unused in
        if is_used then ensure_new env param.name;
        let ty, origin =
          match (param.annotation, expected_param, expected) with
          | Some annotation, _, _ ->
              let variable =
                type_variable_in_scope env
                  ~hint:
                    "only the signature of a `fun` introduces a type variable; \
                     write a type such as `Int`, or leave the annotation out"
              in
              (annotated_type env ~variable annotation, Stated)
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
        ((if is_used then bind env param.name ty origin else env), ty :: types))
      (env, []) params expected_params
  in
  let result = infer ?expected:expected_result env body in
  Function (List.rev param_types, result)

and infer_binary env (whole : Ast.expr) op (left : Ast.expr) (right : Ast.expr)
    : Types.t =
  let symbol = Ast.binary_op_symbol op in
  (* The left operand is checked before the right one is looked at. What the
     left one says about a name is then known on the right, and a mistake is
     reported where a reader first meets it. *)
  (* The type of the other operand, where finding it out fails nowhere. It is
     only for a hint, on the way to an error. *)
  let type_of (operand : Ast.expr) =
    Result.to_option (Diagnostics.catch (fun () -> infer env operand))
  in
  match rule_of op with
  | Fixed (expected, result) ->
      let check_operand ~beside (operand : Ast.expr) =
        let actual = infer env operand in
        unify_at env operand.location ~expected ~actual ~otherwise:(fun unmet ->
            Diagnostics.fail operand.location
              ?hint:
                (first_hint
                   [
                     operand_hint op operand ~beside:(beside ()) ~expected
                       ~actual;
                     mismatch_hint env operand unmet ~expected ~actual;
                   ])
              (Printf.sprintf "`%s` needs %s on each side, but this is %s"
                 symbol (a expected) (a actual)))
      in
      check_operand ~beside:(fun () -> type_of right) left;
      check_operand ~beside:(fun () -> None) right;
      result
  | In_front ->
      let element = infer env left in
      let expected = Types.list element in
      let actual = infer ~expected env right in
      (* What is known not to be a list is reported as that. A list of the
         wrong elements is a mismatch between the two sides. *)
      if not (is_a_list actual || is_unknown actual) then
        Diagnostics.fail right.location
          ?hint:
            (first_hint
               [
                 (if is_a_list element then
                    Some
                      "the list goes after `::`; to add an element at the end \
                       of a list, write `list ++ [element]`"
                  else None);
                 mismatch_hint env right None ~expected ~actual;
                 Some
                   "a list goes after `::`, as in `first :: [second]` or \
                    `first :: []`";
               ])
          (Printf.sprintf
             "`::` puts an element in front of a list, but this is %s"
             (a actual));
      unify_at env right.location ~expected ~actual ~otherwise:(fun unmet ->
          let show = printer_for [ element; actual ] in
          let a = describing [ element; actual ] in
          Diagnostics.fail right.location
            ?hint:
              (first_hint
                 [
                   (if show element = show actual then
                      Some "to append two lists, write `++`"
                    else None);
                   mismatch_hint env right unmet ~expected ~actual;
                 ])
            (Printf.sprintf
               "`::` puts an element in front of a list of its own type, but \
                the element is %s and the list is %s"
               (a element) (a actual)));
      expected
  | Appended ->
      let needs_a_list (operand : Ast.expr) ty ~hint =
        Diagnostics.fail operand.location
          ?hint:
            (first_hint
               [
                 (match resolve ty with
                 | String -> Some "`++` appends lists; use `<>` to join Strings"
                 | _ -> None);
                 hint ();
                 mismatch_hint env operand None
                   ~expected:(Types.list (Types.fresh ~level:env.level))
                   ~actual:ty;
                 Some "a list of one element is written `[…]`";
               ])
          (Printf.sprintf "`++` needs a list on each side, but this is %s"
             (a ty))
      in
      let left_type = infer env left in
      if not (is_a_list left_type || is_unknown left_type) then
        needs_a_list left left_type ~hint:(fun () ->
            match type_of right with
            | Some right_type when is_a_list right_type ->
                Some "to put an element in front of a list, write `::`"
            | _ -> None);
      (* An operand that nothing is known about yet is a list from here on. *)
      let as_a_list (operand : Ast.expr) ty =
        let list = Types.list (Types.fresh ~level:env.level) in
        unify_at env operand.location ~expected:list ~actual:ty
          ~otherwise:(fun _ -> needs_a_list operand ty ~hint:(fun () -> None))
      in
      as_a_list left left_type;
      let right_type = infer ~expected:left_type env right in
      if not (is_a_list right_type || is_unknown right_type) then
        needs_a_list right right_type ~hint:(fun () ->
            Some
              "to add one element at the end of a list, write a list of one: \
               `list ++ [element]`");
      as_a_list right right_type;
      unify_at env right.location ~expected:left_type ~actual:right_type
        ~otherwise:(fun unmet ->
          let a = describing [ left_type; right_type ] in
          Diagnostics.fail right.location
            ?hint:
              (mismatch_hint env right unmet ~expected:left_type
                 ~actual:right_type)
            (Printf.sprintf
               "`++` appends two lists of the same type, but the left side is \
                %s and the right side is %s"
               (a left_type) (a right_type)));
      left_type
  | (Equality | Ordering) as rule ->
      let left_type = infer env left in
      check_comparable env op left left_type;
      let right_type = infer env right in
      if rule = Equality then check_comparable env op right right_type;
      unify_at env right.location ~expected:left_type ~actual:right_type
        ~otherwise:(fun unmet ->
          let a = describing [ left_type; right_type ] in
          Diagnostics.fail right.location ?hint:unmet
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
      let still_unknown =
        match rule with
        | Equality -> Types.unsolved left_type <> []
        | Ordering | Fixed _ | In_front | Appended -> (
            match resolve left_type with
            | Variable { contents = Unsolved _ } -> true
            | _ -> false)
      in
      if still_unknown then
        env.waiting :=
          {
            asker = Comparison { op; left; right; compared = left_type };
            written_in = env.inside;
          }
          :: !(env.waiting);
      if rule = Equality then
        env.equalities := (whole.location, left_type) :: !(env.equalities);
      Types.bool

and infer_call ?expected env (call : Ast.expr) (callee : Ast.expr) arguments :
    Types.t =
  (* Anything that is a function can be called. Messages name it when it has a
     name. *)
  let name =
    match callee.node with
    | Var name | Constructor name -> Some name
    | _ -> None
  in
  let described =
    match name with
    | Some name -> Printf.sprintf "`%s`" name
    | None -> "this function"
  in
  let callee_type =
    match callee.node with
    | Var name when Option.is_none (lookup env name) ->
        Diagnostics.fail callee.location
          (Printf.sprintf "there is no function named `%s` in scope" name)
    | Constructor name when not (Names.mem name env.constructors) ->
        (* What the call is expected to build says which constructors there
           are to choose from. *)
        unknown_constructor env (Ast.mk callee.location name) ~matched:expected
    | _ -> infer env callee
  in
  let not_a_function () =
    Diagnostics.fail callee.location
      ?hint:
        (first_hint
           [
             Option.map
               (fun name ->
                 Printf.sprintf
                   "`%s` is a type variable%s, so it can stand for any type, \
                    and nothing can be assumed about it"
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
  let params, result =
    match resolve callee_type with
    | Function (params, result) -> (params, result)
    | Variable { contents = Unsolved _ } -> (
        (* Nothing is known about the callee yet, so this call is what says
           that it is a function, and of how many parameters. Something can be
           known about its type all the same: that its values are compared,
           which a function cannot be. *)
        let params =
          List.map (fun _ -> Types.fresh ~level:env.level) arguments
        in
        let result = Types.fresh ~level:env.level in
        match
          Types.unify ~has_equality:(has_equality env) callee_type
            (Function (params, result))
        with
        | Ok () -> (params, result)
        | Error _ -> not_a_function ())
    | _ when match callee.node with Constructor _ -> true | _ -> false ->
        takes_no_arguments call.location (Option.get name)
    | _ -> not_a_function ()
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
    match callee.node with
    | Var name -> builtin name <> None
    | _ -> false
  in
  List.iteri
    (fun index (param, (argument : Ast.expr)) ->
      let argument_type = infer ~expected:param env argument in
      unify_at env argument.location ~expected:param ~actual:argument_type
        ~otherwise:(fun unmet ->
          let already_converted =
            match (resolve argument_type, resolve result) with
            | Int, Int | Float, Float | String, String -> converts
            | _ -> false
          in
          (* The built-in that does the same for the other kind of number. *)
          let twin =
            match (callee.node, resolve argument_type) with
            | Var "int_to_string", Float ->
                Some
                  "`int_to_string` takes an Int; for a Float, use \
                   `float_to_string(…)`"
            | Var "float_to_string", Int ->
                Some
                  "`float_to_string` takes a Float; for an Int, use \
                   `int_to_string(…)`"
            | _ -> None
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
                     twin;
                     conversion_hint argument ~expected:param
                       ~actual:argument_type;
                     mismatch_hint env argument unmet ~expected:param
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
      let expected = annotated_type env ~variable annotation in
      let actual = infer ~expected env body in
      unify_at env body.location ~expected ~actual ~otherwise:(fun unmet ->
          let a = describing [ expected; actual ] in
          Diagnostics.fail body.location
            ?hint:
              (first_hint
                 [
                   conversion_hint body ~expected ~actual;
                   mismatch_hint env body unmet ~expected ~actual;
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
        | Function { name; params; return_type; constraints; body } ->
            let type_variables, stated_params, stated_result =
              signature env ~level name params return_type constraints
            in
            (* A variable stands for whatever the signature leaves out. *)
            let or_unknown stated =
              match stated with Some ty -> ty | None -> Types.fresh ~level
            in
            let param_types = List.map or_unknown stated_params in
            let result = or_unknown stated_result in
            let own_type, own_origin =
              match declared_type env name params return_type constraints with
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
            if param.name.node = Ast.unused then env
            else begin
              ensure_new env param.name;
              bind env param.name ty
                (if Option.is_none param.annotation then Parameter else Stated)
            end)
          env fn.params fn.param_types
      in
      let expected = fn.result in
      let actual = infer ~expected env fn.body in
      unify_at env fn.body.location ~expected ~actual ~otherwise:(fun unmet ->
          let a = describing [ expected; actual ] in
          if fn.returns_as_declared then
            Diagnostics.fail fn.body.location
              ?hint:
                (first_hint
                   [
                     conversion_hint fn.body ~expected ~actual;
                     mismatch_hint env fn.body unmet ~expected ~actual;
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
  (* What a comparison asks of a type that a function leaves open goes into
     the type of that function, so this comes before the types are closed. *)
  settle env
    ~owners:(List.map (fun (fn : unfinished) -> fn.name.node) functions)
    ~left_open:
      (List.concat_map
         (fun (fn : unfinished) -> Types.unsolved fn.own_type)
         functions)
    ~scopes:
      (List.map
         (fun (fn : unfinished) -> (fn.name.node, fn.type_variables))
         functions)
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

(* The top-level names an expression mentions, in any position. Shadowing is
   not allowed, so a name that exists at the top level always means that
   declaration. *)
let rec references (top_level : entry Names.t) (expr : Ast.expr) found =
  match expr.node with
  | Var name when Names.mem name top_level -> Name_set.add name found
  | _ ->
      List.fold_left
        (fun found child -> references top_level child found)
        found (Ast.children expr)

(* Whether [expr] mentions [name] in the body of an [fn]. *)
let mentions_inside_fn name (expr : Ast.expr) =
  let rec anywhere (expr : Ast.expr) =
    match expr.node with
    | Var other -> other = name
    | _ -> List.exists anywhere (Ast.children expr)
  in
  let rec inside_fn (expr : Ast.expr) =
    match expr.node with
    | Lambda (_, body) -> anywhere body
    | _ -> List.exists inside_fn (Ast.children expr)
  in
  inside_fn expr

let is_value (decl : Ast.decl) =
  match decl.node with Value _ -> true | Function _ -> false

(* The top-level declarations by name, each with its place in the source. *)
let places (declarations : Ast.decl list) =
  let table = Hashtbl.create 16 in
  List.iteri
    (fun index (decl : Ast.decl) ->
      Hashtbl.replace table (Ast.decl_name decl).node (index, decl))
    declarations;
  table

(* The declarations called [names], in the order they are written in. Going
   through the names that one declaration mentions, rather than through every
   declaration to see whether it is mentioned, keeps the work in proportion to
   the size of the program. *)
let in_source_order places names =
  Name_set.elements names
  |> List.map (Hashtbl.find places)
  |> List.sort (fun (first, _) (second, _) -> Int.compare first second)
  |> List.map snd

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
  let places = places declarations in
  let ordered = ref [] in
  let finished = ref Name_set.empty in
  let on_the_path = Hashtbl.create 16 in
  (* [path] holds the values currently being placed, innermost first. *)
  let rec place path (decl : Ast.decl) =
    let name = Ast.decl_name decl in
    if not (Name_set.mem name.node !finished) then begin
      if Hashtbl.mem on_the_path name.node then begin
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
                (if mentions_inside_fn name.node (Ast.decl_body decl) then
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
      Hashtbl.replace on_the_path name.node ();
      (* Visit dependencies in source order to keep the result stable. *)
      List.iter (place path) (in_source_order places (needs name.node));
      Hashtbl.remove on_the_path name.node;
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
  let on_the_stack = Hashtbl.create 16 in
  let places = places declarations in
  let groups = ref [] in
  let rec visit (decl : Ast.decl) =
    let number = Hashtbl.length reached in
    Hashtbl.replace reached (name decl) number;
    Hashtbl.replace earliest (name decl) number;
    stack := decl :: !stack;
    Hashtbl.replace on_the_stack (name decl) ();
    let gets_back_to number =
      if number < Hashtbl.find earliest (name decl) then
        Hashtbl.replace earliest (name decl) number
    in
    List.iter
      (fun (other : Ast.decl) ->
        if not (Hashtbl.mem reached (name other)) then begin
          visit other;
          gets_back_to (Hashtbl.find earliest (name other))
        end
        else if Hashtbl.mem on_the_stack (name other) then
          gets_back_to (Hashtbl.find reached (name other)))
      (in_source_order places (needs (name decl)));
    if Hashtbl.find earliest (name decl) = number then begin
      (* Nothing above [decl] on the stack reaches further back than [decl],
         so together they are one group. *)
      let rec pop members =
        match !stack with
        | [] -> members
        | top :: rest ->
            stack := rest;
            Hashtbl.remove on_the_stack (name top);
            if top == decl then top :: members else pop (top :: members)
      in
      let members =
        Name_set.of_list (List.map name (pop [])) |> in_source_order places
      in
      groups := members :: !groups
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
let unsettled_value (name : string Ast.located) (body : Ast.expr) ty variables =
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
  let example = with_ints ty in
  Diagnostics.fail name.location
    ~hint:
      (if is_function then
         Printf.sprintf
           "a value has one type: annotate it, as in `%s : %s = …`, or declare \
            it with `fun`, which can work for any type"
           name.node example
       else
         Printf.sprintf
           "a value has one type: annotate it, as in `%s : %s = …`%s" name.node
           example
           (* An empty list is a list of anything only where it is written. *)
           (match body.node with
           | List [] -> ", or write `[]` where it is needed"
           | _ -> ""))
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
      settle env ~owners:[ name.node ] ~left_open:(Types.unsolved ty) ~scopes:[]
        ~are_functions:false;
      if name.node = "main" then
        main_is_a_value ~declared_with_fun:false name.location ty;
      (match Types.unsolved ty with
      | [] -> ()
      | variables -> unsettled_value name body ty variables);
      bind env name ty Stated
  | functions ->
      if List.exists is_value functions then
        invalid_arg "Type_checker: a value in a group of declarations";
      check_functions env functions

(* Which of the declared types carry a function, directly or through one
   another, and so have no [==]. A type is added once one of its constructors
   is found to carry a function or a type that was added before, until a
   round adds nothing.

   The first round looks at every type. After that, only a type that mentions
   one that was just added can be added, so a round looks at those and no
   others: going through every type each time would take a time that grows
   with the square of how many there are, when each is held by the next. *)
let functions_held (types : declared Names.t)
    (constructors : constructor Names.t) : declared Names.t =
  let rec held types ty =
    match resolve ty with
    | Int | Float | String | Variable _ -> None
    | Function _ -> Some None
    | Named (name, arguments) -> (
        match (Names.find name types).holds_function with
        | Some _ -> Some (Some name)
        | None -> List.find_map (held types) arguments)
  in
  let carried types (declared : declared) =
    List.find_map
      (fun name ->
        match (Names.find name constructors).scheme with
        | Function (arguments, _) ->
            Option.map
              (fun inside -> { constructor = name; inside })
              (List.find_map (held types) arguments)
        | _ -> None)
      declared.constructors
  in
  (* The types whose constructors mention each type. *)
  let mentioned_by = Hashtbl.create 16 in
  let rec note owner ty =
    match resolve ty with
    | Int | Float | String | Variable _ | Function _ -> ()
    | Named (name, arguments) ->
        Hashtbl.add mentioned_by name owner;
        List.iter (note owner) arguments
  in
  Names.iter
    (fun owner (declared : declared) ->
      List.iter
        (fun name ->
          match (Names.find name constructors).scheme with
          | Function (arguments, _) -> List.iter (note owner) arguments
          | _ -> ())
        declared.constructors)
    types;
  let rec settle types candidates =
    let found =
      Name_set.fold
        (fun name found ->
          let declared = Names.find name types in
          if Option.is_some declared.holds_function then found
          else
            match carried types declared with
            | Some holder -> (name, holder) :: found
            | None -> found)
        candidates []
    in
    match found with
    | [] -> types
    | _ ->
        settle
          (List.fold_left
             (fun added (name, holder) ->
               Names.add name
                 { (Names.find name types) with holds_function = Some holder }
                 added)
             types found)
          (List.fold_left
             (fun next (name, _) ->
               List.fold_left
                 (fun next owner -> Name_set.add owner next)
                 next
                 (Hashtbl.find_all mentioned_by name))
             Name_set.empty found)
  in
  settle types
    (Names.fold (fun name _ all -> Name_set.add name all) types Name_set.empty)

(* What the [type] declarations of a file say: its types and its constructors,
   by name. A type can mention any type of the file, itself included, so the
   names are gathered before any constructor is looked at. *)
let declare_types (declarations : Ast.type_decl list) =
  let is_a_type types name =
    List.mem_assoc name primitive_types || Names.mem name types
  in
  let types =
    List.fold_left
      (fun types (decl : Ast.type_decl) ->
        let name = decl.name in
        let already_defined hint =
          Diagnostics.fail name.location ~hint
            (Printf.sprintf "the type `%s` is already defined" name.node)
        in
        (match (Names.find_opt name.node types : declared option) with
        | Some { defined_at = Some defined_at; _ } ->
            already_defined
              (Printf.sprintf
                 "`%s` is also defined on line %d, and a file can declare a \
                  type only once"
                 name.node defined_at.position.line)
        | Some { defined_at = None; _ } ->
            already_defined (Printf.sprintf "`%s` is a built-in type" name.node)
        | None when List.mem_assoc name.node primitive_types ->
            already_defined (Printf.sprintf "`%s` is a built-in type" name.node)
        | None -> ());
        Names.add name.node
          {
            parameters =
              List.map
                (fun (param : string Ast.located) -> param.node)
                decl.params;
            constructors =
              List.map
                (fun (constructor : Ast.constructor_decl) ->
                  constructor.name.node)
                decl.constructors;
            defined_at = Some name.location;
            holds_function = None;
          }
          types)
      builtin_declarations declarations
  in
  (* The type that lists each constructor, for a message about a constructor
     written where a type belongs. *)
  let owners =
    Names.fold
      (fun type_name (declared : declared) owners ->
        List.fold_left
          (fun owners constructor -> Names.add constructor type_name owners)
          owners declared.constructors)
      types Names.empty
  in
  let owner_of name = Names.find_opt name owners in
  let declare constructors (decl : Ast.type_decl) =
    let type_name = decl.name.node in
    let variables =
      List.fold_left
        (fun variables (param : string Ast.located) ->
          if is_a_type types (String.capitalize_ascii param.node) then
            Diagnostics.fail param.location
              ~hint:
                (Printf.sprintf
                   "a parameter of a type is a type variable, and `%s` is too \
                    easily taken for `%s`; give it another name, such as `a`"
                   param.node
                   (String.capitalize_ascii param.node))
              (Printf.sprintf "the parameter `%s` spells a type in lowercase"
                 param.node);
          if List.mem_assoc param.node variables then
            Diagnostics.fail param.location
              (Printf.sprintf "`%s` already has a parameter named `%s`"
                 type_name param.node);
          variables @ [ (param.node, Types.quantified param.node) ])
        [] decl.params
    in
    let used = ref [] in
    let variable (written : string Ast.located) =
      match List.assoc_opt written.node variables with
      | Some variable ->
          used := written.node :: !used;
          variable
      | None ->
          Diagnostics.fail written.location
            ~hint:
              (Printf.sprintf
                 "the type variables of a `type` are its parameters; to add \
                  this one, write `type %s(%s) = …`"
                 type_name
                 (String.concat ", "
                    (List.map fst variables @ [ written.node ])))
            (Printf.sprintf "there is no type variable named `%s` in scope"
               written.node)
    in
    let result = Named (type_name, List.map snd variables) in
    let constructors =
      List.fold_left
        (fun constructors (constructor : Ast.constructor_decl) ->
          let name = constructor.name in
          (match Names.find_opt name.node constructors with
          | Some existing ->
              Diagnostics.fail name.location
                ~hint:
                  (match existing.declared_at with
                  | None ->
                      Printf.sprintf
                        "`%s` is a constructor of the built-in type `%s`"
                        name.node existing.of_type
                  | Some _ when existing.of_type = type_name ->
                      Printf.sprintf "`%s` is listed twice in `%s`" name.node
                        type_name
                  | Some declared_at ->
                      Printf.sprintf
                        "`%s` is also a constructor of `%s`, on line %d, and a \
                         constructor belongs to one type"
                        name.node existing.of_type declared_at.position.line)
                (Printf.sprintf "the constructor `%s` is already defined"
                   name.node)
          | None -> ());
          (* [type Meters = Float] reads as an alias and declares a constructor
             called [Float]. *)
          if
            constructor.fields = [] && name.node <> type_name
            && is_a_type types name.node
          then
            Diagnostics.fail name.location
              ~hint:
                (Printf.sprintf
                   "there are no type aliases; to give `%s` a type of its own, \
                    wrap it in a constructor: `type %s = %s(%s)`"
                   name.node type_name type_name name.node)
              (Printf.sprintf
                 "`%s` is a type, so a constructor without data cannot have \
                  its name"
                 name.node);
          (* [type Names = List(String)] reads as an alias as well, and
             declares a constructor called [List] that carries a [String]. A
             constructor named after a type that takes something else, as in
             [type Thing = Shape(Shape)], cannot be read that way. *)
          (match Names.find_opt name.node types with
          | Some { parameters = _ :: _ as parameters; _ }
            when name.node <> type_name
                 && List.compare_lengths parameters constructor.fields = 0 ->
              let written =
                Printf.sprintf "%s(%s)" name.node
                  (String.concat ", "
                     (List.map Ast.type_expr_source constructor.fields))
              in
              let declared =
                match decl.params with
                | [] -> type_name
                | params ->
                    Printf.sprintf "%s(%s)" type_name
                      (String.concat ", "
                         (List.map
                            (fun (param : string Ast.located) -> param.node)
                            params))
              in
              Diagnostics.fail name.location
                ~hint:
                  (Printf.sprintf
                     "there are no type aliases; to give `%s` a type of its \
                      own, wrap it in a constructor: `type %s = %s(%s)`"
                     written declared type_name written)
                (Printf.sprintf
                   "`%s` is how the type is written, so a constructor cannot \
                    be written the same way"
                   written)
          | _ -> ());
          let arguments =
            List.map
              (resolve_type ~in_a_type:true ~types ~owner_of ~variable)
              constructor.fields
          in
          Names.add name.node
            {
              of_type = type_name;
              arity = List.length arguments;
              scheme = Function (arguments, result);
              declared_at = Some name.location;
            }
            constructors)
        constructors decl.constructors
    in
    List.iter
      (fun (param : string Ast.located) ->
        if not (List.mem param.node !used) then
          Diagnostics.fail param.location
            ~hint:
              "every parameter of a type has to appear in the data of one of \
               its constructors; remove this one or use it"
            (Printf.sprintf
               "`%s` is a parameter of `%s`, but no constructor uses it"
               param.node type_name))
      decl.params;
    constructors
  in
  let constructors = List.fold_left declare builtin_constructors declarations in
  (functions_held types constructors, constructors)

(* Check every declaration of [program]. The result is the top-level scope,
   with the type of each declaration, and the top-level values in the order
   they are computed. *)
let check_declarations (program : Ast.program) =
  (* Bring every top-level name into scope first, so declarations can refer to
     each other in any order. Only a [fun] whose signature says everything has
     a type at this point. *)
  let types, constructors = declare_types program.types in
  let empty =
    {
      types;
      constructors;
      equalities = ref [];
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
          | Function { name; params; return_type; constraints; _ } -> (
              match declared_type env name params return_type constraints with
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
          (references top_level.names (Ast.decl_body decl) Name_set.empty)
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

type ty =
  | Int
  | Float
  | String
  | Named of string * ty list
  | Function of ty list * ty
  | Variable of string

type type_declaration = {
  name : string;
  parameters : string list;
  constructors : (string * ty list) list;
  declared_at : Location.t;
}

type need = Types.need = Eq | Comparable

type checked = {
  type_declarations : type_declaration list;
  functions : Ast.decl list;
  values : Ast.decl list;
  types : (string * ty) list;
  constraints : (string * (string * need) list) list;
  main_type : ty;
  structural_equalities : Location.t list;
}

let rec string_of_ty (ty : ty) =
  match ty with
  | Int -> "Int"
  | Float -> "Float"
  | String -> "String"
  | Named (name, []) -> name
  | Named (name, arguments) ->
      Printf.sprintf "%s(%s)" name
        (String.concat ", " (List.map string_of_ty arguments))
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
    | Types.String -> String
    | Types.Named (name, arguments) -> Named (name, List.map convert arguments)
    | Types.Function (params, result) ->
        Function (List.map convert params, convert result)
    | Types.Variable _ as variable -> Variable (show variable)
  in
  convert ty

(* What a type as inference left it asks of its variables, under the names
   that {!export} gives them. *)
let export_constraints (ty : Types.t) =
  let show = Types.printer [ ty ] in
  List.map (fun (variable, need) -> (show variable, need)) (Types.needs ty)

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
  let constraints =
    List.filter_map
      (fun decl ->
        let name = (Ast.decl_name decl).node in
        match
          Option.map (fun (ty, _) -> export_constraints ty) (type_of name)
        with
        | None | Some [] -> None
        | Some constraints -> Some (name, constraints))
      program.declarations
  in
  let type_declarations =
    List.map
      (fun (decl : Ast.type_decl) ->
        {
          name = decl.name.node;
          parameters =
            List.map
              (fun (param : string Ast.located) -> param.node)
              decl.params;
          constructors =
            List.map
              (fun (constructor : Ast.constructor_decl) ->
                match
                  (Names.find constructor.name.node env.constructors).scheme
                with
                | Types.Function (arguments, _) ->
                    (constructor.name.node, List.map export arguments)
                | _ ->
                    invalid_arg
                      "Type_checker: the type of a constructor is not a \
                       function")
              decl.constructors;
          declared_at = decl.location;
        })
      program.types
  in
  (* [Bool] is a declared type as well, but the backend has its own
     representation for it, with an equality of its own. A type that a
     function leaves open can be a declared one each time the function is
     called. *)
  let structural_equalities =
    List.filter_map
      (fun (location, compared) ->
        match Types.resolve compared with
        | Types.Named (name, _) when name <> "Bool" -> Some location
        | Types.Variable _ -> Some location
        | _ -> None)
      !(env.equalities)
  in
  {
    type_declarations;
    functions;
    values;
    types;
    constraints;
    main_type;
    structural_equalities;
  }

let check program = Diagnostics.catch (fun () -> check_program program)

(* A name applied to what it takes, the way a call is written. *)
let applied name arguments =
  match arguments with
  | [] -> name
  | _ -> Printf.sprintf "%s(%s)" name (String.concat ", " arguments)

let signatures (checked : checked) =
  (* Found by name, so that a line costs the same in a long program as in a
     short one. *)
  let declarations = Hashtbl.create 16 in
  List.iter
    (fun (decl : Ast.decl) ->
      Hashtbl.replace declarations (Ast.decl_name decl).node decl)
    (checked.functions @ checked.values);
  let constraints = Hashtbl.of_seq (List.to_seq checked.constraints) in
  (* Each line with where its declaration starts, to put them in source
     order: types are kept apart from functions and values until here. *)
  let of_types =
    List.map
      (fun (declaration : type_declaration) ->
        ( declaration.declared_at.span.start,
          Printf.sprintf "type %s = %s"
            (applied declaration.name declaration.parameters)
            (String.concat " | "
               (List.map
                  (fun (name, arguments) ->
                    applied name (List.map string_of_ty arguments))
                  declaration.constructors)) ))
      checked.type_declarations
  in
  let of_declarations =
    List.filter_map
      (fun (name, ty) ->
        Option.map
          (fun (decl : Ast.decl) ->
            ( decl.location.span.start,
              match (decl.node, ty) with
              | Function { params; _ }, Function (param_types, result)
                when List.compare_lengths params param_types = 0 ->
                  Printf.sprintf "fun %s(%s) : %s%s" name
                    (String.concat ", "
                       (List.map2
                          (fun (param : Ast.param) ty ->
                            Printf.sprintf "%s : %s" param.name.node
                              (string_of_ty ty))
                          params param_types))
                    (string_of_ty result)
                    (match Hashtbl.find_opt constraints name with
                    | None | Some [] -> ""
                    | Some needs ->
                        " where "
                        ^ String.concat ", "
                            (List.map
                               (fun (variable, need) ->
                                 Printf.sprintf "%s : %s" variable
                                   (constraint_name need))
                               needs))
              | _ -> Printf.sprintf "%s : %s" name (string_of_ty ty) ))
          (Hashtbl.find_opt declarations name))
      checked.types
  in
  List.map snd
    (List.sort
       (fun (first, _) (second, _) -> compare first second)
       (of_types @ of_declarations))
