open Common
open Frontend
open Semantics
module Groups = Map.Make (String)

let handler_parameter = "$handlers"
let state_parameter = "$state"

type context = {
  helpers : Runtime.helper list ref;
      (** The runtime helpers the program needs. *)
  own : string option;  (** The module that the file is, if it has a header. *)
  use_provider : string -> unit;
      (** Schedule a generated implementation used by this file. *)
  core : Core.t;
  handlers : bool ref option;
      (** [None] at top level and in a known pure invocation. Otherwise the flag
          says whether this body has used its handler parameter. *)
  suspends : bool ref;
      (** Whether the current block has to keep a continuation for a call. *)
  used : (string, unit) Hashtbl.t;
      (** The modules whose ES module the file reaches into. *)
  temporaries : int ref;
      (** How many names have been made up in the declaration being compiled. *)
}

(* A general call passes the handlers on. A new frame takes them as its
   parent. In either case the surrounding invocation needs the parameter. *)
let handlers context =
  Option.map
    (fun used ->
      used := true;
      Js.Ident handler_parameter)
    context.handlers

(* Refer to a runtime helper, noting that the module has to include it. *)
let helper context (wanted : Runtime.helper) : Js.expr =
  let rec need helper =
    if not (List.mem helper !(context.helpers)) then begin
      context.helpers := helper :: !(context.helpers);
      List.iter need (Runtime.requires helper)
    end
  in
  need wanted;
  Js.Ident (Runtime.name wanted)

(* In a pure invocation any waiting is confined to a local interpreter.
   Elsewhere a call can give its answer now or park. Only a caller with
   something left to do needs a continuation. The JavaScript generator
   saves the evaluation position, including partially evaluated operands;
   [$step] drives straight through immediate answers. *)
let waiting context ~tail call =
  match context.handlers with
  | None -> call
  | Some _ when tail -> call
  | Some _ ->
      context.suspends := true;
      Js.Yield call

let block context compile =
  let suspends = ref false in
  let statements = compile { context with suspends } in
  if !suspends then
    [
      Js.Return
        (Js.Call (helper context Runtime.Step, [ Js.Generator statements ]));
    ]
  else statements

(* Each [fun], [fn] and answer has its own handler parameter, never the
   one in scope when it was made. Omit a parameter the body never reads. *)
let invocation context ~pure params compile =
  let used = ref false in
  let handlers = if pure then None else Some used in
  let compiled = block { context with handlers } compile in
  let params = if !used then params @ [ handler_parameter ] else params in
  (params, compiled)

(* A block for an expression in the middle of another has its own returns
   but belongs to the enclosing invocation. *)
let immediate context ~tail params arguments compile =
  let body = Js.Block (block context compile) in
  waiting context ~tail (Js.Call (Js.Arrow (params, body), arguments))

(* The name that a module exports [identifier] under. It is the Midnite name,
   except that no JavaScript name holds a [?]: [empty?] is [empty$q]. A [$]
   cannot appear in a Midnite name, so the suffix cannot clash. *)
let exported identifier =
  if Ast.is_predicate identifier then
    String.sub identifier 0 (String.length identifier - 1) ^ "$q"
  else identifier

(* Midnite names are valid JavaScript names unless they end in [?] or
   JavaScript reserves them. A name that it reserves is no longer one with
   either suffix, and the two suffixes differ, so [class] and [class?] can
   stand side by side. *)
let name identifier =
  if Js.reserved identifier then identifier ^ "$" else exported identifier

(* The JavaScript names of the parameters of a function. One that is not used
   still needs a name, and JavaScript wants them all to differ. *)
let parameter_names params =
  let _, names =
    List.fold_left
      (fun (unused, names) (param : string Ast.located) ->
        if param.node = Ast.unused then
          ( unused + 1,
            (if unused = 0 then "_" else Printf.sprintf "_$%d" unused) :: names
          )
        else (unused, name param.node :: names))
      (0, []) params
  in
  List.rev names

let parameters params =
  parameter_names (List.map (fun (param : Ast.param) -> param.name) params)

(* What a file calls the ES module of [module_name], whatever the Midnite
   file calls the module. Its exports are reached through this one name. A
   Midnite name has no [$] in it, so no name of the file can be the same, no
   helper starts with a capital, and the dots of a module's name can be
   written with it: [$Geometry$Shape]. *)
let namespace module_name =
  "$" ^ String.concat "$" (String.split_on_char '.' module_name)

(* The directories that the module [module_name] is down from the directory
   that holds the program: one for each dot in its name. *)
let directories module_name =
  List.length (String.split_on_char '.' module_name) - 1

let standard_file name = Loader.standard_directory ^ "/" ^ name ^ ".mjs"

(* Where the ES module of a file goes, from the directory that holds the
   program: a module of the program under its own name, in the directories
   that the dots in the name spell, and a module of the standard library in a
   directory of its own, which no module of a program can be called. *)
let module_file (file : Type_checker.checked) =
  match file.name with
  | Some module_name when file.standard -> standard_file module_name
  | Some module_name ->
      String.concat "/" (String.split_on_char '.' module_name) ^ ".mjs"
  | None -> invalid_arg "Codegen: only the entry can be without a header"

(* These implement operators, not public Midnite functions. Generated code
   can call them across modules just like an implicit provider. *)
let rational_operator owner identifier =
  match (owner, identifier) with
  | Some "Rational", ("add" | "subtract" | "multiply" | "negate" | "power") ->
      true
  | _ -> false

let entry ~owner ~generic identifier =
  if generic then "$generic$" ^ exported identifier
  else if rational_operator owner identifier then "$operator$" ^ identifier
  else exported identifier

let resolved ?(generic = false) context owner identifier =
  match owner with
  | Some module_name when owner <> context.own ->
      Hashtbl.replace context.used module_name ();
      Js.Member
        (Js.Ident (namespace module_name), entry ~owner ~generic identifier)
  | _ -> Js.Ident (name identifier)

let reference context (binding : Core.binding) =
  resolved ~generic:(binding.parameters <> []) context binding.id.owner
    binding.name

let constructor_reference context (constructor : Core.constructor) =
  match constructor.name with
  | "True" -> Js.Bool true
  | "False" -> Js.Bool false
  | _ -> resolved context constructor.owner constructor.name

(* Evidence precedes the written parameters. A direct call passes it along
   with them; a function used as a value closes over it, leaving just the
   original arity and, where needed, the caller's handlers. *)
let implicit_name id = Printf.sprintf "$e%d" id

let bind_evidence fn = function
  | [] -> fn
  | arguments -> Js.Call (Js.Member (fn, "bind"), Js.Ident "null" :: arguments)

let implementation context owner id =
  if owner = None then context.use_provider id;
  resolved context owner id

let representation (kind : Evidence.representation) =
  match kind with
  | Integers -> Js.String "Int"
  | Rationals -> Js.String "Rational"
  | Floats -> Js.String "Float"

let rec evidence context (arg : Evidence.argument) =
  match arg with
  | Representation kind -> representation kind
  | Bound id -> Js.Ident (implicit_name id)
  | Let (bindings, result) ->
      let bind (id, arg) = Js.Const (implicit_name id, evidence context arg) in
      let body =
        List.map bind bindings @ [ Js.Return (evidence context result) ]
      in
      Js.Call (Js.Arrow ([], Js.Block body), [])
  | Primitive -> helper context Runtime.Order
  | Rational_order -> helper context Runtime.Order_rational
  | Equal Fraction -> helper context Runtime.Equal_rational
  | Equal Byte_sequence -> helper context Runtime.Equal_bytes
  | Equal _ -> helper context Runtime.Equal_scalar
  | Elements part ->
      bind_evidence
        (helper context Runtime.Equal_list)
        [ evidence context part ]
  | Provided { from_module; provider; arguments } ->
      let fn = implementation context from_module provider in
      bind_evidence fn (List.map (evidence context) arguments)

(* A value of a declared type is an object: its constructor under [$], and the
   arguments of that constructor under [$0], [$1] and so on. A list is one of
   those, built by the two constructors that {!Semantics.Coverage} names. *)
let tag = "$"
let field_at index = Printf.sprintf "$%d" index

(* Whether [target] was built by [constructor]. *)
let built_by target constructor =
  Js.Binary (Js.StrictEqual, Js.Member (target, tag), Js.String constructor)

(* The printer needs to see the sign as a unary operator. *)
let integer n =
  let magnitude = Js.BigInt (Z.to_string (Z.abs n)) in
  if Z.sign n < 0 then Js.Unary (Js.Negate, magnitude) else magnitude

let ratio n d = Js.Object [ ("n", n); ("d", d) ]

(* The magnitude of a finite binary64 literal. *)
let float_literal value =
  if Float.is_integer value && Float.abs value < 1e15 then
    Printf.sprintf "%.1f" value
  else
    (* The shortest text that reads back as the same float. *)
    let rec shortest precision =
      let text = Printf.sprintf "%.*g" precision value in
      if precision >= 17 || float_of_string text = value then text
      else shortest (precision + 1)
    in
    shortest 1

let number (literal : Literal.t) =
  let rational q = ratio (integer (Q.num q)) (integer (Q.den q)) in
  let float f =
    let magnitude =
      if Float.is_infinite f then Js.Ident "Infinity"
      else Js.Number (float_literal (Float.abs f))
    in
    if Float.sign_bit f then Js.Unary (Js.Negate, magnitude) else magnitude
  in
  match literal with
  | Int n -> integer n
  | Rational q -> rational q
  | Float f -> float f
  | Generic n ->
      let choose kind alternative otherwise =
        match alternative with
        | None -> otherwise
        | Some value ->
            let test =
              Js.Binary
                ( Js.StrictEqual,
                  Js.Ident (implicit_name n.parameter),
                  representation kind )
            in
            Js.Conditional (test, value, otherwise)
      in
      rational n.rational
      |> choose Floats (Option.map float n.float)
      |> choose Integers (Option.map integer n.integer)
  | Char _ | String _ -> invalid_arg "Codegen: not a number"

let with_operands operands compile =
  let params = List.mapi (fun i _ -> "$x" ^ string_of_int i) operands in
  let args = List.map (fun name -> Js.Ident name) params in
  Js.Call (Js.Arrow (params, Js.Expression (compile args)), operands)

(* A known representation has no dispatch. For a parameter, evaluate the
   operands once, in order, outside the choice. This also keeps chains of
   generic operations linear and lets an operand suspend in its own frame. *)
let numeric kind operands ~rational ?float scalar =
  let floating = Option.value float ~default:scalar in
  match (kind : Evidence.argument) with
  | Representation Integers -> scalar operands
  | Representation Rationals -> rational operands
  | Representation Floats -> floating operands
  | Bound id ->
      let choose kind yes no =
        let test =
          Js.Binary
            (StrictEqual, Js.Ident (implicit_name id), representation kind)
        in
        Js.Conditional (test, yes, no)
      in
      with_operands operands (fun args ->
          let other =
            match float with
            | None -> scalar args
            | Some fn -> choose Floats (fn args) (scalar args)
          in
          choose Rationals (rational args) other)
  | _ -> invalid_arg "Codegen: expected a numeric representation"

(* Reuse the portable reduction and cancellation in the standard library. *)
let rational ?(kinds = []) context name args =
  let fn = resolved ~generic:(kinds <> []) context (Some "Rational") name in
  Js.Call (fn, List.map (evidence context) kinds @ args)

let checked_fraction ?kinds context name message args =
  Js.Call
    ( helper context Runtime.Rational_result,
      [ rational ?kinds context name args; Js.String message ] )

let fraction kind value =
  let whole n = ratio n (Js.BigInt "1") in
  match (kind : Evidence.argument) with
  | Representation Integers -> whole value
  | Representation Rationals -> value
  | Bound id ->
      let test =
        Js.Binary
          (StrictEqual, Js.Ident (implicit_name id), representation Integers)
      in
      let x = Js.Ident "$x" in
      Js.Call
        ( Js.Arrow ([ "$x" ], Expression (Conditional (test, whole x, x))),
          [ value ] )
  | _ -> invalid_arg "Codegen: expected an exact representation"

let arithmetic context (op : Ast.binary_op) selection left right =
  let args = [ left; right ] in
  let combine kind name op =
    numeric kind args ~rational:(rational context name) (function
      | [ a; b ] -> Js.Binary (op, a, b)
      | _ -> assert false)
  in
  match (op, (selection : Evidence.argument Core.operator)) with
  | Add, Preserve kind -> combine kind "add" Add
  | Sub, Preserve kind -> combine kind "subtract" Subtract
  | Mul, Preserve kind -> combine kind "multiply" Multiply
  | Pow, Preserve kind ->
      let call fn args = Js.Call (helper context fn, args) in
      numeric kind args
        ~rational:(checked_fraction context "power" "zero to a negative power")
        ~float:(call Pow_float) (call Pow)
  | DivExact, Divide (a, b) ->
      checked_fraction ~kinds:[ a; b ] context "divide" "division by zero" args
  | DivFloat, Divide (Representation Floats, Representation Floats) ->
      Js.Binary (Divide, left, right)
  | DivFloat, Divide (a, b) ->
      Js.Call
        ( helper context Divide_float,
          [ evidence context a; evidence context b; left; right ] )
  | _ -> invalid_arg "Codegen: missing arithmetic evidence"

let binary context (op : Ast.binary_op) left right =
  let operator op = Js.Binary (op, left, right) in
  let call wanted = Js.Call (helper context wanted, [ left; right ]) in
  match op with
  | Add | Sub | Mul | Pow | DivExact | DivFloat ->
      invalid_arg "Codegen: expected a resolved arithmetic operator"
  | Concat -> operator Add
  | Div -> call Div
  | Mod -> call Mod
  | Eq -> operator StrictEqual
  | NotEq -> operator StrictNotEqual
  | Lt -> operator Less
  | LtEq -> operator LessEqual
  | Gt -> operator Greater
  | GtEq -> operator GreaterEqual
  | And -> operator And
  | Or -> operator Or
  | Cons -> call Cons
  | Append -> call Append

(* What a call to each foreign function of the standard library compiles to,
   by the module and the name of the function. The code is written in place
   rather than called by name. *)
let foreign_calls : (string * (context -> Js.expr list -> Js.expr)) list =
  let convert name _ arguments = Js.Call (Js.Ident name, arguments) in
  let math name _ arguments =
    Js.Call (Js.Member (Js.Ident "Math", name), arguments)
  in
  (* The library reduces fractions before packing them. An integer is
     already in lowest terms over one. *)
  let part key _ = function
    | [ value ] -> Js.Member (value, key)
    | _ -> invalid_arg "Codegen: expected one Rational"
  in
  (* A [bigint] has as many copies of the sign bit on the left as it needs. *)
  let bitwise op _ = function
    | [ left; right ] -> Js.Binary (op, left, right)
    | _ -> invalid_arg "Codegen: a bitwise binary operation takes two arguments"
  in
  (* JavaScript looks for one String in another by UTF-16 units, and finds it
     where it would be found by characters. A String of Midnite never holds
     half of a pair of surrogates, so the String that is looked for starts
     and ends with a whole character, and so does every place it is found. *)
  let search string_method name _ arguments =
    match arguments with
    | [ text; other ] -> Js.Call (Js.Member (text, string_method), [ other ])
    | _ -> invalid_arg (Printf.sprintf "Codegen: %s takes two arguments" name)
  in
  let runtime wanted context arguments =
    Js.Call (helper context wanted, arguments)
  in
  (* Convert a nullable host result to an Option without repeating the
     conversion or evaluating its input again. Zero is a valid result. *)
  let optional wanted context arguments =
    let option = resolved context (Some "Option") in
    with_operands
      [ runtime wanted context arguments ]
      (function
        | [ result ] ->
            Js.Conditional
              ( Js.Binary (StrictEqual, result, Js.Ident "null"),
                option "None",
                Js.Call (option "Some", [ result ]) )
        | _ -> assert false)
  in
  (* Foreign calls are inlined into their callers. Only private primitives of
     Bytes can use this helper: a class emitted in another module would have
     its own, incompatible private fields. *)
  let bytes method_name context arguments =
    Js.Call (Js.Member (helper context Runtime.Bytes, method_name), arguments)
  in
  [
    ("Task.together", runtime Together);
    ("Task.map", runtime Map_jobs);
    ("Task.race", runtime Race);
    ("Task.pause", runtime Pause);
    ("Task.delay", runtime Delay);
    ("Task.ensure", runtime Ensure);
    ("Task.schedule", runtime Schedule);
    ("Http.unescape", runtime Unescape);
    (* A private factory, not an operation receiving the application. The
       worker calls the application with the handlers at [serve]. *)
    ( "Http.Server.prepare",
      fun context -> function
        | [ settings; listener; slot; handlers ] ->
            Js.Call
              ( helper context Perform,
                [
                  handlers;
                  Js.String "Http.Server.Listen";
                  Js.Number "0";
                  settings;
                  listener;
                  slot;
                ] )
        | _ -> invalid_arg "Codegen: expected the private listener factory" );
    ("Bitwise.band", bitwise BitAnd);
    ("Bitwise.bor", bitwise BitOr);
    ("Bitwise.bxor", bitwise BitXor);
    ( "Bitwise.bnot",
      fun _ -> function
        | [ n ] -> Js.Unary (BitNot, n)
        | _ -> invalid_arg "Codegen: Bitwise.bnot takes one argument" );
    ("Bitwise.shift_left", bitwise ShiftLeft);
    ("Bitwise.shift_right", bitwise ShiftRight);
    ( "Int.to_rational",
      fun _ -> function
        | [ n ] -> ratio n (Js.BigInt "1")
        | _ -> invalid_arg "Codegen: Int.to_rational takes one argument" );
    ("Int.to_float", optional Int_to_float);
    ("Int.to_string", convert "String");
    (* [Int.to_char] checks the scalar value before calling [as_char]. *)
    ("Int.as_char", convert "Number");
    ( "Rational.reduced",
      fun _ -> function
        | [ n; d ] -> ratio n d
        | _ -> invalid_arg "Codegen: Rational.reduced takes two arguments" );
    ("Rational.numerator", part "n");
    ("Rational.denominator", part "d");
    ("Rational.fixed", runtime Fixed_decimal);
    ("Rational.to_string", runtime Rational_to_string);
    ("Json.terminating", optional Terminating_decimal);
    ("Char.to_int", convert "BigInt");
    ( "Char.to_string",
      fun _ arguments ->
        Js.Call (Js.Member (Js.Ident "String", "fromCodePoint"), arguments) );
    ( "Float.pow",
      fun _ -> function
        | [ base; exponent ] -> Js.Binary (Exponent, base, exponent)
        | _ -> invalid_arg "Codegen: Float.pow takes two arguments" );
    ("Float.sqrt", math "sqrt");
    ("Float.exp", math "exp");
    ("Float.log", math "log");
    ("Float.sin", math "sin");
    ("Float.cos", math "cos");
    ("Float.tan", math "tan");
    ("Float.asin", math "asin");
    ("Float.acos", math "acos");
    ("Float.atan", math "atan");
    ("Float.atan2", math "atan2");
    ("Float.read_ratio", runtime Float_ratio);
    ("Float.to_string", runtime Float_to_string);
    ( "Bytes.length",
      fun _ -> function
        | [ value ] ->
            Js.Call (Js.Ident "BigInt", [ Js.Member (value, "length") ])
        | _ -> invalid_arg "Codegen: Bytes.length takes one argument" );
    ("Bytes.pack", bytes "pack");
    ("Bytes.read", bytes "read");
    ("Bytes.slice", bytes "slice");
    ("Bytes.join", bytes "join");
    ("Bytes.encode_utf8", bytes "encode");
    ("Bytes.decode_utf8", bytes "decode");
    ("String.contains?", search "includes" "String.contains?");
    ("String.starts_with?", search "startsWith" "String.starts_with?");
    ("String.ends_with?", search "endsWith" "String.ends_with?");
    (* What counts characters is a helper: JavaScript counts units of UTF-16,
       of which a character from [10000] up takes two. *)
    ( "String.length",
      fun context arguments -> Js.Call (helper context Runtime.Length, arguments)
    );
    ( "String.take",
      fun context arguments -> Js.Call (helper context Runtime.Take, arguments)
    );
    ( "String.drop",
      fun context arguments -> Js.Call (helper context Runtime.Drop, arguments)
    );
    ( "String.split",
      fun context arguments -> Js.Call (helper context Runtime.Split, arguments)
    );
    ( "String.trim_start",
      fun context arguments ->
        Js.Call (helper context Runtime.Trim_start, arguments) );
    ( "String.trim_end",
      fun context arguments ->
        Js.Call (helper context Runtime.Trim_end, arguments) );
    ("String.to_upper", runtime To_upper);
    ("String.to_lower", runtime To_lower);
    (* Both readers accept more spellings than Midnite does. Check the
       spelling first, and never read an [Int] through [Number]. *)
    ("String.int?", runtime Is_int);
    ("String.as_int", convert "BigInt");
    ("String.read_ratio", runtime Read_ratio);
    ("String.float?", runtime Is_float);
    ("String.as_float", convert "Number");
    ( "String.to_list",
      fun context arguments ->
        match arguments with
        | [ text ] ->
            (* [Array.from] walks a String character by character, and a Char
               is the number of its character. *)
            Js.Call
              ( helper context Runtime.List,
                [
                  Js.Call
                    ( Js.Member (Js.Ident "Array", "from"),
                      [
                        text;
                        Js.Arrow
                          ( [ "char" ],
                            Js.Expression
                              (Js.Call
                                 ( Js.Member (Js.Ident "char", "codePointAt"),
                                   [ Js.Number "0" ] )) );
                      ] );
                ] )
        | _ -> invalid_arg "Codegen: String.to_list takes one argument" );
  ]

(* Like the operators, these primitives take one representation. A call
   through a function value closes over the same evidence as a direct call. *)
let numeric_calls =
  let zero _ kind args =
    let test get = function
      | [ x ] -> Js.Binary (StrictEqual, get x, Js.BigInt "0")
      | _ -> assert false
    in
    numeric kind args
      ~rational:(test (fun x -> Js.Member (x, "n")))
      (test Fun.id)
  in
  let as_fraction _ kind = function
    | [ x ] -> fraction kind x
    | _ -> assert false
  in
  let power context kind args =
    let option = resolved context (Some "Option") in
    let some helper_name args =
      Js.Call (option "Some", [ Js.Call (helper context helper_name, args) ])
    in
    let integer = function
      | [ _; n ] as args ->
          Js.Conditional
            (Js.Binary (Less, n, Js.BigInt "0"), option "None", some Pow args)
      | _ -> assert false
    in
    match (kind : Evidence.argument) with
    | Representation Integers -> with_operands args integer
    | _ ->
        numeric kind args ~rational:(rational context "power")
          ~float:(some Pow_float) integer
  in
  [
    ("NonZero.zero?", zero);
    ("Rational.fraction", as_fraction);
    ("Numeric.power", power);
  ]

let implemented = List.map fst foreign_calls @ List.map fst numeric_calls

let foreign_key (binding : Core.binding) =
  Option.get binding.id.owner ^ "." ^ binding.name

let operation_slot (binding : Core.binding) =
  match binding.kind with
  | Operation { group; slot } -> (group, slot)
  | _ -> invalid_arg "Codegen: an operation without its group"

let foreign_call context key supplied =
  let find table =
    match List.assoc_opt key table with
    | Some compile -> compile
    | None ->
        invalid_arg
          (Printf.sprintf "Codegen: the foreign function %s has no code" key)
  in
  match supplied with
  | [] -> find foreign_calls context
  | [ kind ] -> find numeric_calls context kind
  | _ -> invalid_arg "Codegen: unexpected evidence for a foreign function"

(* A foreign function used as a value. It has no JavaScript function of its
   own to refer to, so one is written on the spot around the code that a call
   compiles to. *)
let foreign_value context (key, arity, general) supplied : Js.expr =
  let parameters =
    match arity with
    | 1 -> [ "x" ]
    | _ -> List.init arity (fun index -> Printf.sprintf "x%d" (index + 1))
  in
  let parameters =
    if general then parameters @ [ handler_parameter ] else parameters
  in
  Js.Arrow
    ( parameters,
      Js.Expression
        (foreign_call context key supplied
           (List.map (fun parameter -> Js.Ident parameter) parameters)) )

(* A function that calls itself as the last thing it does is compiled to a
   loop: the call gives the parameters their next values and starts the next
   turn, so the recursion takes no stack however long it goes on. *)
type loop = {
  slots : slot list;  (** One for each parameter, in order. *)
  evidence : string list;  (** The implicit parameters of this function. *)
}

and slot = {
  parameter : string;  (** The Midnite name of the parameter. *)
  variable : string;
      (** The JavaScript variable that a call assigns the next value to. *)
  copied : bool;
      (** Whether each turn starts by copying [variable] into a constant under
          the name of the parameter, which is then what the turn reads. *)
}

(* What a call from a function to itself stores the next value of [parameter]
   in, when the parameter cannot take it directly. A Midnite name has no [$]
   in it, and no helper is called anything that starts this way. *)
let next_value parameter = "$next_" ^ parameter

(* Add every name that [expr] mentions to [names]. *)
let rec note_names names (expr : Ast.expr) =
  match expr.node with
  | Var identifier -> Hashtbl.replace names identifier.node ()
  | _ -> List.iter (note_names names) (Ast.children expr)

(* The names that [expr] mentions inside an [fn] or a local [fun]: what a
   function made while [expr] is worked out can still read afterwards. *)
let captured (expr : Ast.expr) =
  let names = Hashtbl.create 16 in
  let rec outside (expr : Ast.expr) =
    match expr.node with
    | Lambda (_, definition) -> note_names names definition
    | Let (locals, rest) ->
        List.iter
          (fun (local : Ast.local) ->
            match local with
            | Declared { node = Function { body; _ }; _ } ->
                note_names names body
            | _ -> outside (Ast.local_body local))
          locals;
        outside rest
    | _ -> List.iter outside (Ast.children expr)
  in
  outside expr;
  names

(* What has to hold for [pattern] to match [target], and the names that the
   pattern gives to parts of it. The tests are in the order they have to be
   made in: a part is only looked at once the value is known to have it. *)
let rec pattern_tests context (target : Js.expr) (pattern : Ast.pattern) :
    Js.expr list * Js.stmt list =
  match pattern.node with
  | PatternWildcard -> ([], [])
  | PatternName identifier -> ([], [ Js.Const (name identifier.node, target) ])
  | PatternNumber token ->
      let literal, equal = Core.pattern_number context.core token in
      let value = number literal in
      let test =
        match equal with
        | None -> Js.Binary (Js.StrictEqual, target, value)
        | Some arg -> Js.Call (evidence context arg, [ target; value ])
      in
      ([ test ], [])
  | PatternChar character ->
      ( [
          Js.Binary
            ( Js.StrictEqual,
              target,
              Js.Number (string_of_int (Uchar.to_int character)) );
        ],
        [] )
  | PatternString text ->
      ([ Js.Binary (Js.StrictEqual, target, Js.String text) ], [])
  | PatternPrefix (text, rest) ->
      (* JavaScript cuts a string by UTF-16 units, and how many of them the
         start takes is known here. The cut falls between two characters,
         since a [String] holds whole ones. *)
      let rec units index count =
        if index >= String.length text then count
        else
          let decoded = String.get_utf_8_uchar text index in
          units
            (index + Uchar.utf_decode_length decoded)
            (count
            +
            if Uchar.to_int (Uchar.utf_decode_uchar decoded) > 0xFFFF then 2
            else 1)
      in
      let _, names =
        pattern_tests context
          (Js.Call
             ( Js.Member (target, "slice"),
               [ Js.Number (string_of_int (units 0 0)) ] ))
          rest
      in
      ([ Js.Call (Js.Member (target, "startsWith"), [ Js.String text ]) ], names)
  | PatternConstructor ({ node = "True"; _ }, _) -> ([ target ], [])
  | PatternConstructor ({ node = "False"; _ }, _) ->
      ([ Js.Unary (Js.Not, target) ], [])
  | PatternConstructor (name, arguments)
  | PatternQualified ({ name; _ }, arguments) ->
      let constructor = Core.constructor context.core name in
      let tests =
        if constructor.only then [] else [ built_by target constructor.name ]
      in
      constructed context target tests arguments
  | PatternList [] -> ([ built_by target Coverage.empty_list ], [])
  | PatternList (first :: rest) ->
      (* A first element, and a list of the others. *)
      parts context target
        [ built_by target Coverage.cons ]
        [ first; Ast.mk pattern.location (Ast.PatternList rest) ]
  | PatternCons (first, rest) ->
      parts context target [ built_by target Coverage.cons ] [ first; rest ]

(* The same for a value built by a constructor. The type checker has seen to
   it that a pattern with the name of a field is in the place of that field,
   so the names say nothing more here. *)
and constructed context target tests (arguments : Ast.pattern_argument list) =
  parts context target tests (List.map Ast.pattern_argument_value arguments)

(* The tests and the names for a value that passes [tests] and whose parts
   are matched by [patterns], in order. *)
and parts context target tests (patterns : Ast.pattern list) =
  List.fold_left
    (fun (tests, names) (index, pattern) ->
      let more_tests, more_names =
        pattern_tests context (Js.Member (target, field_at index)) pattern
      in
      (tests @ more_tests, names @ more_names))
    (tests, [])
    (List.mapi (fun index pattern -> (index, pattern)) patterns)

(* Like a direct call, a comparison can pass the prerequisites and the
   operands together, without first binding a function. *)
let equal context (arg : Evidence.argument) a b =
  match arg with
  | Equal (Integer | Real | Character | Text | Boolean) ->
      Js.Binary (Js.StrictEqual, a, b)
  | Elements part ->
      Js.Call
        (helper context Runtime.Equal_list, [ evidence context part; a; b ])
  | Provided { from_module; provider; arguments } ->
      Js.Call
        ( implementation context from_module provider,
          List.map (evidence context) arguments @ [ a; b ] )
  | Equal (Fraction | Byte_sequence) | Bound _ | Let _ ->
      Js.Call (evidence context arg, [ a; b ])
  | Representation _ | Primitive | Rational_order ->
      invalid_arg "Codegen: expected equality"

let rec expression context (expr : Ast.expr) : Js.expr =
  match expr.node with
  | Number n -> number (Core.number context.core n)
  | Unary (Negate, { node = Number n; _ }) ->
      number (Literal.negate (Core.number context.core n))
  | Char character ->
      (* A [Char] is the number of its character. *)
      Js.Number (string_of_int (Uchar.to_int character))
  | Var _ | QualifiedVar _ -> (
      let { Core.binding; evidence = supplied; _ } =
        Core.reference context.core expr
      in
      match binding.kind with
      | Foreign arity ->
          foreign_value context
            (foreign_key binding, arity, not binding.has_plain_entry)
            supplied
      | _ ->
          bind_evidence
            (reference context binding)
            (List.map (evidence context) supplied))
  | Constructor name | QualifiedConstructor { name; _ } ->
      constructor_reference context (Core.constructor context.core name)
  | String text -> Js.String text
  | List [] -> helper context Runtime.Empty
  | List elements ->
      Js.Call
        ( helper context Runtime.List,
          [ Js.Array (List.map (expression context) elements) ] )
  | Unary (Negate, operand) -> (
      match Core.operator context.core expr with
      | Preserve kind ->
          numeric kind
            [ expression context operand ]
            ~rational:(rational context "negate")
            (function [ x ] -> Js.Unary (Negate, x) | _ -> assert false)
      | _ -> invalid_arg "Codegen: expected a numeric negation")
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
  | Binary (((Eq | NotEq) as op), left, right) -> (
      let a = expression context left in
      let b = expression context right in
      match Core.comparison context.core expr with
      | None -> binary context op a b
      | Some arg ->
          let same = equal context arg a b in
          if op = Eq then same else Js.Unary (Js.Not, same))
  | Binary (((Lt | LtEq | Gt | GtEq) as op), left, right) -> (
      let a = expression context left in
      let b = expression context right in
      let compare which args =
        let compared = Js.Call (helper context which, args) in
        binary context op compared (Js.Number "0")
      in
      match Core.comparison context.core expr with
      | Some order -> compare Relation [ evidence context order; a; b ]
      | None when Core.type_of context.core left = String ->
          (* Compare characters, not JavaScript's UTF-16 units. *)
          compare Compare [ a; b ]
      | None -> binary context op a b)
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
      let right =
        let b = expression context right in
        match Core.divisor_payload context.core op right with
        | Some _ -> Js.Member (b, field_at 0)
        | None -> b
      in
      match Core.operator context.core expr with
      | Direct -> binary context op left right
      | selection -> arithmetic context op selection left right)
  | Access (value, field) ->
      let index = Core.field_index context.core field in
      Js.Member (expression context value, field_at index)
  | Update { from; changes; _ } ->
      (* Copy the object, replacing only the named fields. *)
      let change (arg : Ast.argument) =
        match arg with
        | Field (label, value) | Positional ({ node = Var label; _ } as value)
          ->
            let index = Core.field_index context.core label in
            (field_at index, expression context value)
        | Positional _ | Named _ ->
            invalid_arg "Codegen: a change without the name of its field"
      in
      Js.Spread (expression context from, List.map change changes)
  | Call _ | Pipe _ ->
      call context ~tail:false (Option.get (Ast.call_inputs expr))
  | If (condition, then_branch, else_branch) ->
      Js.Conditional
        ( expression context condition,
          expression context then_branch,
          expression context else_branch )
  | Handle { target; state; branches; _ } ->
      handle context ~tail:false target state branches
  | Let _ | Match _ ->
      (* Statements standing in for an expression: an arrow function that is
         called on the spot. *)
      immediate context ~tail:false [] [] (fun context ->
          body context None (Control.expression expr))
  | Lambda (params, definition) -> arrow context (parameters params) definition

and call context ~tail (callee, arguments) =
  let target, invocation = Core.callee context.core callee in
  let apply =
    match target with
    | Named { binding = { kind = Foreign _; _ } as binding; evidence; _ } ->
        foreign_call context (foreign_key binding) evidence
    | Named { binding; evidence = supplied; _ } ->
        let fn = reference context binding in
        let supplied = List.map (evidence context) supplied in
        fun args -> Js.Call (fn, supplied @ args)
    | Constructor constructor ->
        let fn = constructor_reference context constructor in
        fun args -> Js.Call (fn, args)
    | Computed ->
        let fn = expression context callee in
        fun args -> Js.Call (fn, args)
  in
  let arguments = List.map (expression context) arguments in
  let args =
    if invocation.handlers then
      match handlers context with
      | None -> arguments
      | Some parent -> arguments @ [ parent ]
    else arguments
  in
  match invocation.suspension with
  | Immediate -> apply args
  | May_suspend -> waiting context ~tail (apply args)

(* A [handle] evaluates its target once with a new frame. Each answer is
   a function in its own right: [$perform] supplies the frame's parent when
   it calls one, not the handlers in place at the operation call. The
   checker has seen to it that every selected group has every slot once. *)
and handle context ~tail target state branches =
  let initial = Option.map (fun (_, seed) -> expression context seed) state in
  let target = arrow context [] target in
  let add groups (branch : Ast.handler_branch) =
    let group, index =
      operation_slot (Core.reference context.core branch.operation).binding
    in
    let params = parameter_names branch.params in
    let answer =
      match state with
      | None -> arrow context params branch.answer
      | Some ((binding : string Ast.located), _) ->
          Js.Call
            ( Js.Ident "$turn",
              [ stateful_answer context binding.node params branch.answer ] )
    in
    Groups.update group
      (fun slots -> Some ((index, answer) :: Option.value slots ~default:[]))
      groups
  in
  let group (key, slots) =
    let by_slot (i, _) (j, _) = Int.compare i j in
    (key, Js.Array (List.map snd (List.sort by_slot slots)))
  in
  let groups =
    List.fold_left add Groups.empty branches
    |> Groups.bindings |> List.map group
  in
  let parent =
    match handlers context with
    | None -> []
    | Some parent -> [ ("parent", parent) ]
  in
  let frame = Js.Object (("groups", Js.Object groups) :: parent) in
  let run = Js.Call (target, [ frame ]) in
  match initial with
  | None -> waiting context ~tail run
  | Some initial ->
      (* The parameter holds the one current value shared by the answers.
         Work out its initial value before installing the frame and read
         its final value only after the target returns, even on failure. *)
      let final =
        Js.Call
          ( resolved context (Some "Pair") "Pair",
            [ Js.Ident "$result"; Js.Ident state_parameter ] )
      in
      immediate context ~tail [ state_parameter ] [ initial ] (fun context ->
          [
            Js.Const ("$turn", Js.Call (helper context Runtime.Serial, []));
            Js.Const ("$result", waiting context ~tail:false run);
            Js.Return final;
          ])

(* An escaping function can refer to [binding], so give the answer a
   snapshot, not the variable the next operation will update. Only after
   the entire pair is ready do we advance the state and return its first
   part to the caller. *)
and stateful_answer context binding params definition =
  let part index = Js.Member (Js.Ident "$pair", field_at index) in
  let params, statements =
    invocation context ~pure:false params (fun context ->
        [
          Js.Const (name binding, Js.Ident state_parameter);
          Js.Const ("$pair", expression context definition);
          Js.Assign (state_parameter, part 1);
          Js.Return (part 0);
        ])
  in
  Js.Arrow (params, Js.Block statements)

and arrow context params definition =
  let params, statements =
    invocation context ~pure:false params (fun context ->
        body context None (Control.expression definition))
  in
  Js.Arrow
    ( params,
      match statements with
      | [ Js.Return value ] -> Js.Expression value
      | statements -> Js.Block statements )

(* All paths here return from the same JavaScript function or start another
   turn of [loop]. An operand with its own exits gets its own block in
   [expression].

   An expression that comes to no more than one [return] is told apart by
   what it compiled to, not by looking through it first: looking through the
   rest of a long chain of [else if] at every step of it would take a time
   that grows with the square of its length. *)
and body context (loop : loop option) (path : Control.t) : Js.stmt list =
  match path with
  | Return { node = Handle { target; state; branches; _ }; _ } ->
      [ Js.Return (handle context ~tail:true target state branches) ]
  | Return value -> [ Js.Return (expression context value) ]
  | Call { callee; arguments; _ } ->
      [ Js.Return (call context ~tail:true (callee, arguments)) ]
  | Recur { callee; arguments; _ } -> (
      match loop with
      | Some loop ->
          let supplied = (Core.reference context.core callee).evidence in
          turn context loop (List.map (evidence context) supplied) arguments
      | None -> invalid_arg "Codegen: a loop turn outside its function")
  | Define (decl, next) ->
      let declared = declaration context decl in
      declared :: body context loop next
  | Unpack (pattern, value, next) ->
      let bound = unpack context pattern value in
      bound @ body context loop next
  | Assert { condition; message; next } ->
      let failed = Js.Unary (Js.Not, expression context condition) in
      Js.If (failed, [ Js.Throw_error message ], []) :: body context loop next
  | On_success { value; success; payload; next } ->
      let target, named = taken_apart context value in
      (* A [None] or an [Err] contains nothing of the success type. Its
         object can be passed on even when that type changes. *)
      let failed =
        Js.Binary
          (Js.StrictNotEqual, Js.Member (target, tag), Js.String success.node)
      in
      let _, names = parts context target [] [ payload ] in
      named
      @ (Js.If (failed, [ Js.Return target ], []) :: names)
      @ body context loop next
  | If (condition, then_branch, else_branch) -> (
      let condition = expression context condition in
      let when_true = body context loop then_branch in
      let when_false = body context loop else_branch in
      match (when_true, when_false) with
      | [ Js.Return when_true ], [ Js.Return when_false ] ->
          [ Js.Return (Js.Conditional (condition, when_true, when_false)) ]
      | _ -> [ Js.If (condition, when_true, when_false) ])
  | Short_circuit { left; stop_on; otherwise } -> (
      let left = expression context left in
      match body context loop otherwise with
      | [ Js.Return right ] ->
          let op = if stop_on then Js.Or else Js.And in
          [ Js.Return (Js.Binary (op, left, right)) ]
      | right ->
          let stop = [ Js.Return (Js.Bool stop_on) ] in
          let yes, no = if stop_on then (stop, right) else (right, stop) in
          [ Js.If (left, yes, no) ])
  | Match (subject, branches) ->
      let target, named = taken_apart context subject in
      (* The branches are tried in order. The type checker has made sure that
         one of them matches, so the last one is not tested. *)
      let rec chain = function
        | [] -> invalid_arg "Codegen: a match without branches"
        | (pattern, path) :: rest -> (
            let tests, names = pattern_tests context target pattern in
            let chosen = names @ body context loop path in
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

(* A call from the function to itself, as the last thing it does: the
   parameters get their next values and the next turn starts. An argument
   that passes a parameter along as it is changes nothing.

   The arguments are worked out in order and each one is assigned straight
   away, unless an argument further on still reads its parameter: then the
   value waits under a name of its own until the others are worked out. A
   parameter that is copied every turn is read from its copy, so nothing ever
   has to wait for it. *)
and turn context (loop : loop) supplied (arguments : Ast.expr list) :
    Js.stmt list =
  let changed =
    List.filter
      (fun ((slot : slot), (argument : Ast.expr)) ->
        match argument.node with
        | Var identifier -> identifier.node <> slot.parameter
        | _ -> true)
      (List.combine loop.slots arguments)
  in
  let read_later = Hashtbl.create 8 in
  let waits =
    List.fold_right
      (fun ((slot : slot), argument) waits ->
        let wait = (not slot.copied) && Hashtbl.mem read_later slot.parameter in
        note_names read_later argument;
        wait :: waits)
      changed []
  in
  let now, later =
    List.fold_left2
      (fun (now, later) ((slot : slot), argument) wait ->
        let value = expression context argument in
        if wait then
          let waiting = next_value slot.parameter in
          ( Js.Const (waiting, value) :: now,
            Js.Assign (slot.variable, Js.Ident waiting) :: later )
        else (Js.Assign (slot.variable, value) :: now, later))
      ([], []) changed waits
  in
  (* A polymorphically recursive call can swap two implementations, or
     build a new one for a bigger type. All reads use this turn's copies. *)
  let updates =
    List.filter_map
      (fun (parameter, value) ->
        if value = Js.Ident parameter then None
        else Some (Js.Assign (next_value parameter, value)))
      (List.combine loop.evidence supplied)
  in
  List.rev now @ List.rev later @ updates @ [ Js.Continue ]

(* A value that a pattern takes apart is looked at many times, so it needs a
   name: its own, or else one that the statements give it. *)
and taken_apart context (subject : Ast.expr) : Js.expr * Js.stmt list =
  let temporary () =
    incr context.temporaries;
    let name = Printf.sprintf "$m%d" !(context.temporaries) in
    (Js.Ident name, [ Js.Const (name, expression context subject) ])
  in
  match subject.node with
  | Var _ -> (
      let use = Core.reference context.core subject in
      match (use.binding.kind, use.evidence) with
      | Foreign _, _ | _, _ :: _ -> temporary ()
      | _, [] -> (reference context use.binding, []))
  | _ -> temporary ()

(* A pattern before [=] matches every value. *)
and unpack context (pattern : Ast.pattern) value =
  match pattern.node with
  | PatternConstructor (_, []) | PatternQualified (_, []) ->
      (* [Unit = …] has no parts to name, but the value is still worked out. *)
      [ Js.Evaluate (expression context value) ]
  | _ ->
      let target, named = taken_apart context value in
      let _, names = pattern_tests context target pattern in
      named @ names

and declaration context (decl : Ast.decl) : Js.stmt =
  match decl.node with
  | Value { name = { node = identifier; _ }; body = definition; _ } ->
      Js.Const (name identifier, expression context definition)
  | Function { name = token; params; body = definition; _ } -> (
      let binding = Core.binding context.core token in
      let identifier = binding.name in
      let evidence = List.map implicit_name binding.parameters in
      let variables = parameters params in
      let pure = binding.has_plain_entry in
      let path, calls =
        Control.function_body context.core ~self:binding.id definition
      in
      match calls with
      | [] ->
          let params, statements =
            invocation context ~pure (evidence @ variables) (fun context ->
                body context None path)
          in
          Js.Function (name identifier, params, statements)
      | _ ->
          (* Whether some call gives each parameter a new value, by the
             place of the parameter. *)
          let changes = Array.make (List.length params) false in
          List.iter
            (fun (call : Control.call) ->
              List.iteri
                (fun index ((param : Ast.param), (argument : Ast.expr)) ->
                  match argument.node with
                  | Var identifier when identifier.node = param.name.node -> ()
                  | _ -> changes.(index) <- true)
                (List.combine params call.arguments))
            calls;
          (* A function made in one turn can be called after the parameters
             have moved on, and it has to find them as they were. So a
             parameter that changes and that such a function reads is copied
             at the start of every turn, and the copy is what the turn reads:
             JavaScript makes a new constant each time round a loop. *)
          let captured = captured definition in
          let slots =
            List.mapi
              (fun index ((param : Ast.param), variable) ->
                let parameter = param.name.node in
                let copied =
                  changes.(index) && Hashtbl.mem captured parameter
                in
                {
                  parameter;
                  variable = (if copied then next_value parameter else variable);
                  copied;
                })
              (List.combine params variables)
          in
          let copies =
            List.filter_map
              (fun slot ->
                if slot.copied then
                  Some (Js.Const (name slot.parameter, Js.Ident slot.variable))
                else None)
              slots
          in
          let copies =
            List.map
              (fun param -> Js.Const (param, Js.Ident (next_value param)))
              evidence
            @ copies
          in
          (* A turn can change the evidence and ordinary parameters, but not the handlers. *)
          let params, statements =
            invocation context ~pure
              (List.map next_value evidence
              @ List.map (fun slot -> slot.variable) slots)
              (fun context ->
                let turn = body context (Some { slots; evidence }) path in
                [ Js.Loop (copies @ turn) ])
          in
          Js.Function (name identifier, params, statements))

(* A constructor that takes arguments is a function that builds the object. One
   that takes none is that object, built once. *)
let constructor
    ({ name = identifier; arguments; _ } : Type_checker.constructor_declaration)
    : Js.stmt =
  let built_by = (tag, Js.String identifier) in
  match arguments with
  | [] -> Js.Const (name identifier, Js.Object [ built_by ])
  | _ ->
      let fields = List.mapi (fun index _ -> field_at index) arguments in
      Js.Function
        ( name identifier,
          fields,
          [
            Js.Return
              (Js.Object
                 (built_by
                 :: List.map (fun field -> (field, Js.Ident field)) fields));
          ] )

(* The function of a constraint delegates to the implementation selected
   at its use. This is also what makes passing it as a callback ordinary. *)
let member context (decl : Ast.capability) =
  let params = parameters decl.member.params in
  (* The first operation implements the member. Any others (equality in
     Order.compare) are part of its public promise, not additional operands. *)
  let implicit =
    List.map implicit_name
      (Core.binding context.core decl.member.name).parameters
  in
  let identifier = decl.member.name.node in
  let call =
    Js.Call
      ( Js.Ident (List.hd implicit),
        List.map (fun param -> Js.Ident param) params )
  in
  Js.Function (name identifier, implicit @ params, [ Js.Return call ])

(* Most [implement] declarations are aliases. When the function needs
   different evidence, adapt it here, not in every module that uses it. *)
let provider context ((impl : Type_checker.implementation), name) =
  let parameters, fn = Core.provider context.core name in
  let params = List.map implicit_name parameters in
  let args = List.map (evidence context) fn.evidence in
  let variable x = Js.Ident x in
  let callee = reference context fn.binding in
  (* A structural tail transfer can pass an extra loop state. Don't let
     it reach a general function in place of its handlers. *)
  if fn.binding.has_plain_entry && List.map variable params = args then
    Js.Const (impl.binding, callee)
  else
    let ordinary =
      match fn.typ with
      | Arrow (params, _, _) ->
          List.mapi (fun index _ -> Printf.sprintf "$a%d" index) params
      | _ -> assert false
    in
    let call = Js.Call (callee, args @ List.map variable ordinary) in
    Js.Function (impl.binding, params @ ordinary, [ Js.Return call ])

(* An operation is an ordinary function value. Looking it up asks nothing
   of the context. Only its body looks for an answer, by the group's full
   name and the operation's place in the declaration. *)
let operations context (group : Ast.effect_decl) =
  List.map
    (fun (operation : Ast.operation) ->
      let identifier = operation.name.node in
      let key, index =
        operation_slot (Core.binding context.core operation.name)
      in
      let params = parameters operation.params in
      let arguments =
        Js.Ident handler_parameter :: Js.String key
        :: Js.Number (string_of_int index)
        :: List.map (fun param -> Js.Ident param) params
      in
      let answer = Js.Call (helper context Runtime.Perform, arguments) in
      ( identifier,
        Js.Function
          (name identifier, params @ [ handler_parameter ], [ Js.Return answer ])
      ))
    group.operations

let structural context (eq : Equality.t) =
  let a = Js.Ident "a" and b = Js.Ident "b" in
  let mismatch test = Js.If (test, [ Js.Return (Js.Bool false) ], []) in
  let loop = ref false and transfer = ref false in
  let rec fields index (plan : Equality.fields) =
    let x = Js.Member (a, field_at index)
    and y = Js.Member (b, field_at index) in
    match plan with
    | Same -> [ Js.Return (Js.Bool true) ]
    | Check (arg, rest) ->
        mismatch (Js.Unary (Js.Not, equal context arg x y))
        :: fields (index + 1) rest
    | Recur ->
        loop := true;
        [ Js.Assign ("a", x); Js.Assign ("b", y); Js.Continue ]
    | Tail ((Equal _ | Elements _) as last) ->
        [ Js.Return (equal context last x y) ]
    | Tail last ->
        (* A type argument can lead back here through another provider,
           even across a module boundary. *)
        transfer := true;
        [
          Js.Return
            (Js.Call
               ( helper context Runtime.Equal_tail,
                 [ Js.Ident "$turn"; evidence context last; x; y ] ));
        ]
  in
  let rec cases = function
    | [] -> assert false
    | [ (_, parts) ] -> fields 0 parts
    | (tag, parts) :: rest ->
        Js.If (built_by a tag, fields 0 parts, []) :: cases rest
  in
  let body = cases eq.branches in
  let body =
    match eq.branches with
    | [ _ ] -> body
    | _ ->
        mismatch
          (Js.Binary (Js.StrictNotEqual, Js.Member (a, tag), Js.Member (b, tag)))
        :: body
  in
  let params = List.map implicit_name eq.parameters @ [ "a"; "b" ] in
  Js.Function
    ( eq.instance.provider,
      (if !transfer then params @ [ "$turn" ] else params),
      if !loop then [ Js.Loop body ] else body )

(* Export public providers whether or not today's caller happens to use
   them. Emit private ones only if reached, once per definition even for
   polymorphic recursion. No inspection of any client module is needed. *)
let structural_providers (file : Type_checker.checked) =
  let available = Hashtbl.create 16 and pending = Queue.create () in
  let use id =
    match Hashtbl.find_opt available id with
    | None -> ()
    | Some eq ->
        Hashtbl.remove available id;
        Queue.add eq pending
  in
  let public = Hashtbl.create 16 in
  Option.iter
    (List.iter (fun item -> Hashtbl.add public (Ast.exposed_name item).node ()))
    file.listed;
  let exports =
    List.filter_map
      (fun (eq : Equality.t) ->
        let id = eq.instance.provider in
        Hashtbl.add available id eq;
        if Hashtbl.mem public eq.instance.head then (
          use id;
          Some (id, id))
        else None)
      file.equalities
  in
  let emit context =
    let rec drain rev =
      match Queue.take_opt pending with
      | None -> List.rev rev
      | Some eq -> drain (structural context eq :: rev)
    in
    drain []
  in
  (use, emit, exports)

(* The ES module for one file, and the modules whose ES modules it imports.
   [others] includes the indirect imports that can supply evidence. [down]
   is how many directories the ES module is written below the one that holds
   the program, which is where its imports start from. *)
let program ?(tests = []) ~(others : Type_checker.checked list) ~down
    (checked : Type_checker.checked) : Js.stmt list * string list =
  let use_provider, emit, equality_exports = structural_providers checked in
  let context =
    {
      helpers = ref [];
      own = checked.name;
      core = checked.core;
      use_provider;
      handlers = None;
      suspends = ref false;
      used = Hashtbl.create 16;
      temporaries = ref 0;
    }
  in
  let constructors =
    List.concat_map
      (fun (declaration : Type_checker.type_declaration) ->
        declaration.constructors)
      checked.type_declarations
  in
  let operations =
    List.concat_map (operations context) checked.effect_declarations
  in
  let members = List.map (member context) checked.capabilities in
  let supplied = Type_checker.providers checked in
  let bindings = List.map (provider context) supplied in
  let declarations = checked.functions @ checked.values in
  let compiled =
    List.map
      (fun decl ->
        context.temporaries := 0;
        declaration context decl)
      declarations
  in
  (* Bind a generic test at the runner's concrete types here, where even
     private implementations are visible. Keep its ordinary generic export. *)
  let test_entries =
    List.filter_map
      (fun (test : Type_checker.test) ->
        if checked.name <> Some test.suite || test.evidence = [] then None
        else
          let id = "$test$" ^ exported test.runs in
          let call =
            bind_evidence
              (Js.Ident (name test.runs))
              (List.map (evidence context) test.evidence)
          in
          Some (Js.Const (id, call), (id, exported test.runs)))
      tests
  in
  let equalities = emit context in
  (* A module of the program is imported whether the file uses it or not: its
     values are computed either way. No value of the standard library can
     stop a program, so a module of it is imported where something of it is
     used. *)
  let imported =
    List.filter_map
      (fun (import : Type_checker.import) ->
        let other =
          List.find
            (fun (other : Type_checker.checked) ->
              other.name = Some import.module_name)
            others
        in
        if other.standard && not (Hashtbl.mem context.used import.module_name)
        then None
        else Some other)
      checked.imports
  in
  (* Evidence for an opaque type can come from a module named only in the
     signature of an import. Such a module is still a dependency here. *)
  let indirect =
    List.filter
      (fun (other : Type_checker.checked) ->
        match other.name with
        | Some module_name ->
            Hashtbl.mem context.used module_name
            && not
                 (List.exists
                    (fun (direct : Type_checker.checked) ->
                      direct.name = other.name)
                    imported)
        | None -> false)
      others
  in
  let imported = imported @ indirect in
  let imports =
    match imported with
    | [] -> []
    | imported ->
        (* The way from this ES module to the directory that holds the
           program. *)
        let up =
          if down = 0 then "./"
          else String.concat "" (List.init down (fun _ -> "../"))
        in
        [
          Js.Import
            (List.map
               (fun (other : Type_checker.checked) ->
                 let module_name = Option.get other.name in
                 ( namespace module_name,
                   (* The modules of the standard library are side by side. *)
                   if checked.standard then "./" ^ module_name ^ ".mjs"
                   else up ^ module_file other ))
               imported);
        ]
  in
  (* A module exports what its header exposes, and a file without a header
     everything. *)
  let is_exposed =
    match checked.exposed with
    | None -> fun _ -> true
    | Some exposed ->
        let listed = Hashtbl.create 16 in
        List.iter
          (fun identifier -> Hashtbl.replace listed identifier ())
          exposed;
        Hashtbl.mem listed
  in
  let export ?(parameters = []) identifier =
    let owner = checked.name in
    if
      is_exposed identifier
      || (checked.standard && rational_operator owner identifier)
    then
      Some (name identifier, entry ~owner ~generic:(parameters <> []) identifier)
    else None
  in
  let binding token =
    let b = Core.binding context.core token in
    export ~parameters:b.parameters b.name
  in
  let exports =
    List.filter_map
      (fun (c : Type_checker.constructor_declaration) -> export c.name)
      constructors
    @ List.filter_map (fun (id, _) -> export id) operations
    @ List.filter_map
        (fun (c : Ast.capability) -> binding c.member.name)
        checked.capabilities
    @ List.filter_map (fun decl -> binding (Ast.decl_name decl)) declarations
  in
  let providers =
    List.filter_map
      (fun ((instance : Type_checker.implementation), _) ->
        Option.map
          (fun _ -> (instance.binding, instance.binding))
          instance.public_on)
      supplied
  in
  let exports =
    match
      exports @ providers @ equality_exports @ List.map snd test_entries
    with
    | [] -> []
    | exports -> [ Js.Export exports ]
  in
  let helpers =
    Runtime.all
    |> List.filter (fun helper -> List.mem helper !(context.helpers))
    |> List.map (fun helper -> Js.Raw (Runtime.source helper))
  in
  ( [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
    @ imports @ helpers
    @ List.map constructor constructors
    @ List.map snd operations @ members @ bindings @ equalities @ compiled
    @ List.map fst test_entries @ exports,
    List.map
      (fun (other : Type_checker.checked) -> Option.get other.name)
      imported )

type compiled = {
  entry : string;
  entry_down : int;
  modules : (string * string) list;
}

(* The ES module of each of [files] that is part of the output, in their
   order, which is the order they were checked in: the first problem reported
   is then in the first file that has one. [others] and [down] are what
   {!program} takes, the second for each file.

   A module of the standard library is part of the output only if a file that
   is part of it imports it. [roots] are the modules that the runner itself
   imports. A file comes after the modules it imports, so going from the last
   backwards meets every importer before what it imports. *)
let sources ?tests ~roots ~(others : Type_checker.checked list) ~down
    (files : Type_checker.checked list) =
  let sources =
    List.map
      (fun (file : Type_checker.checked) ->
        let statements, imported =
          program ?tests ~others ~down:(down file) file
        in
        (file, Js.to_string statements, imported))
      files
  in
  let needed = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace needed name ()) roots;
  List.fold_left
    (fun kept ((file : Type_checker.checked), source, imported) ->
      let wanted =
        (not file.standard)
        ||
        match file.name with
        | Some module_name -> Hashtbl.mem needed module_name
        | None -> false
      in
      if wanted then begin
        List.iter
          (fun module_name -> Hashtbl.replace needed module_name ())
          imported;
        (file, source) :: kept
      end
      else kept)
    [] (List.rev sources)

let compile ?tests ~entry_in_place ~roots (checked : Type_checker.program) =
  let entry_file =
    match List.rev checked.modules with
    | entry :: _ -> entry
    | [] -> invalid_arg "Codegen: a program has at least one file"
  in
  (* How far down each ES module is written. A module is where the dots
     in its name put it. The entry is where the command says, which is
     with the other modules unless it is to be in its own place too. *)
  let down (file : Type_checker.checked) =
    match file.name with
    | Some module_name
      when (not file.standard) && (file != entry_file || entry_in_place) ->
        directories module_name
    | Some _ | None -> 0
  in
  match
    List.rev
      (sources ?tests ~roots ~others:checked.modules ~down checked.modules)
  with
  | [] -> invalid_arg "Codegen: a program has at least one file"
  | (_, entry) :: others ->
      {
        entry;
        entry_down = down entry_file;
        modules =
          List.rev_map
            (fun ((file : Type_checker.checked), source) ->
              (module_file file, source))
            others;
      }

let generate_program ?(entry_in_place = false) checked =
  Diagnostics.catch (fun () -> compile ~entry_in_place ~roots:[] checked)

let stack_megabytes = 256

(* A [Cli.Failure] is an answer, not a runtime error. Use a distinct status
   between the launcher and the command so that only the former becomes
   status 1 without a second message. *)
let application_failure = 2

(* What is said of a stack that is full. *)
let too_deep = "the recursion went too deep for the JavaScript stack"

(* The launcher is a module of its own, so it shares no name with the program
   and can call Node.js by its usual names.

   The program runs on a second thread because that is the only stack whose
   size Node.js lets a program choose: its [--stack-size] flag moves the mark
   that V8 stops at and not the stack under it, so a larger value crashes the
   process where the real stack ends. A thread also parses the program on its
   own stack, which an expression nested a few thousand levels deep needs.

   A failure reaches the launcher as an [error] event, whether the program
   threw it or Node.js could not load the program at all, and running out of
   memory ends a thread with one as well, where it would abort the main
   thread with a dump. *)
let launch_worker =
  Printf.sprintf
    {|import process from "node:process";
import { Worker } from "node:worker_threads";

function launch(workerData) {
  const program = new Worker(process.argv[2], {
    workerData,
    resourceLimits: { stackSizeMb: %d },
  });
  program.on("error", failure);
  program.on("exit", (status) => {
    if (status && !process.exitCode) {
      console.error("runtime error: the program stopped before returning an answer");
      process.exitCode = 1;
    }
  });
  return program;
}

function failure(error) {
  let message = error.message;
  if (error instanceof RangeError && /call stack/.test(message)) {
    message = "%s";
  } else if (error.code === "ERR_WORKER_OUT_OF_MEMORY") {
    message = "the program ran out of memory";
  }
  console.error("runtime error: " + message);
  process.exitCode = 1;
}
|}
    stack_megabytes too_deep

let command_launcher ~listens =
  launch_worker
  ^ Printf.sprintf
      {|
// node <this file> <program> <channel or -1> [args...]
const listens = %b;
let ready = false, request = "ready";
// A process-group signal can also be forwarded by the command. Latch a
// stop during startup and allow an interrupt to supersede a drain.
function stop(message) {
  if (request === "cancel" || request === message) return;
  request = message;
  if (ready) program.postMessage(message);
}
function interrupt() {
  process.exitCode = 130;
  stop("cancel");
}
if (listens) {
  process.on("SIGINT", interrupt);
  process.on("SIGTERM", () => stop("drain"));
}
const program = launch({ channel: Number(process.argv[3]), args: process.argv.slice(4) });
program.on("message", (message) => {
  if (message === null) {
    if (!listens) process.on("SIGINT", interrupt);
    ready = true;
    program.postMessage(request);
  } else if (message.listening) {
    console.error("Listening on http://" + message.listening);
  } else {
    console.error(message);
    process.exitCode = %d;
  }
});
|}
      listens application_failure

let launcher = command_launcher ~listens:false
let server_launcher = command_launcher ~listens:true

(* A type as [$show] reads it: a string for a type that is built in, a list of
   the name and the arguments for a declared type or for a list, and for a
   parameter of the type being declared, its place among [parameters]. *)
let rec described ?(example = false) ~parameters (ty : Type_checker.ty) :
    Js.expr =
  match ty with
  | Int -> Js.String "Int"
  | Rational -> Js.String "Rational"
  | Float -> Js.String "Float"
  | String -> Js.String "String"
  | Char -> Js.String "Char"
  | Bytes -> Js.String "Bytes"
  | Named ("Bool", []) -> Js.String "Bool"
  | Function _ -> Js.String "Function"
  | Named (identifier, arguments) ->
      Js.Array
        (Js.String identifier
        :: List.map (described ~example ~parameters) arguments)
  | Variable identifier -> (
      match List.find_index (String.equal identifier) parameters with
      | Some index -> Js.Number (string_of_int index)
      | None when example ->
          (* An example has type Bool, but the equality of its operands can
             leave a parameter open. Don't invent a concrete type for it. *)
          Js.String "Unknown"
      | None -> invalid_arg "Codegen: a type variable that is not a parameter")

(* The declared types that a value of one of [types] can hold, as [$show]
   reads them, by the names that [printed] writes them with. *)
let shown_types ?(for_test = false) (printed : Type_checker.printed_type list)
    (types : Type_checker.ty list) : Js.expr =
  let hidden (ty : Type_checker.printed_type) =
    for_test && ty.test_display = By_name
  in
  let reached = Hashtbl.create 16 in
  let rec reach (ty : Type_checker.ty) =
    match ty with
    | Int | Rational | Float | String | Char | Bytes | Variable _ -> ()
    | Function (parameters, _, result) ->
        List.iter reach parameters;
        reach result
    | Named (identifier, arguments) ->
        List.iter reach arguments;
        if not (Hashtbl.mem reached identifier) then begin
          Hashtbl.replace reached identifier ();
          List.iter
            (fun (printed : Type_checker.printed_type) ->
              if printed.written = identifier && not (hidden printed) then
                List.iter
                  (fun (constructor : Type_checker.printed_constructor) ->
                    List.iter reach constructor.arguments)
                  printed.built_by)
            printed
        end
  in
  List.iter reach types;
  let constructor parameters (c : Type_checker.printed_constructor) =
    let parts = Js.Array (List.map (described ~parameters) c.arguments) in
    let names =
      match c.fields with
      | [] -> []
      | fields -> [ Js.Array (List.map (fun field -> Js.String field) fields) ]
    in
    (c.carried, Js.Array (Js.String c.written :: parts :: names))
  in
  let describe (ty : Type_checker.printed_type) =
    if not (Hashtbl.mem reached ty.written) then None
    else if hidden ty then Some (ty.written, Js.String ("<" ^ ty.written ^ ">"))
    else
      let flags =
        if for_test && ty.test_display = As_a_whole then
          [ ("$whole", Js.Bool true) ]
        else []
      in
      let constructors =
        List.map (constructor ty.type_parameters) ty.built_by
      in
      Some (ty.written, Js.Object (flags @ constructors))
  in
  Js.Object (List.filter_map describe printed)

(* The requested helpers and their dependencies, in definition order. *)
let helpers_for needs =
  let rec with_required needed helper =
    if List.mem helper needed then needed
    else
      List.fold_left with_required (helper :: needed) (Runtime.requires helper)
  in
  let needed = List.fold_left with_required [] needs in
  List.filter (fun helper -> List.mem helper needed) Runtime.all

let helper_sources helpers =
  List.map (fun helper -> Js.Raw (Runtime.source helper)) helpers

(* What the runner calls the ES module of the entry. *)
let entry_namespace = "$entry"

let print_main ~entry (checked : Type_checker.program) =
  let main_type =
    match List.rev checked.modules with
    | { main_type = Some main_type; _ } :: _ -> main_type
    | _ -> invalid_arg "Codegen: the entry has no main to print"
  in
  let main = Js.Member (Js.Ident entry_namespace, "main") in
  let number helper =
    (Js.Call (Js.Ident (Runtime.name helper), [ main ]), [ helper ])
  in
  (* A [main] that is a [String] is what the program has to say, so the text
     itself is printed. Anything else is printed the way it is written, a
     string inside it included, and a [Char] on its own as well. Printing a
     [Rational] or [Float], on its own or inside another value, uses the
     same helper as its [to_string]. *)
  let printed, needs =
    match main_type with
    | Int -> (Js.Call (Js.Ident "String", [ main ]), [])
    | Named ("Bool", []) ->
        (Js.Conditional (main, Js.String "True", Js.String "False"), [])
    | Rational -> number Rational_to_string
    | Float -> number Float_to_string
    | String -> (main, [])
    | (Named _ | Char | Bytes) as ty ->
        ( Js.Call
            ( Js.Ident (Runtime.name Runtime.Show),
              [
                main;
                described ~parameters:[] ty;
                shown_types checked.printed [ ty ];
              ] ),
          [ Runtime.Show ] )
    | Function _ -> invalid_arg "Codegen: main cannot be a function"
    | Variable _ -> invalid_arg "Codegen: the type of main is not known"
  in
  Js.to_string
    ([
       Js.Comment
         "Prints the `main` of a program that the Midnite compiler made.";
       Js.Import [ (entry_namespace, "./" ^ entry) ];
     ]
    @ helper_sources (helpers_for needs)
    @ [
        Js.Evaluate
          (Js.Call (Js.Member (Js.Ident "console", "log"), [ printed ]));
      ])

(* A host handler, like any other, answers a whole group. A test compares
   the order here with the order of the operations in the library. *)
type provider = {
  library : string list;
  answers : (string * Runtime.helper) list;
}

let providers =
  [
    ("Task.Concurrent", { library = []; answers = [] });
    ( "Http.Server.Listen",
      {
        library = [ "Http"; "Http.Server"; "Option"; "Pair"; "Result"; "Unit" ];
        answers = [];
      } );
    ( "Task.Wait",
      { library = [ "Unit" ]; answers = [ ("sleep", Runtime.Sleep) ] } );
    ( "Cli.Arguments",
      { library = []; answers = [ ("arguments", Runtime.Arguments) ] } );
    ("Clock.Read", { library = []; answers = [ ("now", Runtime.Now) ] });
    ( "Console.Read",
      {
        library = [ "Console"; "Result" ];
        answers = [ ("read_line", Runtime.Line_reader) ];
      } );
    ( "Console.Write",
      {
        library = [ "Console"; "Result"; "Unit" ];
        answers = [ ("write_line", Runtime.Write_line) ];
      } );
    ( "Env.Read",
      { library = [ "Env"; "Result" ]; answers = [ ("get", Runtime.Env_get) ] }
    );
    ( "File.Inspect",
      {
        library = [ "File"; "Result" ];
        answers = [ ("kind", Runtime.File_kind) ];
      } );
    ( "File.Read",
      {
        library = [ "File"; "Result" ];
        answers = [ ("list", Runtime.File_list); ("read", Runtime.File_read) ];
      } );
    ( "File.Write",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("write", Runtime.File_write) ];
      } );
    ( "File.Create",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("create", Runtime.File_create) ];
      } );
    ( "File.Publish",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("publish", Runtime.File_publish) ];
      } );
  ]

let provided =
  List.map
    (fun (name, provider) -> (name, List.map fst provider.answers))
    providers

(* Invoke through the library, not by looking inside its private [Program].
   The runner signals when it can take an interrupt. The launcher reports
   bound endpoints and the text of a [Cli.Failure]. *)
let run_main ~entry (action : Type_checker.action) =
  let supply (group, written) =
    match List.assoc_opt group providers with
    | Some provider -> (group, provider)
    | None ->
        Diagnostics.fail action.main_at
          ~hint:
            (Printf.sprintf
               "answer the operations of `%s` with a `handle` inside the action"
               written)
          (Printf.sprintf
             "the action in `main` needs `%s`, which `midnite run` does not \
              provide"
             written)
  in
  let selected = List.map supply action.requires in
  let roots =
    "Cli"
    :: (List.concat_map (fun (_, provider) -> provider.library) selected
       |> List.sort_uniq String.compare)
  in
  (* Listen exposes no operations. Its one host slot can only be called by
     the library's [prepare], which receives no application callback. *)
  let slots (name, provider) =
    if name = "Http.Server.Listen" then [ Runtime.Listen ]
    else List.map snd provider.answers
  in
  let helpers =
    let answers = List.concat_map slots selected in
    if selected = [] then [] else helpers_for (Runtime.Run :: answers)
  in
  let imports =
    let needs helper = List.mem helper helpers in
    let input = needs Runtime.Line_reader in
    (if input || needs Runtime.Write_line then [ ("$fs", "node:fs") ] else [])
    @ (if input then [ ("$tty", "node:tty") ] else [])
    @ (if input || needs Runtime.Host_request then [ ("$net", "node:net") ]
       else [])
    @ List.map (fun name -> (namespace name, "./" ^ standard_file name)) roots
  in
  let frame =
    let group (name, provider) =
      let answer helper =
        let value = Js.Ident (Runtime.name helper) in
        (* A fresh input buffer for this handler, not for each read. *)
        match helper with
        | Runtime.Line_reader -> Js.Call (value, [])
        | _ -> value
      in
      (name, Js.Array (List.map answer (slots (name, provider))))
    in
    match selected with
    | [] -> []
    | _ -> [ Js.Object [ ("groups", Js.Object (List.map group selected)) ] ]
  in
  let main = Js.Member (Js.Ident entry_namespace, "main") in
  let run = Js.Member (Js.Ident (namespace "Cli"), "run") in
  let call = Js.Call (run, main :: frame) in
  let answer =
    if selected = [] then call
    else
      Js.Await
        (Js.Call
           ( Js.Ident (Runtime.name Runtime.Run),
             Js.Arrow ([], Js.Expression call)
             ::
             (if List.mem Runtime.Listen helpers then
                [ Js.Ident "$manageListeners" ]
              else []) ))
  in
  let exit = Js.Ident "$exit" in
  let port = Js.Member (Js.Ident "$worker", "parentPort") in
  let report = Js.Member (port, "postMessage") in
  ( roots,
    Js.to_string
      ([
         Js.Comment "Runs the command-line program in `main`.";
         Js.Import
           ((entry_namespace, "./" ^ entry)
           :: ("$worker", "node:worker_threads")
           :: imports);
       ]
      @ helper_sources helpers
      @ [
          Js.Const ("$exit", answer);
          Js.If
            ( built_by exit "Failure",
              [
                Js.Evaluate (Js.Call (report, [ Js.Member (exit, field_at 0) ]));
              ],
              [] );
        ]) )

let generate_run ~entry (checked : Type_checker.program) =
  Diagnostics.catch (fun () ->
      let roots, runner =
        match checked.action with
        | None -> ([], print_main ~entry checked)
        | Some action -> run_main ~entry action
      in
      (compile ~entry_in_place:false ~roots checked, runner))

type runnable = {
  launcher : string;
  worker : string;
  files : (string * string) list;
}

type checks = { runner : string; modules : (string * string) list }

(* No commands or host requests here. A worker can ask for its module cache
   to be released by sending the index of the first entry it hasn't run. *)
let checks_launcher =
  launch_worker
  ^ {|
let next = 0;
while (next !== null && !process.exitCode) {
  const worker = launch(next);
  next = null;
  worker.once("message", index => { next = index; });
  await new Promise(resolve => worker.once("exit", resolve));
}
|}

(* Node caches modules by URL. Give every entry its own directory, even
   when the generated sources happen to agree. Import each runner only
   after the previous one finishes: a later initialiser must not run first. *)
let sequence (batches : checks list) =
  let entry = "midnite-checks.mjs" in
  let files index batch =
    let prefix = string_of_int index ^ "/" in
    List.map
      (fun (name, source) -> (prefix ^ name, source))
      ((entry, batch.runner) :: batch.modules)
  in
  let worker =
    Printf.sprintf
      {|// Run independent entries in order, each with its own module graph.
import { memoryUsage, stdout } from "node:process";
import { parentPort, workerData as first } from "node:worker_threads";

// Cached modules retain top-level fixtures. Give a growing heap back
// before loading another entry, never in the middle of a report.
const limit = memoryUsage().heapUsed + 16 * 1024 * 1024;
for (let index = first; index < %d; index++) {
  if (index > first && memoryUsage().heapUsed > limit) {
    parentPort.postMessage(index);
    break;
  }
  console.log("batch\t" + index);
  await import(`./${index}/%s`);
  // The next entry might never yield. Drain the worker's output first.
  await new Promise(resolve => stdout.write("\n", resolve));
}
|}
      (List.length batches) entry
  in
  {
    launcher = checks_launcher;
    worker;
    files = List.concat (List.mapi files batches);
  }

(* Where the ES module of the examples of [module_name] goes. A module of a
   program is written under a name with no dot in it, [Shape.mjs], so this is
   the file of none. *)
let examples_file module_name = module_name ^ ".examples.mjs"

(* Report even a pass: a missing line must never count as a success. Catch
   failures of the case, not errors in the runner's own reporting. Render
   even a test's message as a literal, so no tab or newline can introduce a
   field or a record. *)
let run_checks =
  Printf.sprintf
    {|function $run_checks(cases, evaluate, report) {
  for (const [index, item] of cases.entries()) {
    let answer;
    try {
      answer = evaluate(item);
    } catch (error) {
      const why = error instanceof RangeError && /call stack/.test(error.message)
        ? "%s"
        : String(error instanceof Error ? error.message : error).replace(/\s+/g, " ");
      console.log([index, "stopped", why].join("\t"));
      continue;
    }
    console.log([index, ...report(answer, item)].join("\t"));
  }
}
|}
    too_deep

let run_tests =
  {|$run_checks($tests, ([test]) => test(), (check, [, type]) => {
  switch (check.$) {
    case "Pass": return ["pass"];
    case "Fail": return ["fail", $excerpt(check.$0)];
    case "Different": return ["different", ...$difference(check.$0, check.$1, type, $types)];
  }
  throw new Error("invalid Test.Check");
});
|}

let generate_tests (checked : Type_checker.program)
    (tests : Type_checker.test list) =
  Diagnostics.catch (fun () ->
      let entry = module_file (List.hd (List.rev checked.modules)) in
      let compiled = compile ~tests ~entry_in_place:true ~roots:[] checked in
      let payloads =
        List.map (fun (test : Type_checker.test) -> test.payload) tests
      in
      let case (test : Type_checker.test) =
        Js.Array
          [
            Js.Member (Js.Ident entry_namespace, exported test.runs);
            described ~parameters:[] test.payload;
          ]
      in
      let runner =
        Js.to_string
          ([
             Js.Comment "Runs a test suite that the Midnite compiler made.";
             Js.Import [ (entry_namespace, "./" ^ entry) ];
           ]
          @ helper_sources (helpers_for [ Runtime.Difference ])
          @ [
              Js.Raw run_checks;
              Js.Const
                ("$types", shown_types ~for_test:true checked.printed payloads);
              Js.Const ("$tests", Js.Array (List.map case tests));
              Js.Raw run_tests;
            ])
      in
      { runner; modules = (entry, compiled.entry) :: compiled.modules })

let run_examples =
  {|$run_checks($examples, ([first, second, equal]) => {
  const left = first();
  if (!second) return left;
  const right = second();
  return equal(left, right) ? true : [left, right];
}, (answer, [, , , type, types]) => {
  if (answer === true) return ["pass"];
  if (answer === false) return ["false"];
  return ["different", ...$difference(answer[0], answer[1], type, types)];
});
|}

let examples_runner (examples : Type_checker.examples list) =
  let numbered =
    List.mapi
      (fun index (examples : Type_checker.examples) ->
        ( Printf.sprintf "$examples%d" (index + 1),
          Printf.sprintf "$types%d" (index + 1),
          examples ))
      examples
  in
  let compared (examples : Type_checker.examples) =
    List.filter_map
      (fun (example : Type_checker.example) ->
        match example.check with
        | Is_true _ -> None
        | Are_equal { compared; _ } -> Some compared)
      examples.each
  in
  Js.to_string
    ([
       Js.Comment
         "Runs the examples of a program that the Midnite compiler made.";
       Js.Import
         (List.map
            (fun (namespace, _, (examples : Type_checker.examples)) ->
              (namespace, "./" ^ examples_file examples.of_module))
            numbered);
     ]
    @ helper_sources (helpers_for [ Runtime.Difference ])
    @ [ Js.Raw run_checks ]
    (* The types that the sides of the examples of a module are made of, by
       the names that those examples write them with. *)
    @ List.filter_map
        (fun (_, types, (examples : Type_checker.examples)) ->
          match compared examples with
          | [] -> None
          | compared ->
              Some
                (Js.Const
                   (types, shown_types ~for_test:true examples.printed compared)))
        numbered
    @ [
        Js.Const
          ( "$examples",
            Js.Array
              (List.concat_map
                 (fun (namespace, types, (examples : Type_checker.examples)) ->
                   let from name = Js.Member (Js.Ident namespace, name) in
                   List.map
                     (fun (example : Type_checker.example) ->
                       match example.check with
                       | Is_true name -> Js.Array [ from name ]
                       | Are_equal { left; right; equal; compared } ->
                           Js.Array
                             [
                               from left;
                               from right;
                               from equal;
                               described ~example:true ~parameters:[] compared;
                               Js.Ident types;
                             ])
                     examples.each)
                 numbered) );
        Js.Raw run_examples;
      ])

let generate_examples (checked : Type_checker.program)
    (examples : Type_checker.examples list) =
  Diagnostics.catch (fun () ->
      (* A script is no part of this: no example sees it. *)
      let modules =
        List.filter
          (fun (file : Type_checker.checked) -> file.name <> None)
          checked.modules
      in
      let down (file : Type_checker.checked) =
        match file.name with
        | Some module_name when not file.standard -> directories module_name
        | Some _ | None -> 0
      in
      let files =
        List.map
          (fun (examples : Type_checker.examples) -> examples.file)
          examples
      in
      {
        runner = examples_runner examples;
        modules =
          List.map
            (fun ((file : Type_checker.checked), source) ->
              match
                List.find_opt
                  (fun (examples : Type_checker.examples) ->
                    examples.file == file)
                  examples
              with
              | Some examples -> (examples_file examples.of_module, source)
              | None -> (module_file file, source))
            (sources ~roots:[] ~others:modules ~down (modules @ files));
      })
