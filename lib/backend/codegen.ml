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

(* A function that calls itself as the last thing it does is compiled to a
   loop: the call gives the parameters their next values and starts the next
   turn, so the recursion takes no stack however long it goes on. *)
type loop = {
  callee : string;  (** The function, under its Midnite name. *)
  slots : slot list;  (** One for each parameter, in order. *)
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

(* The arguments of each call that [expr], whose value is returned, makes to
   [callee] as the last thing it does. Shadowing is not allowed, so the name
   can only mean the function. The right side of [and] and of [or] is such a
   place too: once it is reached, its value is the value of the whole. *)
let rec tail_calls callee (expr : Ast.expr) : Ast.expr list list =
  match expr.node with
  | Call ({ node = Var identifier; _ }, arguments) when identifier = callee ->
      [ arguments ]
  | If (_, then_branch, else_branch) ->
      tail_calls callee then_branch @ tail_calls callee else_branch
  | Let (_, rest) -> tail_calls callee rest
  | Match { branches; _ } ->
      List.concat_map
        (fun (branch : Ast.branch) -> tail_calls callee branch.body)
        branches
  | Binary ((And | Or), _, right) -> tail_calls callee right
  | _ -> []

(* Add every name that [expr] mentions to [names]. *)
let rec note_names names (expr : Ast.expr) =
  match expr.node with
  | Var identifier -> Hashtbl.replace names identifier ()
  | _ -> List.iter (note_names names) (Ast.children expr)

(* The names that [expr] mentions inside an [fn] or a local [fun]: what a
   function made while [expr] is worked out can still read afterwards. *)
let captured (expr : Ast.expr) =
  let names = Hashtbl.create 16 in
  let rec outside (expr : Ast.expr) =
    match expr.node with
    | Lambda (_, definition) -> note_names names definition
    | Let (declarations, rest) ->
        List.iter
          (fun (decl : Ast.decl) ->
            match decl.node with
            | Function { body; _ } -> note_names names body
            | Value { body; _ } -> outside body)
          declarations;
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
      Js.Call (Js.Arrow ([], Js.Block (body context None expr)), [])
  | Lambda (params, definition) ->
      Js.Arrow
        ( parameters params,
          match body context None definition with
          | [ Js.Return value ] -> Js.Expression value
          | statements -> Js.Block statements )

(* Compile an expression whose value is returned: the body of a function, or
   of an arrow function with a block for a body. [loop] is the function that
   [expr] is the body of, when that function is compiled to a loop.

   An expression that comes to no more than one [return] is told apart by
   what it compiled to, not by looking through it first: looking through the
   rest of a long chain of [else if] at every step of it would take a time
   that grows with the square of its length. *)
and body context (loop : loop option) (expr : Ast.expr) : Js.stmt list =
  match (expr.node, loop) with
  | Call ({ node = Var identifier; _ }, arguments), Some loop
    when identifier = loop.callee ->
      turn context loop arguments
  | Let (declarations, rest), _ ->
      let declared = List.map (declaration context) declarations in
      declared @ body context loop rest
  | If (condition, then_branch, else_branch), _ -> (
      let condition = expression context condition in
      let when_true = body context loop then_branch in
      let when_false = body context loop else_branch in
      match (when_true, when_false) with
      | [ Js.Return when_true ], [ Js.Return when_false ] ->
          [ Js.Return (Js.Conditional (condition, when_true, when_false)) ]
      | _ -> [ Js.If (condition, when_true, when_false) ])
  | Binary (((And | Or) as op), left, right), _ -> (
      (* The right side is only worked out when the left side does not
         settle the answer, so statements on that side go in a branch. *)
      let left = expression context left in
      match (op, body context loop right) with
      | And, [ Js.Return right ] ->
          [ Js.Return (Js.Binary (Js.And, left, right)) ]
      | _, [ Js.Return right ] -> [ Js.Return (Js.Binary (Js.Or, left, right)) ]
      | And, otherwise ->
          [ Js.If (left, otherwise, [ Js.Return (Js.Bool false) ]) ]
      | _, otherwise ->
          [ Js.If (left, [ Js.Return (Js.Bool true) ], otherwise) ])
  | Match { subject; branches; _ }, _ ->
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
            let chosen = names @ body context loop branch.body in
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

(* A call from the function to itself, as the last thing it does: the
   parameters get their next values and the next turn starts. An argument
   that passes a parameter along as it is changes nothing.

   The arguments are worked out in order and each one is assigned straight
   away, unless an argument further on still reads its parameter: then the
   value waits under a name of its own until the others are worked out. A
   parameter that is copied every turn is read from its copy, so nothing ever
   has to wait for it. *)
and turn context (loop : loop) (arguments : Ast.expr list) : Js.stmt list =
  let changed =
    List.filter
      (fun ((slot : slot), (argument : Ast.expr)) ->
        match argument.node with
        | Var identifier -> identifier <> slot.parameter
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
  List.rev now @ List.rev later @ [ Js.Continue ]

and declaration context (decl : Ast.decl) : Js.stmt =
  match decl.node with
  | Value { name = { node = identifier; _ }; body = definition; _ } ->
      Js.Const (name identifier, expression context definition)
  | Function { name = { node = identifier; _ }; params; body = definition; _ }
    -> (
      let variables = parameters params in
      match tail_calls identifier definition with
      | [] ->
          Js.Function (name identifier, variables, body context None definition)
      | calls ->
          (* Whether some call gives each parameter a new value, by the
             place of the parameter. *)
          let changes = Array.make (List.length params) false in
          List.iter
            (fun arguments ->
              List.iteri
                (fun index ((param : Ast.param), (argument : Ast.expr)) ->
                  match argument.node with
                  | Var identifier when identifier = param.name.node -> ()
                  | _ -> changes.(index) <- true)
                (List.combine params arguments))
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
          Js.Function
            ( name identifier,
              List.map (fun slot -> slot.variable) slots,
              [
                Js.Loop
                  (copies
                  @ body context
                      (Some { callee = identifier; slots })
                      definition);
              ] ))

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

(* Node.js glue around the module.

   The glue shares a scope with the program, and a top-level Midnite name can
   spell any lowercase JavaScript global: a value named [console] replaces the
   real one for the whole script. So the glue reaches Node.js only through
   names that start with [$], which cannot appear in a Midnite name. The
   capitalised globals it uses, such as [String], could only be taken by a
   constructor, and {!Js.reserved} has a constructor of such a name compiled
   under another one. *)
let runner_prelude = {|import $console from "node:console";
|}

let stack_megabytes = 256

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
let launcher =
  Printf.sprintf
    {|// Runs a program that the Midnite compiler made: node <this file> <program>
import process from "node:process";
import { Worker } from "node:worker_threads";

const program = new Worker(process.argv[2], {
  resourceLimits: { stackSizeMb: %d },
});

program.on("error", (error) => {
  let message = error.message;
  if (error instanceof RangeError && /call stack/.test(message)) {
    message = "the recursion went too deep for the JavaScript stack";
  } else if (error.code === "ERR_WORKER_OUT_OF_MEMORY") {
    message = "the program ran out of memory";
  }
  console.error("runtime error: " + message);
  process.exitCode = 1;
});
|}
    stack_megabytes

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
