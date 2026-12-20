open Common
open Frontend
open Semantics

(* The largest integer a JavaScript number represents exactly: 2^53 - 1. *)
let max_safe_integer = 9007199254740991L

(* A call to a foreign function is written in place. A known pure call
   needs no handlers. Everything else, including an indirect call, can take
   the caller's handlers after the ordinary arguments. *)
type implementation =
  | Foreign of string * int * bool
      (** Name, arity, needs the caller's handlers. *)
  | Operation of string * int  (** The defining group and the slot in it. *)
  | Pure
  | General

module Groups = Map.Make (String)

let handler_parameter = "$handlers"
let state_parameter = "$state"

type context = {
  helpers : Runtime.helper list ref;
      (** The runtime helpers the program needs. *)
  structural : (int * int, unit) Hashtbl.t;
      (** Where the [==] and [/=] expressions that compare values of a declared
          type start and stop in the source. *)
  by_characters : (int * int, unit) Hashtbl.t;
      (** The same for the [<], [<=], [>] and [>=] expressions that can compare
          two [String]s. *)
  alone : (string, unit) Hashtbl.t;
      (** The constructors that are the only one of their type. A value of such
          a type needs no test to know how it was built. A constructor of this
          file is here by its name, and one of another module with the module in
          front: [Shape.Circle]. *)
  fields : (string, string list) Hashtbl.t;
      (** The names of the data of each constructor that names it, in order,
          under the same names as in {!field-alone}. *)
  reads : (int * int, int) Hashtbl.t;
      (** Where the name of each field that is read with a dot starts and stops
          in the source, with the place of that field in the data of its
          constructor. *)
  elsewhere : (string, string) Hashtbl.t;
      (** The names that the file writes on their own and that another module
          declares, each with that module: what its imports list. *)
  called : (string, string) Hashtbl.t;
      (** The modules that the file imports, by what it calls them: the name
          that an [as] gives one, and otherwise its own. *)
  own : string option;  (** The module that the file is, if it has a header. *)
  implementations : (string, implementation) Hashtbl.t;
      (** Known calls by the name in the defining module, [Float.round]. *)
  handlers : bool ref option;
      (** [None] at top level and in a known pure invocation. Otherwise the flag
          says whether this body has used its handler parameter. *)
  suspends : bool ref;
      (** Whether the current block has to keep a continuation for a call. *)
  used : (string, unit) Hashtbl.t;
      (** The modules whose ES module the file reaches into. *)
  temporaries : int ref;
      (** How many names have been made up in the declaration being compiled. *)
  sites : (Location.t, int * Type_checker.site) Hashtbl.t option;
      (** Only in a test or example: the expressions that can decide it. *)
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

(* The module that the file means by [qualifier], which is what it writes in
   front of a name of that module. *)
let module_called context qualifier =
  Option.value (Hashtbl.find_opt context.called qualifier) ~default:qualifier

(* Something that [module_name] exports, by its Midnite name. *)
let exported_by context module_name identifier =
  Hashtbl.replace context.used module_name ();
  Js.Member (Js.Ident (namespace module_name), exported identifier)

(* A top-level name of the file or of a module it imports, as the file writes
   it on its own. *)
let reference context identifier =
  match Hashtbl.find_opt context.elsewhere identifier with
  | Some module_name -> exported_by context module_name identifier
  | None -> Js.Ident (name identifier)

(* The name of a constructor in {!field-alone}. *)
let constructor_key context identifier =
  match Hashtbl.find_opt context.elsewhere identifier with
  | Some module_name -> module_name ^ "." ^ identifier
  | None -> identifier

(* A value of a declared type is an object: its constructor under [$], and the
   arguments of that constructor under [$0], [$1] and so on. A list is one of
   those, built by the two constructors that {!Semantics.Coverage} names. *)
let tag = "$"
let field_at index = Printf.sprintf "$%d" index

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

(* A [Float] literal. The lexer takes none that is not a number a [Float]
   holds, so [value] is never infinite. *)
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

(* What a call to each foreign function of the standard library compiles to,
   by the module and the name of the function. The code is written in place
   rather than called by name. *)
let foreign_calls : (string * (context -> Js.expr list -> Js.expr)) list =
  let whole math_function context arguments =
    Js.Call
      ( helper context Runtime.To_int,
        [ Js.Call (Js.Member (Js.Ident "Math", math_function), arguments) ] )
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
  [
    ("Task.together", runtime Together);
    ("Task.map", runtime Map_jobs);
    ("Task.race", runtime Race);
    ("Task.pause", runtime Pause);
    ("Task.delay", runtime Delay);
    ("Task.ensure", runtime Ensure);
    ("Task.schedule", runtime Schedule);
    ( "Int.to_float",
      fun _ arguments ->
        match arguments with
        | [ int ] ->
            (* Every Int is already a JavaScript number. Adding zero only turns
               the negative zero that Int arithmetic can produce into a plain
               zero. *)
            Js.Binary (Js.Add, int, Js.Number "0")
        | _ -> invalid_arg "Codegen: Int.to_float takes one argument" );
    ( "Int.to_string",
      (* The digits of a whole number, and [0] for the negative zero that Int
         arithmetic can produce. *)
      fun _ arguments -> Js.Call (Js.Ident "String", arguments) );
    ( "Int.as_char",
      fun _ arguments ->
        match arguments with
        | [ number ] ->
            (* A Char is the number of its character already. *)
            number
        | _ -> invalid_arg "Codegen: Int.as_char takes one argument" );
    ( "Char.to_int",
      fun _ arguments ->
        match arguments with
        | [ char ] -> char
        | _ -> invalid_arg "Codegen: Char.to_int takes one argument" );
    ( "Char.to_string",
      fun _ arguments ->
        Js.Call (Js.Member (Js.Ident "String", "fromCodePoint"), arguments) );
    ( "Float.round",
      fun context arguments -> Js.Call (helper context Runtime.Round, arguments)
    );
    ("Float.floor", whole "floor");
    ("Float.ceiling", whole "ceil");
    ("Float.truncate", whole "trunc");
    ( "Float.to_string",
      fun context arguments ->
        Js.Call (helper context Runtime.Float_to_string, arguments) );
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
    (* A text is read as a number by JavaScript's own [Number], once it is
       known to write one: [Number] takes more than Midnite does. *)
    ( "String.int?",
      fun context arguments -> Js.Call (helper context Runtime.Is_int, arguments)
    );
    ( "String.as_int",
      fun _ arguments ->
        (* Adding zero turns the negative zero that ["-0"] reads as into a
           plain zero. *)
        Js.Binary (Js.Add, Js.Call (Js.Ident "Number", arguments), Js.Number "0")
    );
    ( "String.float?",
      fun context arguments ->
        Js.Call (helper context Runtime.Is_float, arguments) );
    ( "String.as_float",
      fun _ arguments -> Js.Call (Js.Ident "Number", arguments) );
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

let implemented = List.map fst foreign_calls

(* Only the entry can be a script. A group declared there has a bare name,
   distinct from every group's qualified name in the other modules. *)
let qualified owner identifier =
  match owner with
  | None -> identifier
  | Some module_name -> module_name ^ "." ^ identifier

(* Only the outer arrow matters. A pure function can return a function that
   needs handlers, and a generic [uses e] can stand for a nonempty set even
   in a module that declares no operations. *)
let implementations files =
  let known = Hashtbl.create 64 in
  List.iter
    (fun (file : Type_checker.checked) ->
      let key = qualified file.name in
      List.iter
        (function
          | identifier, Type_checker.Function (_, [], _) ->
              Hashtbl.replace known (key identifier) Pure
          | _ -> ())
        file.types;
      List.iter
        (fun (foreign : Ast.foreign_decl) ->
          let name = key foreign.name.node in
          Hashtbl.replace known name
            (Foreign (name, List.length foreign.params, foreign.uses <> [])))
        file.foreign;
      List.iter
        (fun (group : Ast.effect_decl) ->
          let group_name = key group.name.node in
          List.iteri
            (fun index (op : Ast.operation) ->
              Hashtbl.replace known (key op.name.node)
                (Operation (group_name, index)))
            group.operations)
        file.effect_declarations)
    files;
  known

let known context owner identifier =
  Option.value ~default:General
    (Hashtbl.find_opt context.implementations (qualified owner identifier))

let implementation context (expr : Ast.expr) =
  match expr.node with
  | Constructor _ | QualifiedConstructor _ -> Pure
  | QualifiedVar { qualifier; name } ->
      known context (Some (module_called context qualifier.node)) name.node
  | Var identifier ->
      let owner =
        match Hashtbl.find_opt context.elsewhere identifier with
        | Some _ as imported -> imported
        | None -> context.own
      in
      known context owner identifier
  | _ -> General

let foreign_function context expr =
  match implementation context expr with
  | Foreign (key, arity, general) -> Some (key, arity, general)
  | Pure | Operation _ | General -> None

(* An operation and every handler that answers it must agree on this
   address, regardless of how each import writes the name. *)
let operation_slot = function
  | Operation (group, index) -> (group, index)
  | _ -> invalid_arg "Codegen: an operation without its group"

let foreign_call context key arguments : Js.expr =
  match List.assoc_opt key foreign_calls with
  | Some compile -> compile context arguments
  | None ->
      invalid_arg
        (Printf.sprintf "Codegen: the foreign function %s has no code" key)

(* A foreign function used as a value. It has no JavaScript function of its
   own to refer to, so one is written on the spot around the code that a call
   compiles to. *)
let foreign_value context (key, arity, general) : Js.expr =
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
        (foreign_call context key
           (List.map (fun parameter -> Js.Ident parameter) parameters)) )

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

(* What [expr] calls and what it passes, in order, if it is a call. The value
   before a [|>] is the first argument of the call on its right, and that is
   all there is to a pipe here. *)
let called (expr : Ast.expr) : (Ast.expr * Ast.expr list) option =
  match expr.node with
  | Call (callee, arguments) ->
      Some (callee, List.map Ast.argument_value arguments)
  | Pipe { value; callee; arguments; _ } ->
      Some (callee, value :: List.map Ast.argument_value arguments)
  | _ -> None

(* The arguments of the call that [expr] makes to the function [callee] under
   its own name, if it is such a call. Shadowing is not allowed, so the name
   can only mean the function. *)
let calls callee (expr : Ast.expr) : Ast.expr list option =
  match called expr with
  | Some ({ node = Var identifier; _ }, arguments) when identifier = callee ->
      Some arguments
  | _ -> None

(* The arguments of each call that [expr], whose value is returned, makes to
   [callee] as the last thing it does. The right side of [and] and of [or] is
   such a place too: once it is reached, its value is the value of the
   whole. *)
let rec tail_calls callee (expr : Ast.expr) : Ast.expr list list =
  match (calls callee expr, expr.node) with
  | Some arguments, _ -> [ arguments ]
  | None, If (_, then_branch, else_branch) ->
      tail_calls callee then_branch @ tail_calls callee else_branch
  | None, Let (_, rest) -> tail_calls callee rest
  | None, Match { branches; _ } ->
      List.concat_map
        (fun (branch : Ast.branch) -> tail_calls callee branch.body)
        branches
  | None, Binary ((And | Or), _, right) -> tail_calls callee right
  | None, _ -> []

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
  | PatternName identifier -> ([], [ Js.Const (name identifier, target) ])
  | PatternInt n ->
      ([ Js.Binary (Js.StrictEqual, target, integer pattern.location n) ], [])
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
  | PatternConstructor (constructor, arguments) ->
      constructed context target
        (if Hashtbl.mem context.alone (constructor_key context constructor.node)
         then []
         else [ built_by target constructor.node ])
        arguments
  | PatternQualified (constructor, arguments) ->
      (* A value carries the name its constructor has in its own module. *)
      constructed context target
        (if
           Hashtbl.mem context.alone
             (module_called context constructor.qualifier.node
             ^ "." ^ constructor.name.node)
         then []
         else [ built_by target constructor.name.node ])
        arguments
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

(* Whether or not a test keeps the operands, the operation on the two
   values is the same, including structural equality and text ordering. *)
let binary context (at : Location.t) op left right =
  let span = (at.span.start, at.span.stop) in
  let apply left right =
    match binary_op op with
    | Operator op -> Js.Binary (op, left, right)
    | Helper wanted -> Js.Call (helper context wanted, [ left; right ])
  in
  match op with
  | (Eq | NotEq) when Hashtbl.mem context.structural span ->
      let equal = Js.Call (helper context Runtime.Equal, [ left; right ]) in
      if op = Eq then equal else Js.Unary (Js.Not, equal)
  | (Lt | LtEq | Gt | GtEq) when Hashtbl.mem context.by_characters span ->
      (* JavaScript orders two strings by their UTF-16 units, not by
         characters. Ask the operator about the sign of the answer. *)
      apply
        (Js.Call (helper context Runtime.Compare, [ left; right ]))
        (Js.Number "0")
  | _ -> apply left right

let site context (expr : Ast.expr) =
  match context.sites with
  | None -> None
  | Some sites -> Hashtbl.find_opt sites expr.location

(* [$at] marks the site before the operands are evaluated. Its result takes
   the values in their usual order, applies the compiled comparison once,
   and keeps the values if it is false. A predicate just gives its Bool. *)
let rec expression context (expr : Ast.expr) : Js.expr =
  match site context expr with
  | None -> ordinary context expr
  | Some (index, site) ->
      let record =
        Js.Call (Js.Ident "$at", [ Js.Number (string_of_int index) ])
      in
      let arguments =
        match (site.comparison, expr.node) with
        | Some (op, _), Binary (_, left, right) ->
            let compare =
              binary context expr.location op (Js.Ident "$left")
                (Js.Ident "$right")
            in
            [
              expression context left;
              expression context right;
              Js.Arrow ([ "$left"; "$right" ], Js.Expression compare);
            ]
        | _ -> [ ordinary context expr ]
      in
      Js.Call (record, arguments)

and ordinary context (expr : Ast.expr) : Js.expr =
  match expr.node with
  | Int n -> integer expr.location n
  | Char character ->
      (* A [Char] is the number of its character. *)
      Js.Number (string_of_int (Uchar.to_int character))
  | QualifiedVar { qualifier; name } -> (
      match foreign_function context expr with
      | Some foreign -> foreign_value context foreign
      | None ->
          exported_by context (module_called context qualifier.node) name.node)
  | QualifiedConstructor { qualifier; name } ->
      exported_by context (module_called context qualifier.node) name.node
  | Float value -> Js.Number (float_literal value)
  | String text -> Js.String text
  | List [] -> helper context Runtime.Empty
  | List elements ->
      Js.Call
        ( helper context Runtime.List,
          [ Js.Array (List.map (expression context) elements) ] )
  | Var identifier -> (
      match foreign_function context expr with
      | Some foreign -> foreign_value context foreign
      | None -> reference context identifier)
  | Constructor "True" -> Js.Bool true
  | Constructor "False" -> Js.Bool false
  | Constructor identifier ->
      (* A function when it takes arguments and a value when it does not, as
         in Midnite. *)
      reference context identifier
  | Unary ((Negate | NegateFloat), operand) ->
      Js.Unary (Js.Negate, expression context operand)
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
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
  | Binary (op, left, right) ->
      let left = expression context left in
      let right = expression context right in
      binary context expr.location op left right
  | Access (value, field) -> (
      (* The type of the value says which field this is, and only the type
         checker knows the type. *)
      match
        Hashtbl.find_opt context.reads
          (field.location.span.start, field.location.span.stop)
      with
      | Some index -> Js.Member (expression context value, field_at index)
      | None -> invalid_arg "Codegen: a field that the type checker did not see"
      )
  | Update { constructor; from; changes } ->
      (* A copy of the object with new values for some of its keys. The keys
         keep their order, which comparing two values goes by. *)
      let key =
        match constructor.node with
        | Constructor identifier -> constructor_key context identifier
        | QualifiedConstructor { qualifier; name } ->
            module_called context qualifier.node ^ "." ^ name.node
        | _ -> invalid_arg "Codegen: an update without a constructor"
      in
      let fields =
        match Hashtbl.find_opt context.fields key with
        | Some fields -> fields
        | None -> invalid_arg "Codegen: an update of data without names"
      in
      let place written =
        match List.find_index (String.equal written) fields with
        | Some index -> field_at index
        | None -> invalid_arg "Codegen: an update of a field that is not there"
      in
      Js.Spread
        ( expression context from,
          List.map
            (fun (change : Ast.argument) ->
              match change with
              | Field (written, value) ->
                  (place written.node, expression context value)
              | Positional ({ node = Var written; _ } as value) ->
                  (place written, expression context value)
              | Positional _ | Named _ ->
                  invalid_arg "Codegen: a change without the name of its field")
            changes )
  | Call _ | Pipe _ -> call context ~tail:false expr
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
          body context None expr)
  | Lambda (params, definition) -> arrow context (parameters params) definition

and call context ~tail expr =
  let callee, arguments = Option.get (called expr) in
  let arguments = List.map (expression context) arguments in
  let general apply =
    let args =
      match handlers context with
      | None -> arguments
      | Some parent -> arguments @ [ parent ]
    in
    waiting context ~tail (apply args)
  in
  let direct args = Js.Call (expression context callee, args) in
  match implementation context callee with
  | Foreign (key, _, false) -> foreign_call context key arguments
  | Foreign (key, _, true) -> general (foreign_call context key)
  | Pure -> direct arguments
  | General | Operation _ -> general direct

(* A [handle] evaluates its target once with a new frame. Each answer is
   a function in its own right: [$perform] supplies the frame's parent when
   it calls one, not the handlers in place at the operation call. The
   checker has seen to it that every selected group has every slot once. *)
and handle context ~tail target state branches =
  let initial = Option.map (fun (_, seed) -> expression context seed) state in
  let target = arrow context [] target in
  let add groups (branch : Ast.handler_branch) =
    let group, index =
      operation_slot (implementation context branch.operation)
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
          ( reference context "Pair",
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
        body context None definition)
  in
  Js.Arrow
    ( params,
      match statements with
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
  | _ when Option.is_some (site context expr) ->
      [ Js.Return (expression context expr) ]
  | (Call _ | Pipe _), Some loop when Option.is_some (calls loop.callee expr) ->
      turn context loop (Option.get (calls loop.callee expr))
  | (Call _ | Pipe _), _ -> [ Js.Return (call context ~tail:true expr) ]
  | Handle { target; state; branches; _ }, _ ->
      [ Js.Return (handle context ~tail:true target state branches) ]
  | Let (locals, rest), _ ->
      let declared = List.concat_map (local context) locals in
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
      let target, named = taken_apart context subject in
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

(* A value that a pattern takes apart is looked at many times, so it needs a
   name: its own, or else one that the statements give it. *)
and taken_apart context (subject : Ast.expr) : Js.expr * Js.stmt list =
  match subject.node with
  | Var identifier when foreign_function context subject = None ->
      (reference context identifier, [])
  | _ ->
      incr context.temporaries;
      let temporary = Printf.sprintf "$m%d" !(context.temporaries) in
      (Js.Ident temporary, [ Js.Const (temporary, expression context subject) ])

(* A pattern before [=] matches every value. Before [<-] it matches every
   success, so the only test is that of the outer constructor. A [return]
   here answers just this [let]: unless its answer is already being returned,
   [expression] gave it a block of its own. *)
and local context (local : Ast.local) : Js.stmt list =
  match local with
  | Declared decl -> [ declaration context decl ]
  | TakenApart
      {
        pattern =
          { node = PatternConstructor (_, []) | PatternQualified (_, []); _ };
        body;
      } ->
      (* [Unit = …] has no parts to name, but the value is still worked out. *)
      [ Js.Evaluate (expression context body) ]
  | TakenApart { pattern; body = value } ->
      let target, named = taken_apart context value in
      let _, names = pattern_tests context target pattern in
      named @ names
  | Fallible { pattern; body = value; _ } -> (
      let target, named = taken_apart context value in
      match pattern.node with
      | PatternConstructor (success, arguments)
      | PatternQualified ({ name = success; _ }, arguments) ->
          (* The success type may change, but a [None] or an [Err] holds
             nothing of that type. Its object can be passed on as it is. *)
          let failed =
            Js.Binary
              ( Js.StrictNotEqual,
                Js.Member (target, tag),
                Js.String success.node )
          in
          let _, names = constructed context target [] arguments in
          named @ (Js.If (failed, [ Js.Return target ], []) :: names)
      | _ -> invalid_arg "Codegen: a fallible binding without a constructor")

and declaration context (decl : Ast.decl) : Js.stmt =
  match decl.node with
  | Value { name = { node = identifier; _ }; body = definition; _ } ->
      Js.Const (name identifier, expression context definition)
  | Function { name = { node = identifier; _ }; params; body = definition; _ }
    -> (
      let variables = parameters params in
      let pure = known context context.own identifier = Pure in
      match tail_calls identifier definition with
      | [] ->
          let params, statements =
            invocation context ~pure variables (fun context ->
                body context None definition)
          in
          Js.Function (name identifier, params, statements)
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
          (* A turn changes the ordinary parameters, not the handlers. *)
          let params, statements =
            invocation context ~pure
              (List.map (fun slot -> slot.variable) slots)
              (fun context ->
                let turn =
                  body context (Some { callee = identifier; slots }) definition
                in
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

(* An operation is an ordinary function value. Looking it up asks nothing
   of the context. Only its body looks for an answer, by the group's full
   name and the operation's place in the declaration. *)
let operations context (group : Ast.effect_decl) =
  List.map
    (fun (operation : Ast.operation) ->
      let identifier = operation.name.node in
      let key, index = operation_slot (known context context.own identifier) in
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

(* The constructors among [declarations] that are the only one of their
   type. *)
let only_constructors (declarations : Type_checker.type_declaration list) =
  List.filter_map
    (fun (declaration : Type_checker.type_declaration) ->
      match declaration.constructors with
      | [ only ] -> Some only.name
      | _ -> None)
    declarations

(* The context of a file, or of the examples of a module. [others] says
   how the values that it gets from other modules are built. *)
let context ~others ~implementations ~own ~imports ~types =
  let context =
    {
      helpers = ref [];
      structural = Hashtbl.create 16;
      by_characters = Hashtbl.create 16;
      alone = Hashtbl.create 16;
      fields = Hashtbl.create 16;
      reads = Hashtbl.create 16;
      elsewhere = Hashtbl.create 16;
      called = Hashtbl.create 16;
      own;
      implementations;
      handlers = None;
      suspends = ref false;
      used = Hashtbl.create 16;
      temporaries = ref 0;
      sites = None;
    }
  in
  let note_fields prefix (declarations : Type_checker.type_declaration list) =
    List.iter
      (fun (declaration : Type_checker.type_declaration) ->
        List.iter
          (fun (constructor : Type_checker.constructor_declaration) ->
            if constructor.fields <> [] then
              Hashtbl.replace context.fields
                (prefix ^ constructor.name)
                constructor.fields)
          declaration.constructors)
      declarations
  in
  note_fields "" types;
  List.iter
    (fun (other : Type_checker.checked) ->
      Option.iter
        (fun module_name ->
          note_fields (module_name ^ ".") other.type_declarations)
        other.name)
    others;
  List.iter
    (fun only -> Hashtbl.replace context.alone only ())
    (only_constructors types);
  List.iter
    (fun (other : Type_checker.checked) ->
      Option.iter
        (fun module_name ->
          List.iter
            (fun only ->
              Hashtbl.replace context.alone (module_name ^ "." ^ only) ())
            (only_constructors other.type_declarations))
        other.name)
    others;
  List.iter
    (fun (import : Type_checker.import) ->
      Hashtbl.replace context.called import.called import.module_name;
      List.iter
        (fun identifier ->
          Hashtbl.replace context.elsewhere identifier import.module_name)
        (import.values @ import.constructors))
    imports;
  context

let note_locations context ~structural ~text ~fields =
  let note table (location : Location.t) =
    Hashtbl.replace table (location.span.start, location.span.stop) ()
  in
  List.iter (note context.structural) structural;
  List.iter (note context.by_characters) text;
  List.iter
    (fun ((location : Location.t), index) ->
      Hashtbl.replace context.reads
        (location.span.start, location.span.stop)
        index)
    fields

(* A name the source cannot use. A case is an invocation, never a value
   initialized when a module loads. Fixtures come from the runner, not an
   import of the owner: a fixture can itself depend on the owner. *)
let hook index = Printf.sprintf "$case%d" (index + 1)

let fixtures (suite : Type_checker.suite) =
  match suite.owner with
  | Examples _ -> []
  | Tests _ ->
      List.map (fun (i : Type_checker.import) -> i.module_name) suite.imports

let cases context (suite : Type_checker.suite) =
  List.iter
    (fun (i : Type_checker.import) ->
      Hashtbl.replace context.called i.called i.module_name)
    suite.imports;
  let params = "$at" :: List.map namespace (fixtures suite) in
  List.mapi
    (fun index (case : Type_checker.test_case) ->
      note_locations context ~structural:case.structural_equalities
        ~text:case.text_orderings ~fields:case.field_reads;
      let sites = Hashtbl.create 8 in
      List.iteri
        (fun i (site : Type_checker.site) ->
          Hashtbl.add sites site.at (i, site))
        case.sites;
      let context = { context with sites = Some sites; temporaries = ref 0 } in
      let name = hook index in
      ((name, name), Js.Function (name, params, body context None case.body)))
    suite.each
  |> List.split

let definitions context (checked : Type_checker.checked) =
  note_locations context ~structural:checked.structural_equalities
    ~text:checked.text_orderings ~fields:checked.field_reads;
  let constructors =
    List.concat_map
      (fun (declaration : Type_checker.type_declaration) ->
        declaration.constructors)
      checked.type_declarations
  in
  let operations =
    List.concat_map (operations context) checked.effect_declarations
  in
  let declarations = checked.functions @ checked.values in
  let compiled =
    List.map
      (fun decl ->
        context.temporaries := 0;
        declaration context decl)
      declarations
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
  let exports =
    List.filter_map
      (fun identifier ->
        if is_exposed identifier then Some (name identifier, exported identifier)
        else None)
      (List.map
         (fun (c : Type_checker.constructor_declaration) -> c.name)
         constructors
      @ List.map fst operations
      @ List.map (fun decl -> (Ast.decl_name decl).node) declarations)
  in
  ( exports,
    List.map constructor constructors @ List.map snd operations @ compiled )

(* Finish an ES module. [down] counts the directories between it and the
   directory of the program, which is where its imports start from. *)
let assemble context ~others ~standard ~down ~imports (exports, compiled) =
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
      imports
  in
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
                   if standard then "./" ^ module_name ^ ".mjs"
                   else up ^ module_file other ))
               imported);
        ]
  in
  let helpers =
    Runtime.all
    |> List.filter (fun helper -> List.mem helper !(context.helpers))
    |> List.map (fun helper -> Js.Raw (Runtime.source helper))
  in
  let exports =
    match exports with [] -> [] | exports -> [ Js.Export exports ]
  in
  ( [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
    @ imports @ helpers @ compiled @ exports,
    List.map
      (fun (other : Type_checker.checked) -> Option.get other.name)
      imported )

let program ~others ~implementations ~down ~tests (file : Type_checker.checked)
    =
  let context =
    context ~others ~implementations ~own:file.name ~imports:file.imports
      ~types:file.type_declarations
  in
  let definitions = definitions context file in
  let compiled =
    match tests with
    | None -> definitions
    | Some suite ->
        let exports, statements = definitions in
        let hooks, tests = cases context suite in
        (exports @ hooks, statements @ tests)
  in
  assemble context ~others ~standard:file.standard ~down ~imports:file.imports
    compiled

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
let sources ?(tests = []) ~roots ~(others : Type_checker.checked list) ~down
    (files : Type_checker.checked list) =
  let implementations = implementations files in
  let sources =
    List.map
      (fun (file : Type_checker.checked) ->
        let tests =
          List.find_opt
            (fun (suite : Type_checker.suite) ->
              match suite.owner with
              | Tests owner -> owner.name = file.name
              | Examples _ -> false)
            tests
        in
        let statements, imported =
          program ~others ~implementations ~down:(down file) ~tests file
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

let compile ~entry_in_place ~roots (checked : Type_checker.program) =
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
    List.rev (sources ~roots ~others:checked.modules ~down checked.modules)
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
(* What is said of a stack that is full. *)
let too_deep = "the recursion went too deep for the JavaScript stack"

let launcher =
  Printf.sprintf
    {|// Runs a program that the Midnite compiler made: node <this file> <program> [file channel]
import process from "node:process";
import { Worker } from "node:worker_threads";

const program = new Worker(process.argv[2], {
  workerData: process.argv[3] === undefined ? null : Number(process.argv[3]),
  resourceLimits: { stackSizeMb: %d },
});

program.on("message", (message) => {
  if (message === null) {
    // The managed runner is ready to unwind its root. The command may
    // forward a signal that the terminal also sent this process directly.
    process.on("SIGINT", () => {
      process.exitCode = 130;
      program.postMessage("cancel");
    });
    program.postMessage("ready");
    return;
  }
  console.error(message);
  process.exitCode = %d;
});

program.on("exit", (status) => {
  if (status && !process.exitCode) {
    console.error("runtime error: the program stopped before returning an answer");
    process.exitCode = 1;
  }
});

program.on("error", (error) => {
  let message = error.message;
  if (error instanceof RangeError && /call stack/.test(message)) {
    message = "%s";
  } else if (error.code === "ERR_WORKER_OUT_OF_MEMORY") {
    message = "the program ran out of memory";
  }
  console.error("runtime error: " + message);
  process.exitCode = 1;
});
|}
    stack_megabytes application_failure too_deep

(* Writes a value the way it is written in Midnite. JavaScript cannot tell an
   [Int] from a [Float] or say what a constructor carries, so the type comes
   along, as {!described} puts it, with what every type of the program
   declares: for each constructor, by the name a value carries, the way it is
   written, the types of what it carries and, if that has names, the names.
   Those types can mention the parameters of their type by number; [$fill] puts
   the arguments of [type] in their place.

   A string is written as a literal, with its quotes and with the escapes that
   {!Frontend.Token.string_literal} writes, and a [Char], which is the number
   of its character here, as {!Frontend.Token.char_literal} writes it. A list
   is walked in a loop, so that its length costs no stack. Only the test
   runner gives the printer a budget. *)
let show =
  {|function $fill(type, part) {
  if (typeof part === "number") {
    return type[part + 1];
  }
  return typeof part === "string" ? part : part.map((each) => $fill(type, each));
}

function $show(value, type, types, budget) {
  if (budget) {
    budget.nodes--;
  }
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
    let suffix = '"';
    if (budget && value.length > 256) {
      const split = value.codePointAt(255) > 0xffff;
      value = value.slice(0, split ? 255 : 256);
      suffix += "…";
    }
    return '"' + value.replace(/["\\\x00-\x1f\x7f]/g, escape) + suffix;
  }
  if (type === "Char") {
    const escapes = { "'": "\\'", "\\": "\\\\", "\n": "\\n", "\t": "\\t", "\r": "\\r" };
    const character = String.fromCodePoint(value);
    const control = value < 0x20 || value === 0x7f;
    return (
      "'" +
      (escapes[character] ??
        (control ? "\\u{" + value.toString(16).toUpperCase() + "}" : character)) +
      "'"
    );
  }
  if (type === "Function") {
    return "<function>";
  }
  if (type[0] === "List") {
    const elements = [];
    for (let rest = value; rest.$ === "::"; rest = rest.$1) {
      if (budget && budget.nodes <= 0) {
        elements.push("…");
        break;
      }
      elements.push($show(rest.$0, type[1], types, budget));
    }
    return "[" + elements.join(", ") + "]";
  }
  const [written, parts, names] = types[type[0]][value.$];
  const carried = [];
  for (const [index, part] of parts.entries()) {
    if (budget && budget.nodes <= 0) {
      carried.push("…");
      break;
    }
    carried.push(
      (names ? names[index] + " = " : "") +
      $show(value["$" + index], $fill(type, part), types, budget),
    );
  }
  if (carried.length === 0) {
    return written;
  }
  return written + "(" + carried.join(", ") + ")";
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
  | Char -> Js.String "Char"
  | Named ("Bool", []) -> Js.String "Bool"
  | Function _ -> Js.String "Function"
  | Named (identifier, arguments) ->
      Js.Array
        (Js.String identifier :: List.map (described ~parameters) arguments)
  | Variable identifier -> (
      match List.find_index (String.equal identifier) parameters with
      | Some index -> Js.Number (string_of_int index)
      | None -> invalid_arg "Codegen: a type variable that is not a parameter")

(* The declared types that a value of one of [types] can hold, as [$show]
   reads them, by the names that [printed] writes them with. *)
let shown_types (printed : Type_checker.printed_type list)
    (types : Type_checker.ty list) : Js.expr =
  let reached = Hashtbl.create 16 in
  let rec reach (ty : Type_checker.ty) =
    match ty with
    | Int | Float | String | Char | Variable _ -> ()
    | Function (parameters, _, result) ->
        List.iter reach parameters;
        reach result
    | Named (identifier, arguments) ->
        List.iter reach arguments;
        if not (Hashtbl.mem reached identifier) then begin
          Hashtbl.replace reached identifier ();
          List.iter
            (fun (printed : Type_checker.printed_type) ->
              if printed.written = identifier then
                List.iter
                  (fun (constructor : Type_checker.printed_constructor) ->
                    List.iter reach constructor.arguments)
                  printed.built_by)
            printed
        end
  in
  List.iter reach types;
  Js.Object
    (List.filter_map
       (fun (printed : Type_checker.printed_type) ->
         if not (Hashtbl.mem reached printed.written) then None
         else
           Some
             ( printed.written,
               Js.Object
                 (List.map
                    (fun ({ carried; written; fields; arguments } :
                           Type_checker.printed_constructor) ->
                      ( carried,
                        Js.Array
                          ([
                             Js.String written;
                             Js.Array
                               (List.map
                                  (described ~parameters:printed.type_parameters)
                                  arguments);
                           ]
                          @
                          match fields with
                          | [] -> []
                          | _ ->
                              [
                                Js.Array
                                  (List.map
                                     (fun field -> Js.String field)
                                     fields);
                              ]) ))
                    printed.built_by) ))
       printed)

(* The source of the helpers [needs] and of the ones that they require. *)
let helpers_for (needs : Runtime.helper list) : Js.stmt list =
  let rec with_required needed helper =
    if List.mem helper needed then needed
    else
      List.fold_left with_required (helper :: needed) (Runtime.requires helper)
  in
  let needed = List.fold_left with_required [] needs in
  Runtime.all
  |> List.filter (fun helper -> List.mem helper needed)
  |> List.map (fun helper -> Js.Raw (Runtime.source helper))

(* What the runner calls the ES module of the entry. *)
let entry_namespace = "$entry"

let print_main ~entry (checked : Type_checker.program) =
  let main_type =
    match List.rev checked.modules with
    | { main_type = Some main_type; _ } :: _ -> main_type
    | _ -> invalid_arg "Codegen: the entry has no main to print"
  in
  let main = Js.Member (Js.Ident entry_namespace, "main") in
  let float_to_string = Js.Ident (Runtime.name Runtime.Float_to_string) in
  (* A [main] that is a [String] is what the program has to say, so the text
     itself is printed. Anything else is printed the way it is written, a
     string inside it included, and a [Char] on its own as well. Printing a
     [Float], on its own or inside another value, goes through the helper
     that [float_to_string] compiles to. *)
  let printed, needs, helpers =
    match main_type with
    | Int -> (Js.Call (Js.Ident "String", [ main ]), [], [])
    | Named ("Bool", []) ->
        (Js.Conditional (main, Js.String "True", Js.String "False"), [], [])
    | Float ->
        (Js.Call (float_to_string, [ main ]), [ Runtime.Float_to_string ], [])
    | String -> (main, [], [])
    | (Named _ | Char) as ty ->
        ( Js.Call
            ( Js.Ident "$show",
              [
                main;
                described ~parameters:[] ty;
                shown_types checked.printed [ ty ];
              ] ),
          [ Runtime.Float_to_string ],
          [ Js.Raw show ] )
    | Function _ -> invalid_arg "Codegen: main cannot be a function"
    | Variable _ -> invalid_arg "Codegen: the type of main is not known"
  in
  Js.to_string
    ([
       Js.Comment
         "Prints the `main` of a program that the Midnite compiler made.";
       Js.Import [ (entry_namespace, "./" ^ entry) ];
     ]
    @ helpers_for needs @ helpers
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
    ( "Task.Wait",
      { library = [ "Unit" ]; answers = [ ("sleep", Runtime.Sleep) ] } );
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
  ]

let provided =
  List.map
    (fun (name, provider) -> (name, List.map fst provider.answers))
    providers

(* Invoke through the library, not by looking inside its private [Program].
   The runner signals when it can take an interrupt. Only the text of a
   [Cli.Failure] is sent to the launcher for printing. *)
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
  let imports =
    let needs group = List.mem_assoc group selected in
    let input = needs "Console.Read" in
    (if input || needs "Console.Write" then [ ("$fs", "node:fs") ] else [])
    @ (if input then [ ("$tty", "node:tty") ] else [])
    @ (if input || needs "File.Read" || needs "File.Write" then
         [ ("$net", "node:net") ]
       else [])
    @ List.map (fun name -> (namespace name, "./" ^ standard_file name)) roots
  in
  let helpers =
    List.concat_map
      (fun (_, provider) -> List.map snd provider.answers)
      selected
  in
  let helpers = if selected = [] then helpers else Runtime.Run :: helpers in
  let frame =
    let group (name, provider) =
      let answer (_, helper) =
        let value = Js.Ident (Runtime.name helper) in
        (* A fresh input buffer for this handler, not for each read. *)
        match helper with
        | Runtime.Line_reader -> Js.Call (value, [])
        | _ -> value
      in
      (name, Js.Array (List.map answer provider.answers))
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
             [ Js.Arrow ([], Js.Expression call) ] ))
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
      @ helpers_for helpers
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

type tests = { runner : string; modules : (string * string) list }

(* Where the ES module of the examples of [module_name] goes. A module of a
   program is written under a name with no dot in it, [Shape.mjs], so this is
   the file of none. *)
let examples_file module_name = module_name ^ ".examples.mjs"

let test_file (file : Type_checker.checked) =
  match file.name with
  | None -> "midnite-script.mjs"
  | Some _ -> module_file file

(* A difference explains a failed equality, never decides it. Walk bounded
   prefixes only, even for two very long lists that differ at the end. *)
let difference =
  {|function $preview(value, type, types) {
  const text = $show(value, type, types, { nodes: 48 });
  if (text.length <= 512) {
    return text;
  }
  return text.slice(0, text.codePointAt(511) > 0xffff ? 511 : 512) + "…";
}

function $difference(left, right, type, types) {
  let remaining = 10000;
  const truncated = "the search for the first difference was cut short";
  const first = (a, b, type, path) => {
    if (--remaining < 0 || path.length > 400) {
      return truncated;
    }
    const next = (part) => path ? path + ", " + part : part;
    const found = (where, l, r) => "first difference: " + where + ": " + l + " versus " + r;
    if (type === "String") {
      let line = 1, column = 1;
      const show = (c) => c === undefined ? "end of text" : $show(c, "Char", types);
      for (let i = 0; i < a.length || i < b.length;) {
        if (--remaining < 0) {
          return truncated;
        }
        const l = a.codePointAt(i), r = b.codePointAt(i);
        if (l !== r) {
          return found(next("line " + line + ", character " + column), show(l), show(r));
        }
        if (l === 10) {
          line++;
          column = 1;
        } else {
          column++;
        }
        i += l > 0xffff ? 2 : 1;
      }
      return "";
    }
    if (type === "Float" && Number.isNaN(a) && Number.isNaN(b)) {
      return (path ? "first difference: " + path + ": " : "") + "NaN is not equal to itself";
    }
    if (typeof type === "string" || (a.$ !== b.$ && type[0] !== "List")) {
      return !path || a === b ? "" : found(path, $preview(a, type, types), $preview(b, type, types));
    }
    if (type[0] === "List") {
      for (let i = 1; a.$ === "::" || b.$ === "::"; i++) {
        const where = next("element " + i);
        if (a.$ !== b.$) {
          const head = (list) => list.$ === "::" ? $preview(list.$0, type[1], types) : "end of list";
          return found(where, head(a), head(b));
        }
        const difference = first(a.$0, b.$0, type[1], where);
        if (difference) {
          return difference;
        }
        a = a.$1;
        b = b.$1;
      }
      return "";
    }
    const [written, parts, names] = types[type[0]][a.$];
    for (const [i, part] of parts.entries()) {
      const where = names ? "field " + names[i] : "argument " + (i + 1) + " of " + written;
      const difference = first(a["$" + i], b["$" + i], $fill(type, part), next(where));
      if (difference) {
        return difference;
      }
    }
    return "";
  };
  return first(left, right, type, "");
}
|}

(* One call and one fresh recorder per case. Only a reached result site
   can supply evidence. Reset [active] before moving on, so a stop during
   the setup of a later branch isn't blamed on a previous comparison. *)
let run_tests =
  Printf.sprintf
    {|for (const [index, [run, fixtures, sites, types]] of $cases.entries()) {
  let active = "-", failure;
  const at = (site) => {
    active = site;
    return (left, right, compare) => {
      const value = compare ? compare(left, right) : left;
      active = "-";
      if (value === false) {
        failure = [site, left, right];
      }
      return value;
    };
  };
  let answer;
  try {
    answer = run(at, ...fixtures);
  } catch (error) {
    const message = error instanceof RangeError && /call stack/.test(error.message)
      ? "%s"
      : String(error instanceof Error ? error.message : error).replace(/\s+/g, " ");
    console.log([index, "stopped", active, message].join("\t"));
    continue;
  }
  if (answer === true) {
    continue;
  }
  if (answer !== false || !failure) {
    throw new Error("a test returned no verdict");
  }
  const [site, left, right] = failure;
  const said = [index, "false", site];
  if (sites[site]) {
    const [type, equality] = sites[site];
    try {
      said.push($preview(left, type, types), $preview(right, type, types),
        equality ? $difference(left, right, type, types) : "");
    } catch {
      said.push("unavailable");
    }
  }
  // $show escapes tabs and newlines. Keep other control characters and
  // Unicode line separators on the same diagnostic line too.
  console.log(said.join("\t").replace(/[\x80-\x9f\u2028\u2029]/g,
    c => "\\u{" + c.charCodeAt(0).toString(16).toUpperCase() + "}"));
}
console.log("done\t" + $cases.length);
|}
    too_deep

let test_runner ~others suites =
  let numbered =
    List.mapi
      (fun index suite ->
        ( Printf.sprintf "$suite%d" (index + 1),
          Printf.sprintf "$types%d" (index + 1),
          suite ))
      suites
  in
  let owner (name, _, (suite : Type_checker.suite)) =
    let path =
      match suite.owner with
      | Examples module_name -> examples_file module_name
      | Tests file -> test_file file
    in
    (name, "./" ^ path)
  in
  let support =
    List.concat_map fixtures suites |> List.sort_uniq String.compare
  in
  let fixture name =
    let file =
      List.find
        (fun (file : Type_checker.checked) -> file.name = Some name)
        others
    in
    (namespace name, "./" ^ module_file file)
  in
  let types (_, name, (suite : Type_checker.suite)) =
    let compared (case : Type_checker.test_case) =
      List.filter_map
        (fun (site : Type_checker.site) -> Option.map snd site.comparison)
        case.sites
    in
    Js.Const
      (name, shown_types suite.printed (List.concat_map compared suite.each))
  in
  let cases (owner, types, (suite : Type_checker.suite)) =
    let arguments =
      Js.Array
        (List.map (fun name -> Js.Ident (namespace name)) (fixtures suite))
    in
    let describe (site : Type_checker.site) =
      match site.comparison with
      | None -> Js.Bool false
      | Some (op, ty) ->
          Js.Array [ described ~parameters:[] ty; Js.Bool (op = Eq) ]
    in
    List.mapi
      (fun index (case : Type_checker.test_case) ->
        Js.Array
          [
            Js.Member (Js.Ident owner, hook index);
            arguments;
            Js.Array (List.map describe case.sites);
            Js.Ident types;
          ])
      suite.each
  in
  Js.to_string
    ([
       Js.Comment
         "Runs the tests and examples of a program that the Midnite compiler \
          made.";
       Js.Import (List.map owner numbered @ List.map fixture support);
     ]
    @ helpers_for [ Runtime.Float_to_string ]
    @ [ Js.Raw show; Js.Raw difference ]
    @ List.map types numbered
    @ [
        Js.Const ("$cases", Js.Array (List.concat_map cases numbered));
        Js.Raw run_tests;
      ])

let generate_tests (checked : Type_checker.program) suites =
  Diagnostics.catch @@ fun () ->
  (* A script belongs only to its own tests. It cannot be a dependency of
     an example or put any names in scope there. *)
  let others =
    List.filter
      (fun (file : Type_checker.checked) -> file.name <> None)
      (checked.modules @ checked.support)
  in
  let implementations = implementations others in
  let examples (suite : Type_checker.suite) =
    match suite.owner with
    | Tests _ -> None
    | Examples name ->
        let imports = suite.imports in
        let context =
          context ~others ~implementations ~own:None ~imports ~types:[]
        in
        let statements, imported =
          assemble context ~others ~standard:false ~down:0 ~imports
            (cases context suite)
        in
        Some ((examples_file name, Js.to_string statements), imported)
  in
  let examples, imported = List.split (List.filter_map examples suites) in
  let tests =
    List.filter_map
      (fun (suite : Type_checker.suite) ->
        match suite.owner with Tests owner -> Some owner | Examples _ -> None)
      suites
  in
  let scripts =
    List.filter (fun (file : Type_checker.checked) -> file.name = None) tests
  in
  let roots =
    List.concat imported
    @ List.concat_map fixtures suites
    @ List.filter_map (fun (file : Type_checker.checked) -> file.name) tests
  in
  let down (file : Type_checker.checked) =
    match file.name with
    | Some module_name when not file.standard -> directories module_name
    | Some _ | None -> 0
  in
  let modules =
    sources ~tests:suites ~roots ~others ~down (others @ scripts)
    |> List.map (fun (file, source) -> (test_file file, source))
  in
  { runner = test_runner ~others suites; modules = modules @ examples }
