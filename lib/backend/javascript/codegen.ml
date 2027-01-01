open Frontend
open Semantics
open Lowering
open Representation
module Groups = Map.Make (String)

let handler_parameter = "$handlers"
let state_parameter = "$state"

type context = {
  runtime : Runtime.t;  (** The helpers needed by this module. *)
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

let helper context = Runtime.use context.runtime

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

(* The JavaScript names of the parameters of a function. One that is not used
   still needs a name, and JavaScript wants them all to differ. *)
let parameter_names params =
  let _, names =
    List.fold_left
      (fun (unused, names) param ->
        if param = Ast.unused then
          ( unused + 1,
            (if unused = 0 then "_" else Printf.sprintf "_$%d" unused) :: names
          )
        else (unused, name param :: names))
      (0, []) params
  in
  List.rev names

let parameters params =
  parameter_names (List.map (fun (param : Ast.param) -> param.name.node) params)

(* Only export a constrained function under its internal name, just like
   its providers. Both ends of the import use the same checked binding. *)
let entry parameters identifier =
  match parameters with
  | [] -> exported identifier
  | _ -> "$generic$" ^ exported identifier

let resolved ?(parameters = []) context owner identifier =
  match owner with
  | Some module_name when owner <> context.own ->
      Hashtbl.replace context.used module_name ();
      Js.Member (Js.Ident (namespace module_name), entry parameters identifier)
  | _ -> Js.Ident (name identifier)

let reference context (binding : Core.binding) =
  resolved ~parameters:binding.parameters context binding.id.owner binding.name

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

let rec evidence context (arg : Evidence.argument) =
  match arg with
  | Bound id -> Js.Ident (implicit_name id)
  | Let (bindings, result) ->
      let bind (id, arg) = Js.Const (implicit_name id, evidence context arg) in
      let body =
        List.map bind bindings @ [ Js.Return (evidence context result) ]
      in
      Js.Call (Js.Arrow ([], Js.Block body), [])
  | Primitive -> helper context Runtime.Order
  | Equal Byte_sequence -> helper context Runtime.Equal_bytes
  | Equal _ -> helper context Runtime.Equal_scalar
  | Elements part ->
      bind_evidence
        (helper context Runtime.Equal_list)
        [ evidence context part ]
  | Provided { from_module; provider; arguments } ->
      let fn = implementation context from_module provider in
      bind_evidence fn (List.map (evidence context) arguments)

(* Split off the sign in the text: the magnitude of the smallest [Int] does
   not fit in an [int64]. The printer needs to see the unary operator. *)
let bigint text : Js.expr =
  if text.[0] = '-' then
    Js.Unary (Js.Negate, Js.BigInt (String.sub text 1 (String.length text - 1)))
  else Js.BigInt text

let integer n = bigint (Int64.to_string n)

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

(* Check at the operation itself: a later calculation might bring an
   overflowing intermediate back into range. *)
let checked context (expr : Ast.expr) value =
  let site = (context.runtime, expr.location) in
  match Core.type_of context.core expr with
  | Int -> Runtime.located Checked site [ value ]
  | Dec ->
      Runtime.located Arithmetic_value site
        [ Js.Call (helper context Runtime.Dec_check, [ value ]) ]
  | Float -> value
  | _ -> invalid_arg "Codegen: arithmetic on a non-number"

let binary context expr (op : Ast.binary_op) left right =
  let typ = Core.type_of context.core expr in
  let operator op = Js.Binary (op, left, right) in
  let call wanted = Js.Call (helper context wanted, [ left; right ]) in
  let arithmetic wanted =
    Runtime.located Arithmetic_value
      (context.runtime, expr.location)
      [ call wanted ]
  in
  match op with
  | Add -> checked context expr (operator Add)
  | Sub -> checked context expr (operator Subtract)
  | Mul when typ = Dec -> arithmetic Dec_multiply
  | Mul -> checked context expr (operator Multiply)
  | Div when typ = Dec -> arithmetic Dec_divide
  | Div -> operator Divide
  | Concat -> operator Add
  | IntDiv -> arithmetic Div
  | Mod -> arithmetic Mod
  | Pow when typ = Dec -> arithmetic Dec_power
  | Pow when typ = Float -> call Float_power
  | Pow -> arithmetic Pow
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

let operation_slot (binding : Core.binding) =
  match binding.kind with
  | Operation { group; slot } -> (group, slot)
  | _ -> invalid_arg "Codegen: an operation without its group"

(* A foreign function used as a value. It has no JavaScript function of its
   own to refer to, so one is written on the spot around the code that a call
   compiles to. *)
let foreign_value context at (binding : Core.binding) arity : Js.expr =
  let parameters =
    match arity with
    | 1 -> [ "x" ]
    | _ -> List.init arity (fun index -> Printf.sprintf "x%d" (index + 1))
  in
  let parameters =
    if binding.has_plain_entry then parameters
    else parameters @ [ handler_parameter ]
  in
  Js.Arrow
    ( parameters,
      Js.Expression
        (Foreign.call (context.runtime, at) binding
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
  | PatternInt n -> ([ Js.Binary (Js.StrictEqual, target, integer n) ], [])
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
  | Equal (Integer | Decimal | Real | Character | Text | Boolean) ->
      Js.Binary (Js.StrictEqual, a, b)
  | Elements part ->
      Js.Call
        (helper context Runtime.Equal_list, [ evidence context part; a; b ])
  | Provided { from_module; provider; arguments } ->
      Js.Call
        ( implementation context from_module provider,
          List.map (evidence context) arguments @ [ a; b ] )
  | Equal Byte_sequence | Bound _ | Let _ ->
      Js.Call (evidence context arg, [ a; b ])
  | Primitive -> invalid_arg "Codegen: order used for equality"

let rec expression context (expr : Ast.expr) : Js.expr =
  match expr.node with
  | Int _ | Dec _ | Float _ -> (
      match Core.number context.core expr with
      | Integer n -> integer n
      | Decimal n -> bigint (Decimal.ticks n)
      | Real f when f < 0.0 -> Js.Unary (Negate, Js.Number (float_literal (-.f)))
      | Real f -> Js.Number (float_literal f))
  | Char character ->
      (* A [Char] is the number of its character. *)
      Js.Number (string_of_int (Uchar.to_int character))
  | Var _ | QualifiedVar _ -> (
      let { Core.binding; evidence = supplied; _ } =
        Core.reference context.core expr
      in
      match binding.kind with
      | Foreign arity -> foreign_value context expr.location binding arity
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
  | Unary (Negate, operand) ->
      checked context expr (Js.Unary (Js.Negate, expression context operand))
  | Unary (Not, operand) -> Js.Unary (Js.Not, expression context operand)
  | Binary (((Eq | NotEq) as op), left, right) -> (
      let a = expression context left in
      let b = expression context right in
      match Core.comparison context.core expr with
      | None -> binary context expr op a b
      | Some arg ->
          let same = equal context arg a b in
          if op = Eq then same else Js.Unary (Js.Not, same))
  | Binary (((Lt | LtEq | Gt | GtEq) as op), left, right) -> (
      let a = expression context left in
      let b = expression context right in
      let compare which args =
        let compared = Js.Call (helper context which, args) in
        binary context expr op compared (Js.Number "0")
      in
      match Core.comparison context.core expr with
      | Some order -> compare Relation [ evidence context order; a; b ]
      | None when Core.type_of context.core left = String ->
          (* Compare characters, not JavaScript's UTF-16 units. *)
          compare Compare [ a; b ]
      | None -> binary context expr op a b)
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
      binary context expr op left right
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
    | Named { binding = { kind = Foreign _; _ } as binding; _ } ->
        Foreign.call (context.runtime, callee.location) binding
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
    let params =
      parameter_names (List.map (fun p -> p.Ast.node) branch.params)
    in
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
    ({ name = identifier; arguments; _ } : Checked.constructor_declaration) :
    Js.stmt =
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
let member (op : Program.operation) =
  let params = parameter_names op.params in
  (* The first operation implements the member. Any others (equality in
     Order.compare) are part of its public promise, not additional operands. *)
  let implicit = List.map implicit_name op.binding.parameters in
  let identifier = op.binding.name in
  let call =
    Js.Call
      ( Js.Ident (List.hd implicit),
        List.map (fun param -> Js.Ident param) params )
  in
  Js.Function (name identifier, implicit @ params, [ Js.Return call ])

(* Most [implement] declarations are aliases. When the function needs
   different evidence, adapt it here, not in every module that uses it. *)
let provider context (impl : Program.provider) =
  let fn = impl.target in
  let params = List.map implicit_name impl.parameters in
  let args = List.map (evidence context) fn.evidence in
  let variable x = Js.Ident x in
  let callee = reference context fn.binding in
  (* A structural tail transfer can pass an extra loop state. Don't let
     it reach a general function in place of its handlers. *)
  if fn.binding.has_plain_entry && List.map variable params = args then
    Js.Const (impl.name, callee)
  else
    let ordinary =
      match fn.typ with
      | Arrow (params, _, _) ->
          List.mapi (fun index _ -> Printf.sprintf "$a%d" index) params
      | _ -> assert false
    in
    let call = Js.Call (callee, args @ List.map variable ordinary) in
    Js.Function (impl.name, params @ ordinary, [ Js.Return call ])

(* An operation is an ordinary function value. Looking it up asks nothing
   of the context. Only its body looks for an answer, by the group's full
   name and the operation's place in the declaration. *)
let operation context (op : Program.operation) =
  let key, index = operation_slot op.binding in
  let params = parameter_names op.params in
  let arguments =
    Js.Ident handler_parameter :: Js.String key
    :: Js.Number (string_of_int index)
    :: List.map (fun param -> Js.Ident param) params
  in
  let answer = Js.Call (helper context Runtime.Perform, arguments) in
  Js.Function
    (name op.binding.name, params @ [ handler_parameter ], [ Js.Return answer ])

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
let structural_providers (globals : Program.globals) =
  let available = Hashtbl.create 16 and pending = Queue.create () in
  let use id =
    match Hashtbl.find_opt available id with
    | None -> ()
    | Some eq ->
        Hashtbl.remove available id;
        Queue.add eq pending
  in
  List.iter
    (fun (eq : Equality.t) -> Hashtbl.add available eq.instance.provider eq)
    globals.equalities;
  List.iter (function Program.Provider id -> use id | _ -> ()) globals.exports;
  let emit context =
    let rec drain rev =
      match Queue.take_opt pending with
      | None -> List.rev rev
      | Some eq -> drain (structural context eq :: rev)
    in
    drain []
  in
  (use, emit)

(* The ES module for one file, and the modules whose ES modules it imports.
   [others] includes the indirect imports that can supply evidence. [down]
   is how many directories the ES module is written below the one that holds
   the program, which is where its imports start from. *)
let program ~locations ~(others : Checked.file list) ~down
    (checked : Checked.file) : Js.stmt list * string list =
  let globals, declarations = Program.assemble checked in
  let use_provider, emit = structural_providers globals in
  let context =
    {
      runtime = Runtime.create ~locations [];
      own = globals.owner;
      core = checked.core;
      use_provider;
      handlers = None;
      suspends = ref false;
      used = Hashtbl.create 16;
      temporaries = ref 0;
    }
  in
  let operations = List.map (operation context) globals.operations in
  let members = List.map member globals.members in
  let bindings = List.map (provider context) globals.providers in
  let compiled =
    List.map
      (fun decl ->
        context.temporaries := 0;
        declaration context decl)
      declarations
  in
  let equalities = emit context in
  (* A module of the program is imported whether the file uses it or not: its
     values are computed either way. No value of the standard library can
     stop a program, so a module of it is imported where something of it is
     used. *)
  let imported =
    List.filter_map
      (fun (import : Checked.import) ->
        let other =
          List.find
            (fun (other : Checked.file) -> other.name = Some import.module_name)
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
      (fun (other : Checked.file) ->
        match other.name with
        | Some module_name ->
            Hashtbl.mem context.used module_name
            && not
                 (List.exists
                    (fun (direct : Checked.file) -> direct.name = other.name)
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
               (fun (other : Checked.file) ->
                 let module_name = Option.get other.name in
                 ( namespace module_name,
                   (* The modules of the standard library are side by side. *)
                   if checked.standard then "./" ^ module_name ^ ".mjs"
                   else up ^ module_file other ))
               imported);
        ]
  in
  let export = function
    | Program.Constructor id -> Some (name id, exported id)
    | Binding { kind = Foreign _; _ } -> None (* Inlined at every use. *)
    | Binding b -> Some (name b.name, entry b.parameters b.name)
    | Provider id -> Some (id, id)
  in
  let exports =
    match List.filter_map export globals.exports with
    | [] -> []
    | exports -> [ Js.Export exports ]
  in
  let helpers = Runtime.declarations context.runtime in
  ( [ Js.Comment "Generated by the Midnite compiler. Do not edit." ]
    @ imports @ helpers
    @ List.map constructor globals.constructors
    @ operations @ members @ bindings @ equalities @ compiled @ exports,
    List.map (fun (other : Checked.file) -> Option.get other.name) imported )

type compiled = {
  entry : string;
  entry_down : int;
  modules : (string * string) list;
}

(* The ES modules in dependency order. [others] and [down] are what
   [program] takes, the second for each file.

   A module of the standard library is part of the output only if a file that
   is part of it imports it. [roots] are the modules that the runner itself
   imports. A file comes after the modules it imports, so going from the last
   backwards meets every importer before what it imports. *)
let sources ?(locations = false) ~roots ~(others : Checked.file list) ~down
    (files : Checked.file list) =
  let sources =
    List.map
      (fun (file : Checked.file) ->
        let statements, imported =
          program ~locations ~others ~down:(down file) file
        in
        (file, Js.to_string statements, imported))
      files
  in
  let needed = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace needed name ()) roots;
  List.fold_left
    (fun kept ((file : Checked.file), source, imported) ->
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

let generate_program ?(entry_in_place = false) ?locations ?(roots = [])
    (checked : Checked.program) =
  let entry_file = checked.entry in
  (* How far down each ES module is written. A module is where the dots
     in its name put it. The entry is where the command says, which is
     with the other modules unless it is to be in its own place too. *)
  let down (file : Checked.file) =
    match file.name with
    | Some module_name
      when (not file.standard) && (file != entry_file || entry_in_place) ->
        directories module_name
    | Some _ | None -> 0
  in
  match
    List.rev
      (sources ?locations ~roots ~others:checked.dependencies ~down
         (Checked.files checked))
  with
  | [] -> invalid_arg "Codegen: a program has at least one file"
  | (_, entry) :: others ->
      {
        entry;
        entry_down = down entry_file;
        modules =
          List.rev_map
            (fun ((file : Checked.file), source) -> (module_file file, source))
            others;
      }

let generate_examples (checked : Checked.program)
    (examples : Checked.examples list) =
  (* A script is no part of this: no example sees it. *)
  let modules =
    List.filter
      (fun (file : Checked.file) -> file.name <> None)
      (Checked.files checked)
  in
  let down (file : Checked.file) =
    match file.name with
    | Some module_name when not file.standard -> directories module_name
    | Some _ | None -> 0
  in
  let files =
    List.map (fun (examples : Checked.examples) -> examples.file) examples
  in
  List.map
    (fun ((file : Checked.file), source) ->
      match
        List.find_opt
          (fun (examples : Checked.examples) -> examples.file == file)
          examples
      with
      | Some examples -> (examples_file examples.of_module, source)
      | None -> (module_file file, source))
    (sources ~roots:[] ~others:modules ~down (modules @ files))
