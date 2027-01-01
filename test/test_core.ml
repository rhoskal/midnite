open Alcotest
open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> fail d.message

let program ?(rewrite = Fun.id) source =
  let library = Standard_library.modules in
  let files =
    { Loader.read = (fun _ -> Error "missing"); list = (fun _ -> []) }
  in
  let files = get (Loader.load ~library ~path:"main.nite" ~source ~files) in
  let files =
    List.map
      (fun (file : Loader.file) ->
        match file.name with
        | None -> { file with program = rewrite file.program }
        | Some _ -> file)
      files
  in
  let checked = get (Type_checker.check_program ~library files) in
  List.rev checked.modules

let entry source = List.hd (program source)

let fn (file : Type_checker.checked) name =
  List.find (fun d -> (Ast.decl_name d).node = name) file.functions

let inputs expr =
  match Ast.call_inputs expr with
  | Some call -> call
  | None -> fail "expected a call"

let named file expr =
  let callee, _ = inputs expr in
  match Core.callee file callee with
  | Named use, invocation -> (use, invocation)
  | _ -> fail "expected a named callee"

let locals () =
  let file =
    entry
      {|fun plain(step : (Int) -> Int, observe) =
  let fun advance(n) = step(n) + 1 in 1 |> advance() |> observe()
fun other(step, observe) =
  let fun advance(n) = step(n) + 1 in 1 |> advance() |> observe()
main = 0|}
  in
  check bool "no editor index" true
    (file.occurrences = [] && file.number_types = []);
  let inside name =
    let outer = fn file name in
    let binding = Core.binding file.core (Ast.decl_name outer) in
    check bool "module function" true (binding.scope = Top_level);
    match (Ast.decl_body outer).node with
    | Let ([ Declared decl ], body) ->
        let definition = Core.binding file.core (Ast.decl_name decl) in
        check bool "local function" true (definition.scope = Lexical);
        let observe, call = named file.core body in
        check bool "callback" true
          (observe.binding.kind = Value
          && observe.binding.scope = Lexical
          && call.suspension = May_suspend);
        let _, args = inputs body in
        let advance, call = named file.core (List.hd args) in
        check bool "this advance" true (definition.id = advance.binding.id);
        (definition.id, call)
    | _ -> fail "expected a local helper"
  in
  let a, first = inside "plain" and b, second = inside "other" in
  check bool "two definitions" false (a = b);
  check bool "known step" true
    ((not first.handlers) && first.suspension = Immediate);
  check bool "unknown step" true
    (second.handlers && second.suspension = May_suspend)

let instances () =
  let file =
    entry
      {|fun both(step) =
  let fun apply(f : (Int) uses e -> Int) = f(1) + 1 in Pair(apply(fn (x) -> x), apply(step))
main = 0|}
  in
  match (Ast.decl_body (fn file "both")).node with
  | Let (_, pair) -> (
      match inputs pair with
      | constructor, [ left; right ] ->
          let _, build = Core.callee file.core constructor in
          check bool "construction itself" true (build.suspension = Immediate);
          let a, first = named file.core left
          and b, second = named file.core right in
          check bool "same implementation" true (a.binding.id = b.binding.id);
          let apply uses : Core.ty =
            Arrow ([ Arrow ([ Int ], uses, Int) ], uses, Int)
          in
          check bool "immediate instance" true (a.typ = apply []);
          check bool "callback requirements pass through" true
            (match b.typ with
            | Arrow (_, ([ Parameter _ ] as uses), _) -> b.typ = apply uses
            | _ -> false);
          check bool "one general entry for both uses" true
            ((not a.binding.has_plain_entry)
            && first.handlers && second.handlers);
          check bool "conservative about waits" true
            (first.suspension = May_suspend && second.suspension = May_suspend)
      | _ -> fail "expected Pair")
  | _ -> fail "expected a local function"

let function_value () =
  let file =
    entry
      {|fun apply(g, x) = g(x) + 1
fun inc(n) = n + 1
general : ((Int) -> Int, Int) -> Int = apply
fun one() = general(inc, 1)
main = one()|}
  in
  let use, call = named file.core (Ast.decl_body (fn file "one")) in
  check bool "a value with a pure arrow" true
    (use.binding.kind = Value
    && use.typ = Arrow ([ Arrow ([ Int ], [], Int); Int ], [], Int));
  check bool "assigning apply doesn't change its calling convention" true
    call.handlers

let aliases () =
  let files =
    program
      {|import File as F exposing (read)
fun both() =
  handle Pair(read("a"), F.read("b")) with
  | F.read(path) -> Ok(path)
  | F.list(_) -> Ok([])
  end
main = both()|}
  in
  let file = List.hd files in
  let library =
    List.find (fun (f : Type_checker.checked) -> f.name = Some "File") files
  in
  let group =
    List.find
      (fun (g : Ast.effect_decl) -> g.name.node = "Read")
      library.effect_declarations
  in
  let op = List.nth group.operations 1 in
  let definition = Core.binding library.core op.name in
  let path = Core.binding library.core (List.hd op.params).name in
  check bool "operation parameter" true (path.typ = String);
  match (Ast.decl_body (fn file "both")).node with
  | Handle { target; branches = branch :: _; _ } ->
      let answer = Core.reference file.core branch.operation in
      check bool "operation slot" true
        (answer.binding.kind = Operation { group = "File.Read"; slot = 1 });
      check bool "handler" true (definition.id = answer.binding.id);
      let result : Core.ty =
        Data ("Result.Result", [ String; Data ("File.Error", []) ])
      in
      let read : Core.ty = Arrow ([ String ], [ Group "File.Read" ], result) in
      check bool "declaring module" true (definition.typ = read);
      check bool "handler head" true (answer.typ = read);
      List.iter
        (fun arg ->
          let use, call = named file.core arg in
          check bool "same operation" true (definition.id = use.binding.id);
          check bool "aliases keep nominal types and groups" true
            (use.typ = read);
          check bool "operation result" true
            (Core.type_of file.core arg = result);
          check bool "handled here, not pure here" true call.handlers)
        (snd (inputs target))
  | _ -> fail "expected a handler"

let evidence () =
  let file =
    entry
      {|fun compare(n : Int, observe) =
  let fun before(a, b) = a < b in observe((before)(n, 1))
main = 0|}
  in
  match (Ast.decl_body (fn file "compare")).node with
  | Let (_, call) ->
      let use, invoke = named file.core (List.hd (snd (inputs call))) in
      check int "order and equality" 2 (List.length use.binding.parameters);
      check bool "selected at this use" true
        (use.evidence = [ Primitive; Equal Integer ]);
      check bool "no handlers" false invoke.handlers
  | _ -> fail "expected a generic helper"

let numeric_evidence () =
  let file =
    entry
      {|fun choose(x : a, y : b) : a where a : Exact, a : Eq, a : Fractional, b : Numeric =
  if x == 0 then 0.5 else x
fun both(x : Rational) = choose(x, x)
main = both(0)|}
  in
  let use, _ = named file.core (Ast.decl_body (fn file "both")) in
  check int "one representation per parameter and a separate equality" 3
    (List.length use.binding.parameters);
  check bool "two parameters can receive the same representation" true
    (use.evidence
    = [ Representation Rationals; Equal Fraction; Representation Rationals ]);
  let file =
    entry
      {|type Box<a, b> = Box(a, b)
implement Eq for Box<a, b> where a : Fractional, a : Exact, b : Fractional = same?
fun same?(_, _) = True
fun both(x : Rational) = Box(x, x) == Box(x, x)
main = both(0)|}
  in
  let impl, provider = List.hd (Type_checker.providers file) in
  let parameters, _ = Core.provider file.core provider in
  check int "one representation per provider parameter" 2
    (List.length parameters);
  check bool "coincident actual arguments don't change the calling convention"
    true
    (Core.comparison file.core (Ast.decl_body (fn file "both"))
    = Some
        (Provided
           {
             from_module = None;
             provider = impl.binding;
             arguments = [ Representation Rationals; Representation Rationals ];
           }))

let exact_fraction () =
  let file =
    entry
      {|fun step(x) = (x + 0.5) / 2
fun other(y : t) : Rational where t : Exact, t : Fractional = step(y)
main = other(1)|}
  in
  let body = Ast.decl_body (fn file "other") in
  let use, _ = named file.core body in
  check int "one representation despite two constraints" 1
    (List.length use.binding.parameters);
  let call, _ = named file.core (Ast.decl_body (List.hd file.values)) in
  check bool "forwarded abstractly" true
    (use.evidence = List.map (fun n -> Evidence.Bound n) call.binding.parameters);
  check bool "only one concrete choice" true
    (call.evidence = [ Representation Rationals ])

let arithmetic_evidence () =
  let file =
    entry
      {|fun ratio(x, y) = -y ^ 2 /. x
fun same(x) = x /. x
fun half(x) = x / 2
main = 0|}
  in
  let selection = Core.operator file.core in
  let body name =
    let decl = fn file name in
    let binding = Core.binding file.core (Ast.decl_name decl) in
    (binding.parameters, Ast.decl_body decl)
  in
  (match body "ratio" with
  | [ x; y ], ({ node = Binary (DivFloat, minus, _); _ } as quotient) -> (
      check bool "operand order, not parameter order" true
        (selection quotient = Divide (Bound y, Bound x));
      check bool "negation keeps the base type" true
        (selection minus = Preserve (Bound y));
      match minus.node with
      | Unary (Negate, power) ->
          check bool "the exponent needs no evidence" true
            (selection power = Preserve (Bound y))
      | _ -> fail "expected negation")
  | _ -> fail "expected two independent representations");
  match (body "same", body "half") with
  | ([ x ], same), ([ y ], half) ->
      check bool "one parameter can supply both inputs" true
        (selection same = Divide (Bound x, Bound x));
      check bool "the divisor defaults independently" true
        (selection half = Divide (Bound y, Representation Integers))
  | _ -> fail "expected one representation for each function"

let default_from_comparison () =
  List.iter
    (fun items ->
      let file =
        entry
          (Printf.sprintf
             {|type Box<a> = Box(List<a>)
implement Eq for Box<a> where a : Fractional = same?
fun same?(_, _) = True
main = Box(%s) == Box([])|}
             items)
      in
      let body = Ast.decl_body (List.hd file.values) in
      match Core.comparison file.core body with
      | Some (Provided { arguments = [ Representation Rationals ]; _ }) -> ()
      | _ -> failf "expected the comparison to select Rational for %s" items)
    [ "[]"; "[1]" ]

(* Two distinct uses can have the same diagnostic location. Give the two
   comparisons one span without changing their operands or their scopes. *)
let orders () =
  let rewrite (program : Ast.program) =
    let same_span (decl : Ast.decl) =
      match decl.node with
      | Function ({ body = { node = Binary (And, a, b); _ } as body; _ } as fn)
        ->
          let b = { b with location = a.location } in
          let body = { body with node = Ast.Binary (And, a, b) } in
          { decl with node = Ast.Function { fn with body } }
      | _ -> decl
    in
    { program with declarations = List.map same_span program.declarations }
  in
  let file =
    List.hd
      (program ~rewrite
         {|fun both(a, b) = a <= a and b <= b
main = both(1, "two")|})
  in
  let decl = fn file "both" in
  let binding = Core.binding file.core (Ast.decl_name decl) in
  match (binding.parameters, (Ast.decl_body decl).node) with
  | [ first; _; second; _ ], Binary (And, a, b) ->
      check bool "same span" true (a.location = b.location);
      check bool "different orders" true (first <> second);
      check bool "first operand's order" true
        (Core.comparison file.core a = Some (Bound first));
      check bool "second operand's order" true
        (Core.comparison file.core b = Some (Bound second));
      let copy = Ast.mk a.location a.node in
      check_raises "a copy doesn't silently get a primitive order" Not_found
        (fun () -> ignore (Core.comparison file.core copy))
  | _ -> fail "expected two independent orders"

let provider () =
  let file =
    entry
      {|constraint Label<a> = fun label(x : a) : String end
implement Label for Int = show
fun show(x) = if x < x then "before" else "same"
main = label(1)|}
  in
  let impl, provider = List.hd (Type_checker.providers file) in
  let parameters, use = Core.provider file.core provider in
  let show = Core.binding file.core (Ast.decl_name (fn file "show")) in
  check bool "function providing this implementation" true
    (show.id = use.binding.id);
  check bool "concrete provider" true (use.typ = Arrow ([ Int ], [], String));
  check bool "implementation supplies both operations" true
    (parameters = [] && use.evidence = [ Primitive; Equal Integer ]);
  let label, _ = named file.core (Ast.decl_body (List.hd file.values)) in
  check int "implementation parameter" 1 (List.length label.binding.parameters);
  check bool "use selects the implementation" true
    (label.evidence
    = [
        Provided { from_module = None; provider = impl.binding; arguments = [] };
      ])

let variables () =
  let file =
    entry
      {|fun identity(x : a) : a = x
fun inferred(x) = identity(x)
main = Pair(identity(1), "two" |> identity())|}
  in
  let variable name =
    let decl = fn file name in
    let definition = Core.binding file.core (Ast.decl_name decl) in
    let body = Ast.decl_body decl in
    match (decl.node, definition.typ) with
    | ( Function { params = [ param ]; _ },
        Arrow ([ (Variable v as input) ], [], result) ) ->
        check bool "parameter" true
          ((Core.binding file.core param.name).typ = input);
        check bool "body" true
          (Core.type_of file.core body = input && result = input);
        v
    | _ -> fail "expected a polymorphic identity"
  in
  check bool "separate binders" false (variable "identity" = variable "inferred");
  let pair = Ast.decl_body (List.hd file.values) in
  let instance arg (typ : Core.ty) =
    let use, _ = named file.core arg in
    check bool "instantiated callee" true (use.typ = Arrow ([ typ ], [], typ));
    check bool "call result" true (Core.type_of file.core arg = typ);
    use.binding.id
  in
  match inputs pair with
  | _, [ left; right ] ->
      check bool "one function" true (instance left Int = instance right String);
      check bool "constructor result" true
        (Core.type_of file.core pair = Data ("Pair.Pair", [ Int; String ]))
  | _ -> fail "expected Pair"

(* Keeping two copies of each child's type doubles the space at every level.
   Check sharing, not just structural equality, even for a small tree. *)
let shared_types () =
  let file =
    entry
      {|fun tree(x) =
  let leaf = Some(x)
      branch = Pair(leaf, leaf)
  in Pair(branch, branch)
main = 0|}
  in
  let doubled child pair =
    let binding = Core.binding file.core (Ast.decl_name child) in
    match Core.type_of file.core pair with
    | Data ("Pair.Pair", [ left; right ]) ->
        check bool
          ("share the type of " ^ binding.name)
          true
          (left == binding.typ && right == binding.typ)
    | _ -> fail "expected a pair type"
  in
  match (Ast.decl_body (fn file "tree")).node with
  | Let ([ Declared leaf; Declared branch ], tree) ->
      doubled leaf (Ast.decl_body branch);
      doubled branch tree
  | _ -> fail "expected two bindings"

(* Each call instantiates a separate type. Its comparison is still the
   same operation, applied to the same inputs. *)
let shared_equality () =
  let file =
    entry
      {|fun leaf() = Pair(1, 2)
fun branch() = Pair(leaf(), leaf())
fun tree() = Pair(branch(), branch())
main = tree() == tree()|}
  in
  let comparison = Ast.decl_body (List.hd file.values) in
  match Core.comparison file.core comparison with
  | Some (Let ([ (leaf, _); (branch, Provided child) ], Provided root)) ->
      check bool "share the leaves" true
        (child.arguments = [ Bound leaf; Bound leaf ]);
      check bool "share the branches" true
        (root.arguments = [ Bound branch; Bound branch ])
  | _ -> fail "expected two local comparisons"

let constructors () =
  let file =
    entry
      {|import Order as O exposing (Order(..))
fun describe(order) =
  match order with
  | O.Less -> Pair(Less, O.Less)
  | _ -> Pair(O.Equal, Greater)
  end
main = describe(Less)|}
  in
  let core = file.core in
  match (Ast.decl_body (fn file "describe")).node with
  | Match
      {
        branches =
          { pattern = { node = PatternQualified (q, _); _ }; body } :: _;
        _;
      } -> (
      let less = Core.constructor core q.name in
      let order : Core.ty = Data ("Order.Order", []) in
      check bool "pattern" true
        (less.owner = Some "Order" && less.name = "Less" && (not less.only)
       && less.typ = order);
      match inputs body with
      | ( pair,
          [
            { node = Constructor bare; _ };
            { node = QualifiedConstructor qualified; _ };
          ] ) ->
          check bool "same constructor in both expressions" true
            (Core.constructor core bare = less
            && Core.constructor core qualified.name = less);
          let result = Core.Data ("Pair.Pair", [ order; order ]) in
          check bool "one constructor, instantiated here" true
            (match Core.callee core pair with
            | Constructor c, _ ->
                c.only && c.owner = Some "Pair"
                && c.typ = Arrow ([ order; order ], [], result)
            | _ -> false)
      | _ -> fail "expected Pair")
  | _ -> fail "expected a qualified pattern"

let fields () =
  let file =
    entry
      {|type Item = Item(active : Bool, name : String, count : Int)
type Other = Other(count : String)
fun reset(item, count) =
  let previous = item.count in Item(..item, active = previous == 0, count)
main = 0|}
  in
  let core = file.core in
  let decl = fn file "reset" in
  let param =
    match decl.node with
    | Function { params = [ _; count ]; _ } -> Core.binding core count.name
    | _ -> fail "expected a count parameter"
  in
  match (Ast.decl_body decl).node with
  | Let ([ Declared previous ], { node = Update { constructor; changes; _ }; _ })
    -> (
      let read = Ast.decl_body previous in
      let label =
        match read.node with
        | Access (_, label) -> label
        | _ -> fail "expected a delayed field read"
      in
      check int "read settled by the update" 2 (Core.field_index core label);
      check bool "type of the read" true (Core.type_of core read = Int);
      check bool "constructor of the copy" true
        (Core.type_of core constructor
        = Arrow ([ Data ("Bool", []); String; Int ], [], Data ("Item", [])));
      match changes with
      | [ Field (first, _); Positional ({ node = Var last; _ } as value) ] ->
          check int "explicit change" 0 (Core.field_index core first);
          check int "shorthand change" 2 (Core.field_index core last);
          check bool "shorthand value" true
            ((Core.reference core value).binding.id = param.id)
      | _ -> fail "expected two fields to change")
  | _ -> fail "expected an update"

let returned_callback () =
  let file =
    entry
      {|effect Clock =
    fun tick() : Int
end
fun select() = tick
fun sample() = select()()
main = 0|}
  in
  let outer = Ast.decl_body (fn file "sample") in
  let inner, _ = inputs outer in
  let select, call = named file.core inner in
  let callback : Core.ty = Arrow ([], [ Group "Clock" ], Int) in
  check bool "select is immediate" true
    (call.suspension = Immediate && select.typ = Arrow ([], [], callback));
  check bool "first call returns an operation" true
    (Core.type_of file.core inner = callback);
  check bool "second call returns its answer" true
    (Core.type_of file.core outer = Int)

(* No backend needs every intermediate type today. Check them even in the
   synthetic functions that run a documentation example or one side of it. *)
let library () =
  let library = Standard_library.modules in
  let program = get (Docs.Reference.library_program ~library) in
  let examples =
    get
      (Docs.Reference.check_examples ~library program
         (Docs.Reference.of_library program))
  in
  (* The argument may use fewer groups than its parameter allows. Ordinary
     types, including the identities of unsolved variables, must agree. *)
  let rec agrees (a : Core.ty) (b : Core.ty) =
    match (a, b) with
    | Data (n, xs), Data (m, ys) -> n = m && List.equal agrees xs ys
    | Arrow (xs, _, x), Arrow (ys, _, y) ->
        List.equal agrees xs ys && agrees x y
    | _ -> a = b
  in
  let inspect (file : Type_checker.checked) =
    let core = file.core in
    let type_of (expr : Ast.expr) =
      try Core.type_of core expr
      with Not_found ->
        failf "no type at %s" (Common.Location.to_string expr.location)
    in
    let rec visit (expr : Ast.expr) =
      let result = type_of expr in
      (match expr.node with
      | Var _ | QualifiedVar _ ->
          let use = Core.reference core expr in
          if List.compare_lengths use.evidence use.binding.parameters <> 0 then
            failf "wrong number of implicit arguments at %s"
              (Common.Location.to_string expr.location)
      | Call _ | Pipe _ -> (
          let callee, args = inputs expr in
          match type_of callee with
          | Arrow (params, _, answer)
            when List.compare_lengths params args = 0 && result = answer ->
              List.iter2
                (fun param arg ->
                  if not (agrees param (type_of arg)) then
                    failf "argument disagrees with its parameter at %s"
                      (Common.Location.to_string arg.location))
                params args
          | _ ->
              failf "call disagrees with its callee at %s"
                (Common.Location.to_string expr.location))
      | _ -> ());
      List.iter visit (Ast.children expr)
    in
    List.iter (fun d -> visit (Ast.decl_body d)) (file.functions @ file.values)
  in
  List.iter inspect program.modules;
  List.iter
    (fun (examples : Type_checker.examples) -> inspect examples.file)
    examples

let () =
  run "Core"
    [
      ( "bindings",
        [
          test_case "same name, different captures" `Quick locals;
          test_case "one definition, different instances" `Quick instances;
          test_case "a general function in a top-level value" `Quick
            function_value;
          test_case "aliases and handler heads" `Quick aliases;
          test_case "a parenthesized constrained callee" `Quick evidence;
          test_case "one numeric representation per parameter" `Quick
            numeric_evidence;
          test_case "exact fractions from a generic caller" `Quick
            exact_fraction;
          test_case "arithmetic representations in operand order" `Quick
            arithmetic_evidence;
          test_case "a comparison can change the numeric default" `Quick
            default_from_comparison;
          test_case "one span, two orders" `Quick orders;
          test_case "an implementation adapts its provider" `Quick provider;
        ] );
      ( "types",
        [
          test_case "separate variables and instantiations" `Quick variables;
          test_case "sharing in repeated pairs" `Quick shared_types;
          test_case "sharing equality of separate instances" `Quick
            shared_equality;
          test_case "the arrows of a returned callback" `Quick returned_callback;
          test_case "a delayed read and a shorthand update" `Quick fields;
          test_case "constructors in patterns and expressions" `Quick
            constructors;
          test_case "calls in the library and its examples" `Quick library;
        ] );
    ]
