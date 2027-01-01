open Alcotest
open Frontend
open Semantics
open Ordered

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> fail d.message

let source path = In_channel.with_open_bin path In_channel.input_all

let check_program ?(path = "main.nite") ~library text =
  let read path =
    try Ok (source path) with Sys_error message -> Error message
  in
  let list path =
    try Array.to_list (Sys.readdir path) with Sys_error _ -> []
  in
  Result.bind
    (Loader.load ~library ~path ~source:text ~files:{ read; list })
    (Type_checker.check_program ~library)

let program ?path text =
  get (check_program ?path ~library:Standard_library.modules text)

let checked ?path text = List.hd (List.rev (program ?path text).modules)

let lower_function (file : Type_checker.checked) name =
  let decl =
    List.find (fun d -> (Ast.decl_name d).node = name) file.functions
  in
  lower file.core decl

(* The checker can widen an allowance at a destination. Check ordinary types,
   including variable identity, not the spelling of effect parameters. *)
let rec agrees (a : Core.ty) (b : Core.ty) =
  a == b
  ||
  match (a, b) with
  | Data (n, xs), Data (m, ys) -> n = m && List.equal agrees xs ys
  | Arrow (xs, _, x), Arrow (ys, _, y) -> List.equal agrees xs ys && agrees x y
  | _ -> a = b

module Scope = Liveness.Values

let add scope binding = Scope.add (Local (Source binding)) scope
let implicit scope id = Scope.add (Evidence id) scope

(* Walk forwards. Enter a closure with only its captures and inputs. At every
   potential wait, drop everything but the reported payload. A missing value
   will fail at its next use. Check all paths, not just the ones tests run. *)
let verify (file : Type_checker.checked) =
  let declarations = file.functions @ file.values in
  let global scope token = add scope (Core.binding file.core token) in
  let globals =
    List.fold_left
      (fun scope d -> global scope (Ast.decl_name d))
      Scope.empty declarations
    |> fun scope ->
    List.fold_left
      (fun scope (d : Ast.capability) -> global scope d.member.name)
      scope file.capabilities
  in
  let declaration d =
    let definition = lower file.core d in
    let live = Liveness.analyze definition in
    let at = Common.Location.to_string d.location in
    let require condition message =
      if not condition then failf "%s: %s" at message
    in
    let temporaries = Hashtbl.create 16 and sites = Hashtbl.create 16 in
    let same a b = require (agrees a b) "wrong ordinary type" in
    let bind scope name typ =
      same (name_type name) typ;
      (match name with
      | Temporary t ->
          require (not (Hashtbl.mem temporaries t.index)) "duplicate temporary";
          Hashtbl.add temporaries t.index typ
      | Source b -> require (b.scope = Lexical) "local marked as global");
      Scope.add (Local name) scope
    in
    let read scope name =
      let global =
        match name with
        | Source { kind = Foreign _ | Operation _; _ } -> true
        | Source b -> b.id.owner <> file.name || Scope.mem (Local name) globals
        | Temporary _ -> false
      in
      if not (global || Scope.mem (Local name) scope) then
        match name with
        | Source b -> failf "%s: unavailable input %s" at b.name
        | Temporary t -> failf "%s: unavailable input %%%d" at t.index
    in
    let operand scope typ = function
      | Read name -> (
          read scope name;
          match name with
          | Temporary t -> same (Hashtbl.find temporaries t.index) typ
          | Source b ->
              if b.kind = Value then same b.typ typ;
              require (b.parameters = []) "unbound evidence on a value")
      | Literal (Generic { parameter; _ }) ->
          require
            (Scope.mem (Evidence parameter) scope)
            "out-of-scope numeric representation"
      | Literal _ -> ()
      | Constructor c -> same c.typ typ
    in
    let atom scope a = operand scope a.typ a.node in
    let rec evidence scope (arg : Evidence.argument) =
      match arg with
      | Bound id ->
          require (Scope.mem (Evidence id) scope) "out-of-scope evidence"
      | Representation _ | Primitive | Rational_order | Equal _ -> ()
      | Elements item -> evidence scope item
      | Provided { arguments; _ } -> List.iter (evidence scope) arguments
      | Let (bindings, result) ->
          let bind scope (id, arg) =
            evidence scope arg;
            implicit scope id
          in
          evidence (List.fold_left bind scope bindings) result
    in
    let supply scope (use : Core.reference) =
      require
        (List.compare_lengths use.binding.parameters use.evidence = 0)
        "wrong evidence arity";
      List.iter (evidence scope) use.evidence
    in
    let reference scope (use : Core.reference) =
      read scope (Source use.binding);
      supply scope use
    in
    let calls = ref 0 in
    let application scope typ (arrow : Core.ty) args =
      incr calls;
      match arrow with
      | Arrow (params, _, result) ->
          same result typ;
          require (List.compare_lengths params args = 0) "wrong arity";
          List.iter2
            (fun param a ->
              atom scope a;
              same param a.typ)
            params args
      | _ -> failf "%s: non-callable target" at
    in
    let rec body scope self can_park tail typ path =
      let next scope = body scope self can_park tail typ in
      match path with
      | Bind (name, step, rest) ->
          let after = operation scope can_park false step in
          next (bind after name step.typ) rest
      | Block (name, block, rest) ->
          let after = body scope None can_park false block.typ block.node in
          next (bind (Scope.inter scope after) name block.typ) rest
      | Define (b, fn, rest) ->
          named scope b fn;
          next (add scope b) rest
      | Finish step ->
          same typ step.typ;
          operation scope can_park tail step
      | Recur { callee; arguments; _ } ->
          (match self with
          | Some (id, captures, used) when tail && id = callee.binding.id ->
              used := true;
              require
                (Scope.subset captures scope)
                "missing capture on next turn"
          | _ -> failf "%s: turn outside its function" at);
          supply scope callee;
          application scope typ callee.typ arguments;
          scope
      | Assert { condition; next = rest; _ } ->
          atom scope condition;
          same (Data ("Bool", [])) condition.typ;
          next scope rest
      | If (test, yes, no) ->
          atom scope test;
          same (Data ("Bool", [])) test.typ;
          Scope.inter (next scope yes) (next scope no)
      | Match (subject, branches) ->
          atom scope subject;
          List.fold_left
            (fun common (p, arm) ->
              let constant scope (x : literal) equal =
                (match x with
                | Generic { parameter; _ } -> evidence scope (Bound parameter)
                | _ -> ());
                Option.iter (evidence scope) equal;
                scope
              in
              Scope.inter common
                (next (fold_bindings ~constant add scope p) arm))
            scope branches
      | Unpack (p, value, rest) ->
          atom scope value;
          next (fold_bindings add scope p) rest
      | On_success { value; success; payload; next = rest } ->
          atom scope value;
          (match (success.typ, value.typ, typ) with
          | ( Arrow ([ _ ], _, result),
              Data (a, _ :: errors),
              Data (b, _ :: others) ) ->
              same result value.typ;
              require
                (a = b && List.equal agrees errors others)
                "failure at wrong destination"
          | _ -> failf "%s: invalid step" at);
          Scope.inter scope (next (fold_bindings add scope payload) rest)
    and named scope (binding : Core.binding) fn =
      let inputs = List.fold_left implicit Scope.empty binding.parameters in
      let inputs =
        if binding.scope = Lexical then add inputs binding else inputs
      in
      function_ scope (Some binding) inputs true binding.typ fn
    and function_ scope self inputs tail signature fn =
      let plain =
        match self with Some b -> b.has_plain_entry | None -> false
      in
      require
        (fn.entry = if plain then Core.plain else Core.general)
        "wrong entry contract";
      let captures = Liveness.captures live fn in
      require (Scope.subset captures scope) "unavailable capture";
      let params =
        match signature with
        | Arrow (params, _, result) ->
            same result fn.result.typ;
            params
        | _ -> failf "%s: expected a function" at
      in
      let param scope typ = function
        | None -> scope
        | Some b -> bind scope (Source b) typ
      in
      let entry =
        List.fold_left2 param (Scope.union inputs captures) params fn.params
      in
      let used = ref false in
      let loop = Option.map (fun b -> (b.Core.id, captures, used)) self in
      ignore (body entry loop (not plain) tail fn.result.typ fn.result.node);
      require (fn.loop = !used) "loop marker disagrees with its turns"
    and operation scope can_park tail step =
      let input = atom scope in
      match step.node with
      | Atom value ->
          operand scope step.typ value;
          scope
      | Bind_evidence use ->
          reference scope use;
          same step.typ use.typ;
          scope
      | Not a | Field (a, _) ->
          input a;
          scope
      | Negate (a, kind) ->
          input a;
          same step.typ a.typ;
          evidence scope kind;
          scope
      | Binary (op, a, b, selection) ->
          require (op <> And && op <> Or) "eager Boolean operator";
          input a;
          input b;
          (match selection with
          | Direct -> ()
          | Compare arg -> evidence scope arg
          | Preserve kind ->
              evidence scope kind;
              same step.typ a.typ;
              same (if op = Pow then Int else a.typ) b.typ
          | Divide (x, y) ->
              evidence scope x;
              evidence scope y;
              same step.typ (if op = DivExact then Rational else Float));
          scope
      | List xs ->
          List.iter input xs;
          scope
      | Update (_, base, changes) ->
          input base;
          List.iter (fun (_, a) -> input a) changes;
          scope
      | Call call -> (
          require (not (Hashtbl.mem sites call.site)) "duplicate call site";
          Hashtbl.add sites call.site ();
          let plain =
            match call.target with
            | Named use ->
                reference scope use;
                use.binding.has_plain_entry
            | Construct _ -> true
            | Computed a ->
                input a;
                false
          in
          require
            (call.invocation = if plain then Core.plain else Core.general)
            "wrong callee convention";
          application scope step.typ (target_type call.target) call.arguments;
          match (can_park && not plain, tail, Liveness.at_call live call) with
          | false, _, Immediate | true, true, Forward -> scope
          | true, false, Resume names ->
              require (Scope.subset names scope) "saving unavailable values";
              names
          | _ -> failf "%s: wrong continuation" at)
      | Lambda fn ->
          function_ scope None Scope.empty true step.typ fn;
          scope
      | Handle { initial; target; answers } ->
          let inputs, with_state =
            match initial with
            | None -> (Scope.empty, Fun.id)
            | Some (state, seed) ->
                input seed;
                ( bind Scope.empty (Source state) seed.typ,
                  fun t -> Core.Data ("Pair.Pair", [ t; state.typ ]) )
          in
          same step.typ (with_state target.typ);
          List.iter
            (fun (op, fn) ->
              reference scope op;
              match op.typ with
              | Arrow (args, groups, result) ->
                  let signature =
                    Core.Arrow (args, groups, with_state result)
                  in
                  function_ scope None inputs (initial = None) signature fn
              | _ -> fail "expected an operation")
            answers;
          let forward = tail && initial = None in
          Scope.inter scope
            (body scope None can_park forward target.typ target.node)
    in
    (match definition with
    | Function (b, fn) -> named Scope.empty b fn
    | Value (b, result) ->
        require (entry definition = Core.plain) "non-plain initializer";
        ignore (body Scope.empty None false true b.typ result.node));
    let rec count n (expr : Ast.expr) =
      let n = match expr.node with Call _ | Pipe _ -> n + 1 | _ -> n in
      List.fold_left count n (Ast.children expr)
    in
    require (!calls = count 0 (Ast.decl_body d)) "changed the number of calls"
  in
  List.iter declaration declarations

let library () =
  let library = Standard_library.modules in
  let program = get (Docs.Reference.library_program ~library) in
  let examples =
    get
      (Docs.Reference.check_examples ~library program
         (Docs.Reference.of_library program))
  in
  List.iter verify program.modules;
  List.iter
    (fun (examples : Type_checker.examples) -> verify examples.file)
    examples

let fixture path = checked ~path (source path)
let evaluation = lazy (fixture "Language/Evaluation.nite")

let execute suite () =
  let path = Filename.concat (Sys.getcwd ()) suite in
  Ordered_eval.run (program ~path (source path))

let assertion_failure () =
  let file = program "main = let assert (1 == 2) assert False in 42" in
  check_raises "the first failure, with the whole condition"
    (Failure "assertion failed at main.nite:1:19: (1 == 2)") (fun () ->
      Ordered_eval.run file)

let examples () =
  verify (Lazy.force evaluation);
  List.iter
    (fun path -> verify (fixture path))
    [
      "Language/EvaluationTest.nite";
      "Language/ArithmeticTest.nite";
      "Language/ArithmeticSafetyTest.nite";
      "Language/ConversionTest.nite";
      "Language/Fractions.nite";
      "Language/LiteralTest.nite";
      "cli.t/loop.nite";
      "cli.t/evidence/functions.nite";
      "cli.t/tasks/state.nite";
      "http.t/src/Reservations.nite";
      "http.t/test/ConcurrencyTest.nite";
    ]

(* Compare the actual answers handed to the final application, not just the
   order of its earlier calls. Source binders and fresh temporaries differ. *)
let piping () =
  let inspect fn expected =
    let rec steps made = function
      | Bind (n, { node = Call { arguments; _ }; _ }, rest) ->
          let tag =
            match (List.hd (List.rev arguments)).node with
            | Literal (String s) -> s
            | _ -> fail "expected a string argument"
          in
          steps ((n, tag) :: made) rest
      | Finish { node = Call { target; arguments; _ }; _ } ->
          let read = function
            | Read n -> List.assoc n made
            | _ -> fail "expected a name"
          in
          let callee =
            match target with
            | Named use -> List.assoc (Source use.binding) made
            | Computed value -> read value.node
            | Construct _ -> fail "expected a function"
          in
          check (list string) fn expected (List.rev_map snd made);
          check (list string) "received arguments"
            [ "first"; "input"; "extra" ]
            (callee :: List.map (fun arg -> read arg.node) arguments)
      | _ -> fail "expected three calls and a final application"
    in
    match lower_function (Lazy.force evaluation) fn with
    | Function (_, fn) -> steps [] fn.result.node
    | _ -> fail "expected a function"
  in
  List.iter
    (fun name -> inspect name [ "first"; "input"; "extra" ])
    [ "direct"; "piped"; "ordered" ];
  inspect "bound" [ "input"; "first"; "extra" ]

(* An order can be needed after a wait, even by a transfer rather than an
   ordinary call. Private names inside a compound argument aren't captures. *)
let evidence () =
  verify
    (checked
       {|constraint Valid<a> = fun valid(x : a) : Bool end
implement Valid for List<a> where a : Valid = all
fun all(xs) = List.all?(xs, valid)
fun after(f, x) = Pair(f(), valid([[x]]))
fun compare(f, a, b) = a <= f(b)
fun loop(x : a, y : b, n : Int, step : (Int) uses e -> Int) uses e : Bool
    where a : Comparable, b : Comparable =
  if n == 0 then x <= x and y <= y else loop(y, x, step(n), step)
main = 0|})

let choices () =
  (* Duplicating the rest in each branch would double it at every binding. *)
  let count = 2_000 in
  let steps =
    String.concat ""
      (List.init count (fun i ->
           Printf.sprintf "  x%d = if flag then f(x%d) else f(%d)\n" (i + 1) i i))
  in
  verify
    (checked
       (Printf.sprintf "fun many(flag, f) = let x0 = 0\n%sin x%d\nmain = 0"
          steps count))

(* When building this list, earlier elements survive both arms of each
   choice. Copying that set at every join costs quadratic space even if the
   code itself is linear. Measure analysis only, not checking or printing. *)
let growth make =
  let allocated count =
    let definition =
      lower_function (checked (make count ^ "\nmain = 0")) "many"
    in
    let before = Gc.allocated_bytes () in
    ignore (Liveness.analyze definition);
    Gc.allocated_bytes () -. before
  in
  let small = allocated 512 and large = allocated 2048 in
  check bool "four times the size, under eight times the allocation" true
    (large < 8. *. small)

let shared_payloads () =
  growth (fun count ->
      let elements =
        List.init count (fun i ->
            Printf.sprintf "if flag then f(%d) else f(0)" i)
      in
      "fun many(f, flag) = [" ^ String.concat ", " elements ^ "]")

(* Even bindings are needed after the block; odd ones disappear one at a time
   inside it. Rebuilding their union at every f used to copy most of the set. *)
let interleaved block =
  growth (fun count ->
      let bindings =
        List.init (2 * count) (fun i -> Printf.sprintf "x%d = %d" i i)
      in
      let calls =
        List.init count (fun i -> Printf.sprintf "f(x%d)" ((2 * i) + 1))
      in
      let outer = List.init count (fun i -> Printf.sprintf "x%d" (2 * i)) in
      Printf.sprintf "fun many(f, flag) = let\n%s\nr = %s\nin Pair(r, [%s])"
        (String.concat "\n" bindings)
        (block calls) (String.concat ", " outer))

let interleaved_payloads () =
  interleaved (fun calls ->
      "if flag then [" ^ String.concat ", " calls ^ "] else []")

(* A growing arm shares the even-numbered inputs at every depth, whichever
   side of the choice it appears on. *)
let nested_arms () =
  let nest before after =
    interleaved (fun calls ->
        String.concat "" (List.map before calls)
        ^ "0"
        ^ String.concat "" (List.map after calls))
  in
  nest (Fun.const "if flag then ") (Printf.sprintf " else %s");
  nest (Printf.sprintf "if flag then %s else ") (Fun.const "");
  nest
    (Fun.const "match flag with | True -> ")
    (Printf.sprintf " | False -> %s end")

(* The checker need not accept every safe program. Run every one it does
   accept on concrete inputs, without consulting signs or branch facts. *)
let arithmetic_programs bodies =
  let accepted = ref 0 in
  let number n = Literal.Int (Z.of_int n) in
  let exercise body =
    let source =
      Printf.sprintf
        "fun f(x : Int, n : Int, flag : Int) =\n\
        \  let b = flag == 0 d = x r = x / 2 in %s\n\
         main = 0"
        body
    in
    match check_program ~library:[] source with
    | Error d
      when List.exists
             (fun prefix -> String.starts_with ~prefix d.message)
             [ "the divisor of"; "this exponent"; "this base"; "rational zero" ]
      ->
        ()
    | Error d -> fail (Common.Diagnostics.render ~source d)
    | Ok program ->
        incr accepted;
        let call = Ordered_eval.call program "f" in
        for x = -3 to 3 do
          for n = -3 to 3 do
            for flag = 0 to 1 do
              try call [ number x; number n; number flag ] with
              | Failure msg
                when String.starts_with ~prefix:"assertion failed at" msg ->
                  (* A false assertion stops before the partial operation. *)
                  ()
              | exn ->
                  failf "%s\nf(%d, %d, %d): %s" source x n flag
                    (Printexc.to_string exn)
            done
          done
        done
  in
  List.iter exercise bodies;
  Printf.printf "Executed %d of %d programs\n" !accepted (List.length bodies);
  if !accepted = 0 || !accepted = List.length bodies then
    fail "expected both safe and unsafe programs"

let combinations xs ys make =
  List.concat_map (fun x -> List.concat_map (make x) ys) xs

let arithmetic_expressions () =
  let terms =
    [
      "x"; "n"; "0"; "1"; "-1"; "(x * n)"; "(x ^ 2)"; "(x div 2)"; "(n mod -2)";
    ]
  in
  combinations terms terms (fun left right ->
      [
        left ^ " + " ^ right;
        left ^ " - " ^ right;
        left ^ " * " ^ right;
        left ^ " div " ^ right;
        left ^ " mod " ^ right;
        "if b then " ^ left ^ " else " ^ right;
        "match x with | 0 -> " ^ left ^ " | _ -> " ^ right ^ " end";
      ])
  |> List.concat_map (fun e -> [ "1 / (" ^ e ^ ")"; "x ^ (" ^ e ^ ")" ])
  |> arithmetic_programs

let guarded_arithmetic guards =
  List.concat_map
    (fun guard ->
      let g = "(" ^ guard ^ ")" in
      [
        g ^ " and 1 mod x == 0";
        g ^ " or 1 div x == 0";
        "let assert " ^ g ^ " in 1 / d";
        "if " ^ g ^ " then 0 else 1 / x";
        "if " ^ g ^ " then n ^ x else 0";
        "if " ^ g ^ " then 0 else n ^ -x";
        "if " ^ g ^ " then r ^ n else 0";
        "if " ^ g ^ " then 0 else r ^ n";
      ])
    guards
  |> arithmetic_programs

let arithmetic_comparisons () =
  (* Bounds with every possible set of signs, on either side. *)
  let bounds =
    [ "-2"; "0"; "2"; "n * n"; "-(n * n)"; "(if b then -1 else 1)"; "n" ]
  in
  combinations bounds [ "=="; "/="; "<"; "<="; ">"; ">=" ] (fun bound op ->
      [ "x " ^ op ^ " " ^ bound; bound ^ " " ^ op ^ " x" ])
  |> guarded_arithmetic

let arithmetic_paths () =
  let tests =
    [
      "b";
      "x == 0";
      "not (d == 0)";
      "x >= 1";
      "x < 0";
      "n >= 0";
      "n < 0";
      "n > 1";
      "r == 0";
      "r /= 0";
      "r >= 0.5";
      "r <= -0.5";
    ]
  in
  combinations tests tests (fun left right ->
      [
        left ^ " and " ^ right;
        left ^ " or " ^ right;
        "if b then " ^ left ^ " else " ^ right;
      ])
  |> guarded_arithmetic

let () =
  run "Ordered"
    [
      ( "arithmetic safety",
        [
          test_case "computed divisors and exponents" `Quick
            arithmetic_expressions;
          test_case "comparisons against signed bounds" `Quick
            arithmetic_comparisons;
          test_case "alternative paths through a guard" `Quick arithmetic_paths;
        ] );
      ( "destinations",
        [
          test_case "function and argument order" `Quick piping;
          test_case "a false assertion stops here" `Quick assertion_failure;
          test_case "execute evaluation tests with trimmed frames" `Quick
            (execute "Language/EvaluationTest.nite");
          test_case "execute arithmetic with trimmed frames" `Quick
            (execute "Language/ArithmeticTest.nite");
          test_case "execute guarded and checked arithmetic" `Quick
            (execute "Language/ArithmeticSafetyTest.nite");
          test_case "execute conversions and rounding" `Quick
            (execute "Language/ConversionTest.nite");
          test_case "execute arbitrary-precision integer tests" `Quick
            (execute "Language/IntegerTest.nite");
          test_case "execute numeric literals and patterns with trimmed frames"
            `Quick
            (execute "Language/LiteralTest.nite");
          test_case "execute exact rational tests" `Quick
            (execute "Language/RationalTest.nite");
          test_case "execute signed shifts and explicit word widths" `Quick
            (execute "Library/BitwiseTest.nite");
          test_case "execute floating functions and formatting" `Quick
            (execute "Library/FloatTest.nite");
          test_case "execute generic numeric functions" `Quick
            (execute "Library/NumericTest.nite");
          test_case "execute equality tests with trimmed frames" `Quick
            (execute "Language/EqualityTest.nite");
          test_case "compare opaque keys after trimming the caller" `Quick
            (execute "equality.t/test/RulesTest.nite");
          test_case "evaluation, loops, handlers and HTTP" `Quick examples;
          test_case "library and documentation examples" `Quick library;
          test_case "evidence after a wait" `Quick evidence;
          test_case "shared suffix of each choice" `Slow choices;
          test_case "shared resumption payloads" `Slow shared_payloads;
          test_case "interleaved resumption payloads" `Slow interleaved_payloads;
          test_case "shared destinations in nested arms" `Slow nested_arms;
        ] );
    ]
