open Alcotest
open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> fail d.message

let program source =
  let library = Standard_library.modules in
  let files =
    { Loader.read = (fun _ -> Error "missing"); list = (fun _ -> []) }
  in
  let files = get (Loader.load ~library ~path:"main.nite" ~source ~files) in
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
  check bool "no editor index" true (file.occurrences = []);
  let inside name =
    match (Ast.decl_body (fn file name)).node with
    | Let ([ Declared decl ], body) ->
        let definition = Core.binding file.core (Ast.decl_name decl) in
        let observe, call = named file.core body in
        check bool "callback" true
          (observe.binding.kind = Value && call.suspension = May_suspend);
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
  let fun apply(f) = f(1) + 1 in Pair(apply(fn (x) -> x), apply(step))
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
          check bool "no specialization from a single use" true
            (first.suspension = May_suspend && second.suspension = May_suspend)
      | _ -> fail "expected Pair")
  | _ -> fail "expected a local function"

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
  match (Ast.decl_body (fn file "both")).node with
  | Handle { target; branches = branch :: _; _ } ->
      let answer = Core.reference file.core branch.operation in
      check bool "operation slot" true
        (answer.binding.kind = Operation { group = "File.Read"; slot = 1 });
      check bool "handler" true (definition.id = answer.binding.id);
      List.iter
        (fun arg ->
          let use, call = named file.core arg in
          check bool "same operation" true (definition.id = use.binding.id);
          check bool "handled here, not pure here" true call.handlers)
        (snd (inputs target))
  | _ -> fail "expected a handler"

let evidence () =
  let file =
    entry
      {|fun compare(n, observe) =
  let fun before(a, b) = a < b in observe((before)(n, 1))
main = 0|}
  in
  match (Ast.decl_body (fn file "compare")).node with
  | Let (_, call) ->
      let use, invoke = named file.core (List.hd (snd (inputs call))) in
      check int "one implicit parameter" 1 (List.length use.binding.parameters);
      check bool "selected at this use" true (use.evidence = [ Primitive ]);
      check bool "no handlers" false invoke.handlers
  | _ -> fail "expected a generic helper"

let () =
  run "Core"
    [
      ( "bindings",
        [
          test_case "same name, different captures" `Quick locals;
          test_case "one definition, different instances" `Quick instances;
          test_case "aliases and handler heads" `Quick aliases;
          test_case "a parenthesized constrained callee" `Quick evidence;
        ] );
    ]
