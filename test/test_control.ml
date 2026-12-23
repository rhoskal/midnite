open Alcotest
open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> fail d.message

let checked ?(path = "main.nite") source =
  let library = Standard_library.modules in
  let files =
    { Loader.read = (fun _ -> Error "missing"); list = (fun _ -> []) }
  in
  let files = get (Loader.load ~library ~path ~source ~files) in
  let program = get (Type_checker.check_program ~library files) in
  List.hd (List.rev program.modules)

let inspect (entry : Type_checker.checked) name =
  let fn = List.find (fun d -> (Ast.decl_name d).node = name) entry.functions in
  Control.function_body ~name (Ast.decl_body fn)

let text source (at : Common.Location.t) =
  String.sub source at.span.start (at.span.stop - at.span.start)

let examples =
  lazy
    (let path = "Language/Evaluation.nite" in
     let source = In_channel.with_open_bin path In_channel.input_all in
     (inspect (checked ~path source), text source))

(* Read off the calls that supply the last call, whether named or inline. *)
let inputs () =
  let example, written = Lazy.force examples in
  let rec before (path : Control.t) =
    match path with
    | Define ({ node = Value { body; _ }; _ }, next) -> body :: before next
    | Call { callee; arguments; _ } -> callee :: arguments
    | _ -> fail "expected value bindings followed by a call"
  in
  let computed expr =
    match Control.expression expr with
    | Call site -> Some (written site.location)
    | Return { node = Var _; _ } -> None
    | _ -> fail "expected a call or a name"
  in
  let order name expected =
    let path, _ = example name in
    check (list string) name expected (List.filter_map computed (before path))
  in
  let choose = {|choose(note, "first")|} in
  let input = {|note("input")|} and extra = {|note("extra")|} in
  List.iter
    (fun name -> order name [ choose; input; extra ])
    [ "direct"; "piped"; "ordered" ];
  order "bound" [ input; choose; extra ]

let fallible_argument () =
  let example, written = Lazy.force examples in
  match example "fallible_argument" with
  | Call { arguments = [ first; second ]; _ }, [] -> (
      check string "outside the step" "note(3)" (written second.location);
      match Control.expression first with
      | On_success
          { value; success; payload; next = Define (binding, Call last) } ->
          check string "tested once" "Err(note(1))" (written value.location);
          check string "constructor" "Ok" success.node;
          check string "inside it" "n" (written payload.location);
          check string "next binding only on success" "next = note(n + 1)"
            (written binding.location);
          check string "answer on success" "Ok(note(next + 1))"
            (written last.location)
      | _ -> fail "expected a step with the rest of the let on success")
  | _ -> fail "expected two arguments"

let fallible_tail () =
  let source =
    {|fun retry(n) =
  let
    Result.Ok(x) <- if n == 0 then Ok(1) else retry(n - 1)
  in
  x |> retry()
main = 0|}
  in
  match inspect (checked source) "retry" with
  | On_success { value; next = Recur site; _ }, [ turn ] -> (
      check string "loop" "x |> retry()" (text source turn.location);
      check bool "same site" true (site = turn);
      match Control.expression value with
      | If (_, _, Call call) ->
          check string "still needs testing" "retry(n - 1)"
            (text source call.location)
      | _ -> fail "expected an ordinary call before the test")
  | _ -> fail "expected only the call after in to loop"

let evidence () =
  let file =
    checked
      {|fun swap(x : a, y : b, n : Int) : Bool where a : Comparable, b : Comparable =
  if n == 0 then x <= x and y <= y else y |> swap(x, n - 1)
main = True|}
  in
  let _, turns = inspect file "swap" in
  match (file.evidence.parameters, turns) with
  | [ (_, [ first; second ]) ], [ turn ] -> (
      match List.assoc_opt turn.callee.location file.evidence.arguments with
      | Some [ Bound a; Bound b ] ->
          check (pair int int) "orders on the next turn" (second, first) (a, b)
      | _ -> fail "expected two evidence arguments at the piped callee")
  | _ -> fail "expected two evidence parameters and one turn"

(* The numbers distinguish the call sites. We never run this function. *)
let branches () =
  let source =
    {|effect Read = fun read() : Int end
fun visit(n) =
  let
    fun later() = visit(0)
    saved = visit(1)
  in
  if visit(2) then
    visit(3) and (4 |> visit())
  else
    match visit(5) with
    | True -> visit(6) or visit(7)
    | False -> handle visit(read()) with | read() -> n end
    end
main = 0|}
  in
  let _, turns = inspect (checked source) "visit" in
  check (list string) "only the selected right sides, in branch order"
    [ "4"; "7" ]
    (List.concat_map
       (fun (site : Control.call) ->
         List.map
           (fun (arg : Ast.expr) -> text source arg.location)
           site.arguments)
       turns)

let () =
  run "Control"
    [
      ( "answers",
        [
          test_case "calls before the last call" `Quick inputs;
          test_case "failure answers one argument" `Quick fallible_argument;
          test_case "only the call after the step is a loop" `Quick
            fallible_tail;
          test_case "a loop turn can swap its evidence" `Quick evidence;
          test_case "branches share an answer, handlers do not" `Quick branches;
        ] );
    ]
