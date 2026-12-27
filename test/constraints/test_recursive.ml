open Alcotest
open Frontend
open Semantics
open Types

(* Run the type constructors forwards on sets of available operations. No
   prerequisite inference, simplification or rule lookup from the compiler. *)
let numbered = Custom "K.Numbered"
let ordered = [ Eq; Comparable ]

let profiles =
  [ []; [ Eq ]; ordered; [ numbered ]; [ Eq; numbered ]; numbered :: ordered ]

let arguments =
  [
    ("a", fun (a, _) -> a);
    ("b", fun (_, b) -> b);
    ("() -> b", fun _ -> []);
    ("List<a>", fun (a, _) -> if List.mem Eq a then [ Eq ] else []);
    ("K.Key<b>", fun (_, b) -> if List.mem numbered b then ordered else []);
    ( "I.Interval<a>",
      fun (a, _) -> if List.mem Comparable a then ordered else [] );
    ("P.Projection<a, b>", fun _ -> [ Eq ]);
    ( "Pair<K.Key<a>, I.Interval<b>>",
      fun (a, b) ->
        if List.mem numbered a && List.mem Comparable b then [ Eq ] else [] );
  ]

let pairs xs = List.concat_map (fun x -> List.map (fun y -> (x, y)) xs) xs

(* Each step changes the two arguments independently. At any depth the
   value can end, carrying [a] on the left or [b] on the right. The other
   parameter occurs in a projection, which can always be compared. *)
let system i left right =
  let declare name stop marker other ((x, _), (y, _)) =
    Printf.sprintf
      "type %s%d<a, b> = End%s%d(%s, P.Projection<Int, %s>) | \
       Next%s%d(%s%d<%s, %s>)\n"
      name i name i stop marker name i other i x y
  in
  let source =
    declare "Left" "a" "b" "Right" left ^ declare "Right" "b" "a" "Left" right
  in
  let rec possible seen side ((a, b) as args) =
    let state = (side, args) in
    (* A repeated state has exactly the same remaining observations. *)
    List.mem state seen
    ||
    let item, ((_, f), (_, g)) =
      if side = `Left then (a, left) else (b, right)
    in
    let next = if side = `Left then `Right else `Left in
    List.mem Eq item && possible (state :: seen) next (f args, g args)
  in
  (source, possible [])

let rules source =
  let get = function
    | Ok value -> value
    | Error (d : Common.Diagnostics.t) -> fail d.message
  in
  let library = Standard_library.modules in
  let read path =
    try Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error error -> Error error
  in
  let list dir = Array.to_list (Sys.readdir dir) in
  let files =
    get
      (Loader.load ~library ~files:{ read; list }
         ~path:"../equality.t/generated.nite" ~source)
  in
  let program = get (Type_checker.check_program ~library files) in
  (List.hd (List.rev program.modules)).type_declarations

let agrees () =
  let show ops = String.concat ", " (List.map constraint_name ops) in
  let clients = pairs profiles and changes = pairs arguments in
  let batch left =
    let systems = List.mapi (fun i right -> system i left right) changes in
    let declarations =
      rules
        ("import Interval as I\nimport Key as K\nimport Projection as P\n"
        ^ String.concat "" (List.map fst systems)
        ^ "main = 0")
    in
    let check (source, possible) (decl : Type_checker.type_declaration) =
      let admits (a, b) =
        match decl.equality with
        | None -> false
        | Some (Implemented _) -> fail "unexpected explicit implementation"
        | Some (Derived needs) ->
            List.for_all
              (function
                | "a", op -> List.mem op a
                | "b", op -> List.mem op b
                | name, _ -> failf "unknown parameter %s" name)
              needs
      in
      List.iter
        (fun ((a, b) as args) ->
          let expected = possible args in
          if admits args <> expected then
            failf "%s\nEq for %s with a = [%s], b = [%s]: expected %b" source
              decl.name (show a) (show b) expected)
        clients
    in
    let expected =
      List.concat_map
        (fun (source, possible) ->
          [ (source, possible `Left); (source, possible `Right) ])
        systems
    in
    List.iter2 check expected declarations
  in
  List.iter batch changes

let () =
  run "Recursive prerequisites"
    [
      ( "two parameters",
        [ test_case "all reachable comparison profiles" `Quick agrees ] );
    ]
