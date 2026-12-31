open Alcotest
open Native
open Semantics
open Ordered

let top = function Function (_, fn) -> fn | _ -> fail "expected a function"

(* Only on small fixtures, enumerate both descriptions in full. A subset
   check would miss either dead references or two names sharing a slot. *)
let checked definition =
  let live = Liveness.analyze definition in
  let rec function_ fn =
    let layout = Slots.plan live fn in
    let points = Hashtbl.create 16 in
    let check_wait c inputs =
      let { Slots.index; capacity } = Slots.point layout c in
      check bool "distinct point" false (Hashtbl.mem points index);
      Hashtbl.add points index capacity;
      let slot = function
        | Liveness.Local n -> (
            match Slots.home layout n with
            | Some i -> i
            | None -> fail "missing slot")
        | Evidence _ -> fail "unexpected evidence"
      in
      let needed = List.map slot (Liveness.Values.elements inputs) in
      let active (r : Slots.range) =
        if r.first <= index && index <= r.last then Some r.slot else None
      in
      let actual = List.filter_map active (Slots.ranges layout) in
      check (list int) "one slot per input"
        (List.sort Int.compare needed)
        (List.sort_uniq Int.compare actual);
      check int "no overlapping ranges" (List.length needed)
        (List.length actual);
      check bool "within remaining capacity" true
        (List.for_all (fun i -> i >= 0 && i < capacity) actual)
    in
    let operation = function
      | Call c -> (
          match Liveness.at_call live c with
          | Resume inputs -> check_wait c inputs
          | Immediate | Forward -> ())
      | Lambda nested -> ignore (function_ nested)
      | _ -> ()
    in
    let rec body = function
      | Bind (_, op, rest) ->
          operation op.node;
          body rest
      | Block (_, inner, rest) ->
          body inner.node;
          body rest
      | If (_, yes, no) ->
          body yes;
          body no
      | On_success { next; _ } -> body next
      | Define (_, nested, rest) ->
          ignore (function_ nested);
          body rest
      | Finish op -> operation op.node
      | Recur _ -> ()
      | _ -> fail "unsupported control flow"
    in
    body fn.result.node;
    let count = Hashtbl.length points in
    let first = ref 1 in
    List.iter
      (fun (r : Slots.range) ->
        check bool "ordered nonempty range" true
          (!first <= r.first && r.first <= r.last && r.last <= count);
        first := r.first)
      (Slots.ranges layout);
    let previous = ref (Slots.width layout) in
    for pc = 1 to count do
      let capacity = Hashtbl.find points pc in
      if fn.loop then check int "next turn fits" (Slots.width layout) capacity;
      check bool "remaining work fits" true (capacity <= !previous);
      previous := capacity
    done;
    (layout, points)
  in
  function_ (top definition)

let verify definition = ignore (checked definition)
let width definition = Slots.width (fst (checked definition))

let examples () =
  let file path names =
    let source = In_channel.with_open_bin path In_channel.input_all in
    List.iter (fun name -> verify (Fixture.definition ~source ~path name)) names
  in
  file "storage.nite"
    [ "layer"; "window"; "split"; "exchange"; "returning"; "across"; "mixed" ];
  file "../Language/Evaluation.nite"
    [
      "plain";
      "sample";
      "piped_values";
      "nested_choices";
      "nested_argument";
      "pending_caller";
      "loop";
    ]

let make source =
  Fixture.definition ~path:"main.nite" ~source:(source ^ "\nmain = 0") "many"

(* Vary which branch reads a capture, an old argument or the local function
   itself. Compare the ranges to Liveness, with and without a next turn. *)
let generated () =
  let rng = Random.State.make [| 106 |] in
  let inputs = [| "x"; "y"; "z"; "n"; "a" |] in
  let pick () = inputs.(Random.State.int rng (Array.length inputs)) in
  let rec expr depth =
    if depth = 0 then pick ()
    else
      let left = expr (depth - 1) in
      let right = expr (depth - 1) in
      match Random.State.int rng 3 with
      | 0 ->
          Printf.sprintf "(if f(%s) == 0 then %s else %s)" (pick ()) left right
      | 1 -> Printf.sprintf "(go(0, %s) + %s)" left right
      | _ -> Printf.sprintf "(f(%s) + f(%s))" left right
  in
  for i = 1 to 32 do
    let value = expr 4 in
    let next = if i mod 2 = 0 then "go(n - 1, " ^ value ^ ")" else value in
    let source =
      Printf.sprintf
        "fun many(f : (Int) uses e -> Int, x : Int, y : Int, z : Int) = let \
         fun go(n : Int, a : Int) = if n == 0 then a else %s in go(3, 0)"
        next
    in
    Printf.printf "%s\n%!" source;
    verify (make source)
  done

let join n sep f = String.concat sep (List.init n f)

let exclusive n =
  let arm prefix =
    let x i = Printf.sprintf "%s%d" prefix i in
    let bindings = join n "\n" (fun i -> Printf.sprintf "%s = f(%d)" (x i) i) in
    "let\n" ^ bindings ^ "\nin " ^ join n " + " x
  in
  make
    ("fun many(f : (Int) uses e -> Int, flag) = if flag then " ^ arm "x"
   ^ " else " ^ arm "y")

let reuse () =
  let expect n d = check int "slot count" n (width d) in
  let n = 32 in
  expect 1 (Fixture.chain Last n);
  expect 3 (Fixture.chain Rolling n);
  expect n (Fixture.chain Sum n);
  expect n (exclusive n);
  expect n (Fixture.chain Taper n);
  verify (Fixture.chain Holes n)

(* The value tested by a guard is needed on its exit, never by the next
   guard. Numbering that exit last must not extend the value's lifetime. *)
let guards left n =
  let exit i = Printf.sprintf "f(x%d) + 1" i in
  let guard i =
    Printf.sprintf "let x%d = f(%d) in if f(x%d) == 0 then %s" i i i
      (if left then "" else exit i ^ " else ")
  in
  let exits =
    if left then join n "" (fun i -> " else " ^ exit (n - i - 1)) else ""
  in
  make
    ("fun many(f : (Int) uses e -> Int) = " ^ join n "" guard ^ "f(0) + 1"
   ^ exits)

let exits () =
  List.iter
    (fun left ->
      check int "only f and the current guard" 2 (width (guards left 256)))
    [ true; false ]

(* The last name defined at the peak is also the longest lived. A forward
   allocation that simply takes the lowest available slot strands it high. *)
let survivor () =
  let n = 64 in
  let x i = Printf.sprintf "x%d" i in
  let bindings = join n "\n" (fun i -> Printf.sprintf "%s = f(%d)" (x i) i) in
  let d =
    make
      (Printf.sprintf
         "fun many(f : (Int) uses e -> Int) = let\n\
          %s\n\
          g = f(0)\n\
          s = %s\n\
          in g + f(f(s) + s)"
         bindings (join n " + " x))
  in
  let _, points = checked d in
  check int "f, g and s" 3 (Hashtbl.find points (n + 2));
  check int "only g" 1 (Hashtbl.find points (n + 3))

(* When f answers, n and g are still needed by g(n). The answer can't
   overwrite f either: a later turn will call the same capture again. *)
let carry () =
  verify
    (make
       {|fun many(f : (Int) uses e -> Int, g) =
    let
        fun turn(n) = if n == 0 then n else turn(f(n) + g(n))
    in
    turn(3)|})

(* Every guard needs every x. The short arm needs none. Numbering the
   short arm first at every level would break each x into n ranges. *)
let nested left n =
  let x i = Printf.sprintf "x%d" i in
  let bindings = join n "\n" (fun i -> Printf.sprintf "%s = %d" (x i) i) in
  let tests =
    join n "" (fun _ ->
        if left then "if f(0) == 0 then " else "if f(0) == 0 then f(1) else ")
  in
  let exits = if left then join n "" (fun _ -> " else f(1)") else "" in
  make
    (Printf.sprintf
       "fun many(f : (Int) uses e -> Int) = let\n%s\nin 1 + (%s%s%s)" bindings
       tests (join n " + " x) exits)

let growth generate () =
  verify (generate 12);
  let measure n =
    let d = generate n in
    let live = Liveness.analyze d in
    let before = Gc.allocated_bytes () in
    let layout = Slots.plan live (top d) in
    let planned = Gc.allocated_bytes () -. before in
    let before = Gc.allocated_bytes () in
    Out_channel.with_open_bin Filename.null (fun ch -> Emit_calls.emit ch d);
    let emitted = Gc.allocated_bytes () -. before in
    (planned, emitted, List.length (Slots.ranges layout))
  in
  let a, b, c = measure 256 and x, y, z = measure 1024 in
  check bool "layout allocation" true (x < 8. *. a);
  check bool "emission allocation" true (y < 8. *. b);
  check bool "range count" true (z <= (4 * c) + 4)

let wide_literal () =
  let definition = make "fun many(n : Int) = n + 0x1_0000_0000_0000_0001" in
  check_raises "do not truncate the constant to 1"
    (Failure "literal outside the native fixture's 64-bit range") (fun () ->
      Out_channel.with_open_bin Filename.null (fun ch ->
          Emit_calls.emit ch definition))

let () =
  run "Native storage"
    [
      ( "inputs",
        [
          test_case "unsupported literal" `Quick wide_literal;
          test_case "exact membership" `Quick examples;
          test_case "generated branches and recursion" `Quick generated;
          test_case "overlapping and exclusive lifetimes" `Quick reuse;
          test_case "guard clauses" `Quick exits;
          test_case "late survivor" `Quick survivor;
          test_case "captures on the next turn" `Quick carry;
        ] );
      ( "growth",
        [
          test_case "growing prefix" `Slow (growth (Fixture.chain Sum));
          test_case "interleaved inputs" `Slow (growth (Fixture.chain Holes));
          test_case "guard clauses" `Slow (growth (guards false));
          test_case "nested then" `Slow (growth (nested true));
          test_case "nested else" `Slow (growth (nested false));
        ] );
    ]
