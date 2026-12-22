open Alcotest
open Semantics.Requirements

let clock = Group "Clock.Time"
let dice = Group "Dice.Random"

let label =
  testable (fun fmt group -> Format.pp_print_string fmt (name group)) ( = )

let flow ?(except = []) source target = Flow { source; except; target }

let solve ~keep conditions =
  match project ~keep conditions with
  | Ok answer -> fun variable -> List.assoc variable answer
  | Error problem -> fail ("unexpected requirement: " ^ name problem.group)

(* fun staged(f, g) = Pair(f(), fn () -> both(f, g))
   Only f is called now. Both callbacks contribute to the returned function,
   through a call whose own requirement is not part of the signature. *)
let staged () =
  let f, g, now, later, both = (0, 1, 2, 3, 4) in
  let conditions = [ flow f now; flow f both; flow g both; flow both later ] in
  let signature = solve ~keep:[ f; g; now; later ] conditions in
  let paths = list (pair int (list label)) in
  check paths "f" [ (now, []); (later, []) ] (signature f).passes_to;
  check paths "g" [ (later, []) ] (signature g).passes_to;
  let instantiated =
    Requires (f, clock, ()) :: Requires (g, dice, ()) :: conditions
  in
  let call = solve ~keep:[ now; later ] instantiated in
  let observed = implied instantiated in
  check (list label) "internal call" [ clock; dice ] (observed both);
  check (list label) "not a requirement of g" [ dice ] (observed g);
  check (list label) "now" [ clock ] (call now).required;
  check (list label) "later" [ clock; dice ] (call later).required

let caps () =
  let run, first, second = (0, 1, 2) in
  let signature =
    solve ~keep:[ run ]
      [
        flow run first;
        At_most (first, [ clock; dice ], ());
        flow run second;
        At_most (second, [ clock ], ());
      ]
  in
  check
    (option (list label))
    "fits both allowances" (Some [ clock ]) (signature run).allowed;
  check (list label) "an allowance does not force a call" []
    (signature run).required

let capped_paths () =
  let step, check_step, now, later = (0, 1, 2, 3) in
  let signature =
    solve ~keep:[ step; now; later ]
      [
        flow step check_step;
        At_most (check_step, [ dice ], ());
        flow ~except:[ clock ] step now;
        flow ~except:[ clock; dice ] step later;
      ]
  in
  check
    (list (pair int (list label)))
    "only groups that step can need belong in its masks"
    [ (now, []); (later, [ dice ]) ]
    (signature step).passes_to

let alternative_paths () =
  let input, middle, result = (0, 1, 2) in
  let signature =
    solve ~keep:[ input; result ]
      [
        flow ~except:[ clock ] input middle;
        flow ~except:[ dice ] middle result;
        flow ~except:[ clock; Group "Trace.Log" ] input result;
        flow result middle;
        At_most (result, [], ());
        Requires (input, clock, ());
      ]
  in
  check
    (list (pair int (list label)))
    "only the clock stops on both paths"
    [ (result, [ clock ]) ]
    (signature input).passes_to;
  check
    (option (list label))
    "the promise applies to everything else" (Some [ clock ])
    (signature input).allowed;
  check (list label) "no clock required here" [] (signature result).required

let conflict () =
  let operation, helper, body = (0, 1, 2) in
  match
    project ~keep:[]
      [
        Requires (operation, clock, "Clock.now()");
        flow helper body;
        flow body helper;
        flow operation helper;
        At_most (body, [], "main");
      ]
  with
  | Ok _ -> fail "hiding an invocation must not hide a conflict"
  | Error { group; required_at; limited_at } ->
      check label "group" clock group;
      check string "call" "Clock.now()" required_at;
      check string "promise" "main" limited_at

let rec subsets = function
  | [] -> [ [] ]
  | x :: xs ->
      let rest = subsets xs in
      rest @ List.map (fun set -> x :: set) rest

(* An independent oracle: try every possible assignment to the hidden
   variable. In particular [Client.Log] occurs in no condition. *)
let projection () =
  let a, hidden, b = (0, 1, 2) in
  let graphs =
    subsets
      [
        Requires (a, clock, ());
        Requires (hidden, clock, ());
        At_most (hidden, [], ());
        At_most (b, [ clock ], ());
        flow a hidden;
        flow ~except:[ clock ] a hidden;
        flow hidden a;
        flow hidden b;
        flow ~except:[ clock ] hidden b;
        flow b hidden;
        flow b a;
      ]
  in
  let sets = subsets [ clock; Group "Client.Log" ] in
  let subset xs ys = List.for_all (fun x -> List.mem x ys) xs in
  let fits assigned = function
    | Requires (v, group, ()) -> List.mem group (assigned v)
    | At_most (v, allowed, ()) -> subset (assigned v) allowed
    | Flow { source; except; target } ->
        subset (assigned source) (except @ assigned target)
  in
  let permits assigned (v, bounds) =
    subset bounds.required (assigned v)
    && Option.fold ~none:true ~some:(subset (assigned v)) bounds.allowed
    && List.for_all
         (fun (target, except) ->
           subset (assigned v) (except @ assigned target))
         bounds.passes_to
  in
  List.iteri
    (fun index conditions ->
      let result = project ~keep:[ a; b ] conditions in
      List.iter
        (fun left ->
          List.iter
            (fun right ->
              let visible v =
                if v = a then left
                else if v = b then right
                else fail "hidden variable"
              in
              let possible middle =
                let assigned v = if v = hidden then middle else visible v in
                List.for_all (fits assigned) conditions
              in
              let expected = List.exists possible sets in
              let actual =
                match result with
                | Error _ -> false
                | Ok rows -> List.for_all (permits visible) rows
              in
              if expected <> actual then
                failf "graph %d with a = {%s}, b = {%s}: expected %b" index
                  (String.concat ", " (List.map name left))
                  (String.concat ", " (List.map name right))
                  expected)
            sets)
        sets)
    graphs

(* Each group is independent. For one group, a parameter either includes it
   or does not; try every assignment, including for cyclic bounds. *)
let includes group chosen = function
  | Group _ as g -> g = group
  | Parameter _ as p -> List.mem p chosen

let legal has (parameter, allowance) =
  (not (has parameter)) || List.exists has allowance

let promises () =
  let e = Parameter ("e", "run") and h = Parameter ("h", "run") in
  let rest = Parameter ("rest", "run") in
  let assignments = subsets [ e; h; rest ] in
  let declarations =
    subsets
      [
        (e, [ clock; h ]);
        (e, [ dice; rest ]);
        (e, [ clock; dice ]);
        (h, [ rest ]);
        (h, [ dice ]);
        (rest, [ clock; e ]);
        (rest, [ clock ]);
        (rest, [ h ]);
      ]
  in
  let check_bounds limits =
    let given = assume limits in
    let test allowance =
      let escapes group =
        List.exists
          (fun chosen ->
            let has = includes group chosen in
            List.for_all (legal has) limits && not (legal has (e, allowance)))
          assignments
      in
      let expected =
        if escapes (Group "Client.Log") then None
        else Some (List.filter escapes [ clock; dice ])
      in
      if uncovered given e allowance <> expected then
        failf "wrong consequences for e against (%s)"
          (String.concat ", " (List.map name allowance))
    in
    List.iter test (subsets [ clock; dice; h; rest ])
  in
  List.iter check_bounds declarations

(* Compare what callers can do before and after writing a signature.
   Two callback requirements come in and two results give allowances (now
   and later). An invariant callback fixes its set in both directions. A
   legal assignment admits any client that needs no more at an input and
   allows no less at an output. Check the original conditions directly,
   then read only the [uses] and [fits] that the printer chose. *)
let written_contracts () =
  let inputs = [ 0; 1 ] and results = [ 2; 3 ] in
  let all = inputs @ results in
  let assignments = subsets all in
  let graphs =
    subsets
      [
        Requires (0, clock, ());
        Requires (1, dice, ());
        Requires (2, dice, ());
        At_most (0, [ clock; dice ], ());
        At_most (1, [ clock ], ());
        flow ~except:[ clock ] 0 1;
        flow ~except:[ dice ] 1 0;
        flow ~except:[ clock ] 0 2;
        flow ~except:[ dice ] 1 2;
        flow ~except:[ clock ] 1 2;
        flow 0 3;
        flow 1 3;
      ]
  in
  let test index conditions =
    match project ~keep:all conditions with
    | Error _ -> () (* No such definition. *)
    | Ok projection ->
        let compare_at invariant =
          let outputs = invariant @ results in
          let parameters = ref [] in
          let fresh ~rest:_ =
            let p =
              Parameter (string_of_int (List.length !parameters), "run")
            in
            parameters := p :: !parameters;
            p
          in
          let uses, limits =
            Semantics.Effect_signature.describe ~fresh ~inputs ~outputs
              ~parameters:[] ~limits:[] projection
          in
          let one_variable groups =
            List.length
              (List.filter (function Parameter _ -> true | _ -> false) groups)
            <= 1
          in
          if
            not
              (List.for_all (fun id -> one_variable (List.assoc id uses)) inputs
              && List.for_all (fun (_, groups) -> one_variable groups) limits
              && List.length limits
                 = List.length (List.sort_uniq compare limits))
          then failf "unwritable signature for graph %d" index;
          let accepts offered client =
            List.for_all
              (fun id -> (not (List.mem id client)) || offered id)
              inputs
            && List.for_all
                 (fun id -> (not (offered id)) || List.mem id client)
                 outputs
          in
          let written = subsets !parameters in
          let check_group group =
            let direct chosen =
              let has id = List.mem id chosen in
              let holds = function
                | Requires (id, g, ()) -> g <> group || has id
                | At_most (id, cap, ()) -> (not (has id)) || List.mem group cap
                | Flow { source; except; target } ->
                    (not (has source)) || List.mem group except || has target
              in
              if List.for_all holds conditions then Some (accepts has) else None
            in
            let printed chosen =
              let has = includes group chosen in
              if List.for_all (legal has) limits then
                Some (accepts (fun id -> List.exists has (List.assoc id uses)))
              else None
            in
            let clients choices =
              List.filter
                (fun client -> List.exists (fun ok -> ok client) choices)
                assignments
            in
            let expected = clients (List.filter_map direct assignments) in
            let actual = clients (List.filter_map printed written) in
            if expected <> actual then
              failf "different clients for graph %d and group %s" index
                (name group)
          in
          List.iter check_group [ clock; dice; Group "Client.Log" ]
        in
        List.iter compare_at (subsets inputs)
  in
  List.iteri test graphs

let () =
  run "Invocation requirements"
    [
      ( "projection",
        [
          test_case "now and on a later call" `Quick staged;
          test_case "allowances intersect" `Quick caps;
          test_case "a limit on another path narrows the masks" `Quick
            capped_paths;
          test_case "alternative paths through a cycle" `Quick alternative_paths;
          test_case "a conflict inside a recursive group" `Quick conflict;
          test_case "agrees with assignments to a hidden variable" `Quick
            projection;
          test_case "promises for every legal choice" `Quick promises;
          test_case "writing the contract preserves its clients" `Quick
            written_contracts;
        ] );
    ]
