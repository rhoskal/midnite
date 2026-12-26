open Alcotest
open Scope

let package_id =
  testable
    (fun out id -> Format.pp_print_string out (Common.Package_id.to_string id))
    ( = )

let id name = Option.get (Common.Package_id.of_string name)
let company name = id ("company:acme/" ^ name)
let community name = id ("community:acme/" ^ name)
let app = company "app"
let local = company "codec"
let external_codec = community "codec"
let kit = company "check"

let package ?(dependencies = []) ?(test_dependencies = []) modules =
  { modules; dependencies; test_dependencies }

let client dependencies = package ~dependencies [ ("Main", Exposed) ]

(* This company allows the app to use the community codec. The reverse
   direction requires separate permission, even on a developer's machine. *)
let allow ~(from : id) (dependency : id) =
  from.authority = dependency.authority
  || (from = app && dependency = external_codec)

let selected ?(tests = false) catalog =
  let lookup id = List.assoc_opt id catalog in
  match plan ~allow ~lookup ~root:app ~tests with
  | Ok graph -> graph
  | Error _ -> fail "expected the graph to be available"

let entry graph name = List.find (fun f -> f.name = name) (entries graph)

let import graph from name =
  match resolve graph ~from name with
  | Ok file -> file
  | Error _ -> failf "%s should be visible to %s" name from.name

let hidden graph from name =
  match resolve graph ~from name with
  | Error Not_visible -> ()
  | _ -> failf "%s should not be visible to %s" name from.name

let identities () =
  let open Common.Package_id in
  check (option package_id) "unqualified is local"
    (Some (id "acme/codec"))
    (of_string "acme/codec");
  check (option package_id) "stay at requesting authority" (Some local)
    (of_string ~from:app "acme/codec");
  check (option package_id) "explicit authority" (Some external_codec)
    (of_string ~from:app "community:acme/codec");
  List.iter
    (fun name -> check (option package_id) name None (of_string name))
    [
      ":acme/codec";
      "Company:acme/codec";
      "a:b:acme/codec";
      "https://elsewhere:acme/codec";
      "a_b:acme/codec";
      "company:../codec";
      "company:acme/extra/codec";
      "company:acme/";
      "acme//codec";
    ];
  List.iter
    (fun key ->
      check (option package_id) "round trip" (Some key)
        (of_string (to_string key)))
    [ local; external_codec; id "acme/codec" ]

let no_fallback () =
  let requests = ref [] in
  let lookup id =
    requests := id :: !requests;
    List.assoc_opt id
      [
        (app, client [ local ]); (external_codec, package [ ("Codec", Exposed) ]);
      ]
  in
  (match plan ~allow ~lookup ~root:app ~tests:false with
  | Error (Unavailable id) when id = local -> ()
  | _ -> fail "missing company codec must stop selection");
  check (list package_id) "no probe at another source" [ app; local ]
    (List.rev !requests)

let private_access () =
  let try_order dependencies expected =
    let requests = ref [] in
    let lookup id =
      requests := id :: !requests;
      List.assoc_opt id
        [
          (app, client dependencies);
          (local, package [ ("Secret", Exposed) ]);
          ( external_codec,
            package ~dependencies:[ local ] [ ("Codec", Exposed) ] );
        ]
    in
    (match plan ~allow ~lookup ~root:app ~tests:false with
    | Error (Denied { from; dependency })
      when from = external_codec && dependency = local ->
        ()
    | _ -> fail "a community package cannot opt into a private dependency");
    check (list package_id) "only authorised lookups" expected
      (List.rev !requests)
  in
  try_order [ external_codec ] [ app; external_codec ];
  try_order [ local; external_codec ] [ app; local; external_codec ]

let distinct_owners other () =
  let codec = package [ ("Codec", Exposed) ] in
  let try_order dependencies =
    let graph =
      selected [ (app, client dependencies); (local, codec); (other, codec) ]
    in
    match resolve graph ~from:(entry graph "Main") "Codec" with
    | Error (Ambiguous owners) ->
        check (list package_id) "two distinct owners"
          (List.sort compare [ other; local ])
          owners
    | _ -> fail "the first dependency must not win"
  in
  try_order [ local; other ];
  try_order [ other; local ]

(* Can a release safely expose one more module? Under automatic visibility
   even a client that hasn't asked for the new module can stop compiling. *)
let added_export () =
  let rows = company "rows" in
  let upgrade kind =
    let graph =
      selected
        [
          (app, client [ rows; local ]);
          (rows, package [ ("Table", Exposed) ]);
          (local, package [ ("Codec", Exposed); ("Table", kind) ]);
        ]
    in
    resolve graph ~from:(entry graph "Main") "Table"
  in
  (match upgrade Internal with
  | Ok table when table.owner = rows -> ()
  | _ -> fail "only rows exports Table");
  match upgrade Exposed with
  | Error (Ambiguous _) -> ()
  | _ -> fail "the same import now has two possible meanings"

let test_edges () =
  let catalog =
    [
      ( app,
        package ~dependencies:[ local ] ~test_dependencies:[ kit ]
          [ ("Main", Exposed); ("MainTest", Suite) ] );
      ( local,
        package
          ~test_dependencies:[ company "missing" ]
          [ ("Codec", Exposed); ("Table", Internal); ("CodecTest", Suite) ] );
      (kit, package [ ("Fuzz", Exposed); ("FuzzTest", Suite) ]);
    ]
  in
  let production = selected (List.remove_assoc kit catalog) in
  check (list string) "no suites" [ "Main" ]
    (List.map (fun f -> f.name) (entries production));
  let graph = selected ~tests:true catalog in
  let suite = entry graph "MainTest" in
  let fuzz = import graph suite "Fuzz" in
  let main = import graph suite "Main" in
  let codec = import graph main "Codec" in
  let table = import graph codec "Table" in
  List.iter (fun f -> hidden graph f "Fuzz") [ main; codec; table ];
  hidden graph main "MainTest";
  hidden graph suite "Table";
  hidden graph codec "CodecTest";
  hidden graph fuzz "FuzzTest";
  hidden graph fuzz "Main"

let diamond () =
  let left = company "left" and right = company "right" in
  let catalog =
    [
      (app, client [ left; right ]);
      (left, package ~dependencies:[ local ] [ ("Left", Exposed) ]);
      (right, package ~dependencies:[ local ] [ ("Right", Exposed) ]);
      (local, package [ ("Codec", Exposed) ]);
    ]
  in
  let reads = ref 0 in
  let lookup id =
    if id = local then incr reads;
    List.assoc_opt id catalog
  in
  let graph = Result.get_ok (plan ~allow ~lookup ~root:app ~tests:false) in
  let main = entry graph "Main" in
  let via name = import graph (import graph main name) "Codec" in
  check bool "same module on both paths" true (via "Left" = via "Right");
  check int "one lookup" 1 !reads;
  hidden graph main "Codec"

let cycle () =
  let lookup id =
    List.assoc_opt id [ (app, client [ local ]); (local, client [ app ]) ]
  in
  match plan ~allow ~lookup ~root:app ~tests:false with
  | Error (Cycle id) when id = app -> ()
  | _ -> fail "a cycle is not a shared dependency"

let () =
  run "Package scope"
    [
      ( "sources",
        [
          test_case "authority and scoped name" `Quick identities;
          test_case "no public fallback or probe" `Quick no_fallback;
          test_case "no private access via lookup or reuse" `Quick
            private_access;
          test_case "same scope and name, different sources" `Quick
            (distinct_owners external_codec);
          test_case "same source and name, different publishers" `Quick
            (distinct_owners (id "company:data/codec"));
        ] );
      ( "imports",
        [
          test_case "adding an export can break a client" `Quick added_export;
          test_case "a suite does not lend its imports" `Quick test_edges;
          test_case "one shared module, no transitive import" `Quick diamond;
          test_case "cycle" `Quick cycle;
        ] );
    ]
