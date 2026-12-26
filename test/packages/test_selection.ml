open Alcotest
open Selection

let id name = Option.get (Common.Package_id.of_string name)
let public name = id ("public:garden/" ^ name)
let private_copy p = id ("company:" ^ Common.Package_id.scoped p)
let app = id "company:shop/jobs"
let parser = id "public:community/parser"
let stack = public "stack"
let local = private_copy stack
let queue = public "queue"
let bridge = public "queue-batch"
let v1 = (1, 0, 0)
let v12 = (1, 2, 0)
let v19 = (1, 9, 0)
let v110 = (1, 10, 0)
let v2 = (2, 0, 0)
let v3 = (3, 0, 0)
let need ?(since = v1) ?(before = v2) target = { target; since; before }

let project ?(tests = []) dependencies =
  { root = app; dependencies; test_dependencies = tests }

let files id v = [ ("midnite.toml", name id); ("src/Api.nite", number v) ]

let release ?(requires = []) package version =
  { package; version; requires; digest = digest (files package version) }

let policy approved =
  {
    allow =
      (fun ~from target -> from.authority = target.authority || from = app);
    approved = (fun r -> List.mem r approved);
  }

let lookup releases id =
  match List.filter (fun r -> r.package = id) releases with
  | [] -> None
  | rs -> Some rs

let ok = function Ok x -> x | Error e -> fail (explain e)
let error = function Ok _ -> fail "expected rejection" | Error e -> e

let rejected expected result =
  let actual = error result in
  if actual <> expected then
    failf "expected %s, got %s" (explain expected) (explain actual)

let solve releases project =
  ok (select ~policy:(policy releases) ~lookup:(lookup releases) project)

let record releases project expected =
  let calls = ref [] in
  let lookup id =
    calls := name id :: !calls;
    lookup releases id
  in
  let result = select ~policy:(policy releases) ~lookup project in
  check (list string) "exact catalogue probes" (List.map name expected)
    (List.rev !calls);
  result

let pins lock =
  List.map (fun r -> (name r.package, number r.version)) lock.releases

let expect lock selected =
  check
    (list (pair string string))
    "one exact release per identity"
    (List.map (fun (id, v) -> (name id, number v)) selected)
    (pins lock)

let stack_versions = List.map (release stack) [ v19; v2; v1; v110; v12 ]

let share () =
  let requests = [ need queue; need parser ] in
  let root = project requests in
  let catalogue before =
    release parser v1 ~requires:[ need ~before stack ]
    :: release queue v1 ~requires:[ need ~since:v12 stack ]
    :: stack_versions
  in
  let solve before =
    ok (record (catalogue before) root [ parser; queue; stack ])
  in
  let narrow = solve v19 in
  expect narrow [ (parser, v1); (queue, v1); (stack, v12) ];
  let wide = solve v2 in
  expect wide [ (parser, v1); (queue, v1); (stack, v110) ];
  let permuted =
    ok
      (record
         (List.rev (catalogue v2))
         (project (List.rev requests))
         [ parser; queue; stack ])
  in
  check string "order independent" (Lockfile.encode wide)
    (Lockfile.encode permuted)

let backtrack () =
  let addon = public "addon" in
  let releases =
    [
      release parser v1 ~requires:[ need stack ];
      release parser v12
        ~requires:[ need addon; need ~since:v2 ~before:v3 stack ];
      release addon v1;
      release queue v1 ~requires:[ need ~since:v12 stack ];
    ]
    @ stack_versions
  in
  let root = project [ need queue; need parser ] in
  (* The conflict is known before there is any reason to probe addon. *)
  let lock = ok (record releases root [ parser; queue; stack ]) in
  expect lock [ (parser, v1); (queue, v1); (stack, v110) ];
  (* A later, indirect requirement can also narrow an already selected release. *)
  let releases =
    release parser v1 ~requires:[ need bridge ]
    :: release bridge v1 ~requires:[ need ~before:v19 stack ]
    :: stack_versions
  in
  let root = project [ need parser; need stack ] in
  let lock = ok (record releases root [ parser; stack; bridge ]) in
  expect lock [ (parser, v1); (bridge, v1); (stack, v12) ]

(* Compare the search with simply listing all assignments. Either version
   of either library can require the old stack, the new one, either, or no
   stack. Test every subset of the stack releases in the catalogue. *)
let all_diamonds () =
  let pairs xs ys =
    List.concat_map (fun x -> List.map (fun y -> (x, y)) ys) xs
  in
  let rules =
    [
      ([], [ v12; v1 ]);
      ([ need stack ], [ v12; v1 ]);
      ([ need ~before:v12 stack ], [ v1 ]);
      ([ need ~since:v12 stack ], [ v12 ]);
    ]
  in
  let profiles =
    List.map
      (fun (newer, older) -> [ (v12, newer); (v1, older) ])
      (pairs rules rules)
  in
  let verify (left, right) available =
    let provides id =
      List.map (fun (v, (requires, _)) -> release id v ~requires)
    in
    let catalogue =
      provides parser left @ provides queue right
      @ List.map (release stack) available
    in
    let lookup id = Some (List.filter (fun r -> r.package = id) catalogue) in
    let fits ((a, (a_needs, a_ok)), (b, (b_needs, b_ok))) =
      let both = [ (parser, a); (queue, b) ] in
      if a_needs = [] && b_needs = [] then [ both ]
      else
        List.filter (fun v -> List.mem v a_ok && List.mem v b_ok) available
        |> List.map (fun v -> both @ [ (stack, v) ])
    in
    let expected = List.concat_map fits (pairs left right) in
    let root = project [ need queue; need parser ] in
    let policy = policy catalogue in
    let releases lock =
      List.map (fun r -> (r.package, r.version)) lock.releases
    in
    (match enumerate ~budget:14 ~policy ~lookup root with
    | Error (Conflict { target; _ }) when target = stack && expected = [] -> ()
    | Error e -> fail (explain e)
    | Ok all when expected <> [] && List.map releases all = expected -> ()
    | Ok _ -> fail "range check missed, repeated or reordered a graph");
    match (List.nth_opt expected 0, select ~policy ~lookup root) with
    | None, Error (Conflict { target; _ }) when target = stack -> ()
    | Some wanted, Ok lock when releases lock = wanted -> ()
    | _, Error reason -> fail (explain reason)
    | _, Ok lock -> failf "unexpected assignment: %s" (Lockfile.encode lock)
  in
  List.iter
    (fun graph -> List.iter (verify graph) [ []; [ v1 ]; [ v12 ]; [ v12; v1 ] ])
    (pairs profiles profiles)

let incomplete () =
  let newest = release parser v12 in
  let older = release parser v1 ~requires:[ need local ] in
  let root = project [ need parser ] in
  let releases = [ newest; older ] in
  let lookup id =
    if id = parser then Some releases
    else fail "denied edge reached a catalogue"
  in
  let policy = policy releases in
  expect (ok (select ~policy ~lookup root)) [ (parser, v12) ];
  let all ~policy ~lookup budget = enumerate ~budget ~policy ~lookup root in
  rejected Budget_exhausted (all ~policy ~lookup 1);
  rejected
    (Denied { from = parser; dependency = local })
    (all ~policy ~lookup 2);
  rejected
    (Unapproved (parser, v1))
    (all ~policy:{ policy with approved = ( = ) newest } ~lookup 2);
  let missing id = if id = parser then Some releases else None in
  rejected (Unavailable local)
    (all
       ~policy:{ policy with allow = (fun ~from:_ _ -> true) }
       ~lookup:missing 2)

let conflict () =
  let releases =
    [
      release parser v12 ~requires:[ need ~since:v2 ~before:v3 stack ];
      release queue v1 ~requires:[ need bridge ];
      release bridge v1 ~requires:[ need ~since:v12 stack ];
      release stack v2;
    ]
  in
  let root = project [ need parser; need queue ] in
  let result = record releases root [ parser; queue; stack; bridge ] in
  check string "one path per requesting library"
    ("cannot share one release of public:garden/stack in this selection:\n"
   ^ "  company:shop/jobs -> public:community/parser@1.2.0 requires >=2.0.0 \
      and <3.0.0\n"
   ^ "  company:shop/jobs -> public:garden/queue@1.0.0 -> \
      public:garden/queue-batch@1.0.0 requires >=1.2.0 and <2.0.0")
    (explain (error result))

let cycles () =
  let root = project [ need parser; need queue ] in
  let all rs =
    enumerate ~budget:12 ~policy:(policy rs) ~lookup:(lookup rs) root
  in
  let cyclic =
    [
      release parser v1 ~requires:[ need queue ];
      release queue v12 ~requires:[ need parser ];
    ]
  in
  rejected (Cycle parser) (record cyclic root [ parser; queue ]);
  rejected (Cycle parser) (all cyclic);
  let choices = release queue v1 :: cyclic in
  let selected = solve choices root in
  expect selected [ (parser, v1); (queue, v1) ];
  check bool "one acyclic graph" true (ok (all choices) = [ selected ]);
  rejected (Cycle app)
    (record
       [ release local v1 ~requires:[ need app ] ]
       (project [ need local ])
       [ local ])

let no_fallback () =
  let anonymous = id "shop/jobs" in
  rejected (Invalid_metadata anonymous)
    (record [] { (project []) with root = anonymous } []);
  rejected (Invalid_metadata app)
    (record [] (project [ need (id "garden/stack") ]) []);
  let root = project [ need local ] in
  rejected (Unavailable local) (record stack_versions root [ local ]);
  let both = release local v12 :: stack_versions in
  let lock = solve both (project [ need local; need stack ]) in
  expect lock [ (local, v12); (stack, v110) ];
  let lookup _ = Some stack_versions in
  rejected (Invalid_metadata local) (select ~policy:(policy both) ~lookup root)

let policy_before_lookup () =
  let malicious = release parser v12 ~requires:[ need local ] in
  let releases = [ release parser v1; malicious; release local v1 ] in
  let denied = Denied { from = parser; dependency = local } in
  rejected denied (record releases (project [ need parser ]) [ parser ]);
  let root = project [ need local; need parser ] in
  rejected denied (record releases root [ local; parser ]);
  let open_policy =
    { (policy releases) with allow = (fun ~from:_ _ -> true) }
  in
  let lock = ok (select ~policy:open_policy ~lookup:(lookup releases) root) in
  let read _ _ = fail "no cache reads until all edges are allowed" in
  rejected denied (replay ~policy:(policy releases) ~read root lock)

let no_downgrade () =
  let first = release parser v1 in
  let later = release parser v12 ~requires:[ need local ] in
  let root = project [ need parser ] in
  let lookup id =
    if id <> parser then
      fail "the requirements of an unapproved release were followed";
    Some [ first; later ]
  in
  rejected
    (Unapproved (parser, v12))
    (select ~policy:(policy [ first ]) ~lookup root);
  let replacement = { first with digest = digest [] } in
  rejected (Invalid_metadata parser)
    (record [ first; replacement ] root [ parser ]);
  rejected (Invalid_metadata app)
    (record [] (project [ need ~since:v2 stack ]) []);
  rejected (Invalid_metadata stack)
    (record [ release stack (0, 1, 0) ] (project [ need stack ]) [ stack ])

let parser_release = release parser v1 ~requires:[ need stack ]
let stack_release = release stack v12
let dependencies = [ parser_release; stack_release ]
let project_root = project [ need parser ]
let never _ _ = fail "an invalid lock reached the cache"

let root_tests () =
  let kit = private_copy (public "kit") in
  let test_root = { project_root with test_dependencies = [ need kit ] } in
  let normal = ok (record dependencies project_root [ parser; stack ]) in
  let all = release kit v1 :: dependencies in
  let tests = ok (record all test_root [ parser; kit; stack ]) in
  let policy = policy all in
  rejected Stale_project (replay ~policy ~read:never project_root tests);
  rejected Stale_project (replay ~policy ~read:never test_root normal);
  rejected Stale_project
    (replay ~policy ~read:never (project [ need ~before:v12 parser ]) normal)

let round_trip lock =
  let text = Lockfile.encode lock in
  match Lockfile.decode text with
  | Error s -> fail s
  | Ok parsed ->
      check string "stable lock" text (Lockfile.encode parsed);
      parsed

let shared_test_dependency () =
  let kit = public "kit" in
  let all =
    [ release kit v1 ~requires:[ need ~before:v19 stack ]; release stack v110 ]
    @ dependencies
  in
  (* Selecting independently for production would test a different stack. *)
  expect (solve all project_root) [ (parser, v1); (stack, v110) ];
  let root = project ~tests:[ need kit ] [ need parser ] in
  let lock = round_trip (solve all root) in
  expect lock [ (parser, v1); (kit, v1); (stack, v12) ];
  let run tests expected =
    let calls = ref [] in
    let read id v =
      calls := (id, v) :: !calls;
      Some (files id v)
    in
    let snapshot = ok (replay ~tests ~policy:(policy all) ~read root lock) in
    let show xs = List.map (fun (id, v) -> name id ^ "@" ^ number v) xs in
    check (list string) "only read this closure" (show expected)
      (show (List.rev !calls));
    check (list string) "supply those same pins" (show expected)
      (show (List.map (fun (r, _) -> (r.package, r.version)) snapshot))
  in
  run false [ (parser, v1); (stack, v12) ];
  run true [ (parser, v1); (kit, v1); (stack, v12) ];
  (* Don't trust a test-only pin just because production won't read it. *)
  rejected
    (Unapproved (kit, v1))
    (replay ~policy:(policy dependencies) ~read:never root lock);
  let incompatible = project ~tests:[ need kit ] [ need ~since:v19 stack ] in
  match
    error (select ~policy:(policy all) ~lookup:(lookup all) incompatible)
  with
  | Conflict { target; _ } when target = stack -> ()
  | e -> failf "expected a production/test conflict, got %s" (explain e)

let offline () =
  let lock = round_trip (solve dependencies project_root) in
  let updated = release stack v110 :: dependencies in
  expect (solve updated project_root) [ (parser, v1); (stack, v110) ];
  let calls = ref [] in
  let read id version =
    calls := (name id, number version) :: !calls;
    Some (List.rev (files id version))
  in
  let snapshot = ok (replay ~policy:(policy updated) ~read project_root lock) in
  check
    (list (pair string string))
    "only the pinned versions, once" (pins lock) (List.rev !calls);
  List.iter
    (fun (r, tree) ->
      check string "verified bytes returned" r.digest (digest tree))
    snapshot;
  let read id v = if id = stack then None else Some (files id v) in
  rejected
    (Cache_miss (stack, v12))
    (replay ~policy:(policy updated) ~read project_root lock)

(* An authentic release is not evidence of a complete, current catalogue.
   Removing the fixed release from the index still leaves a valid choice
   until the caller's independent policy withdraws approval of the old one. *)
let stale_catalogue () =
  let newer = release stack v110 in
  let both = policy (newer :: dependencies) in
  let lookup = lookup dependencies in
  let old = ok (select ~policy:both ~lookup project_root) in
  expect old [ (parser, v1); (stack, v12) ];
  let policy = policy [ parser_release; newer ] in
  rejected (Unapproved (stack, v12)) (select ~policy ~lookup project_root);
  rejected
    (Unapproved (stack, v12))
    (replay ~policy ~read:never project_root old)

let cache_contents () =
  let lock = solve dependencies project_root in
  let check_tree bad =
    let read id v = Some (if id = stack then bad else files id v) in
    rejected
      (Changed_contents (stack, v12))
      (replay ~policy:(policy dependencies) ~read project_root lock)
  in
  let good = files stack v12 in
  check_tree (files stack v1);
  check_tree (files local v12);
  check_tree (List.tl good);
  check_tree (("src/Surprise.nite", "new") :: good);
  check_tree (List.hd good :: good);
  check_tree (List.map (fun (path, bytes) -> (path ^ "x", bytes)) good);
  check bool "names and bytes are framed" true
    (digest [ ("ab", "c") ] <> digest [ ("a", "bc") ])

let edited_lock () =
  let lock = solve dependencies project_root in
  let incompatible = release stack v2 in
  let policy = policy (incompatible :: dependencies) in
  let reject reason releases =
    rejected reason
      (replay ~policy ~read:never project_root
         (round_trip { lock with releases }))
  in
  reject (Duplicate_pin stack) (stack_release :: dependencies);
  reject (Missing_pin stack) [ parser_release ];
  reject (Extra_pin local) (release local v1 :: dependencies);
  reject (Missing_pin stack) [ parser_release; release local v12 ];
  reject
    (Unapproved (parser, v1))
    [ { parser_release with requires = [ need local ] }; stack_release ];
  reject
    (Unapproved (stack, v12))
    [ parser_release; { stack_release with digest = digest [] } ];
  match
    error
      (replay ~policy ~read:never project_root
         { lock with releases = [ parser_release; incompatible ] })
  with
  | Conflict { target; _ } when target = stack -> ()
  | e -> failf "expected a version conflict, got %s" (explain e)

let notice_keys () =
  check bool "canonical pin" true
    (Lockfile.pin "public:garden/stack@1.2.0" = Some (stack, v12));
  List.iter
    (fun key -> check bool key true (Option.is_none (Lockfile.pin key)))
    [
      "garden/stack@1.2.0";
      "Public:garden/stack@1.2.0";
      "public:garden/stack@1.2";
      "public:garden/stack@1.02.0";
      "public:garden/stack@1.2.0@2.0.0";
      "public:garden/stack@1.2.0\n";
    ]

let record_inputs () =
  let valid = Lockfile.encode_releases dependencies in
  check bool "records round trip" true
    (Lockfile.decode_releases valid = Ok dependencies);
  let lock = Lockfile.encode (solve dependencies project_root) in
  check bool "a lock is not a set of approvals" true
    (Result.is_error (Lockfile.decode_releases lock));
  check bool "a set of approvals is not a lock" true
    (Result.is_error (Lockfile.decode valid));
  let reject label rows =
    let text = Lockfile.encode_releases rows in
    check bool label true (Result.is_error (Lockfile.decode_releases text))
  in
  let replacement = { stack_release with digest = digest [] } in
  reject "no two records of the same version" (replacement :: dependencies);
  reject "empty requirement interval"
    [ { parser_release with requires = [ need ~since:v2 stack ] } ]

let malformed () =
  let lock = solve dependencies project_root in
  let valid = Lockfile.encode lock in
  let invalid r = Lockfile.encode { lock with releases = [ r ] } in
  let inject field =
    "{" ^ field ^ "," ^ String.sub valid 1 (String.length valid - 1)
  in
  List.iter
    (fun text ->
      match Lockfile.decode text with
      | Error _ -> ()
      | Ok _ -> fail "invalid review copy parsed")
    [
      "";
      "{}";
      inject "\"format\":2";
      inject "\"source\":\"elsewhere\"";
      invalid { parser_release with digest = "not a digest" };
      invalid { parser_release with package = id "community/parser" };
      invalid { parser_release with version = (-1, 0, 0) };
      valid ^ " false";
    ]

let () =
  run "Offline selection"
    [
      ( "choice",
        [
          test_case "numeric order and intersecting ranges" `Quick share;
          test_case "reconsider either side of a diamond" `Quick backtrack;
          test_case "first and all graphs in 1,024 small catalogues" `Quick
            all_diamonds;
          test_case "no partial range results" `Quick incomplete;
          test_case "paths to disjoint requirements" `Quick conflict;
          test_case "cycles across separately requested packages" `Quick cycles;
        ] );
      ( "policy",
        [
          test_case "one authority per lookup, no substitution" `Quick
            no_fallback;
          test_case "deny before lookup or reuse, including replay" `Quick
            policy_before_lookup;
          test_case "invalid metadata must not cause a silent downgrade" `Quick
            no_downgrade;
          test_case "approval is not freshness" `Quick stale_catalogue;
          test_case "issuer records are not a lock" `Quick record_inputs;
          test_case "notice keys identify exact releases" `Quick notice_keys;
        ] );
      ( "lock",
        [
          test_case "active requirements and root tests" `Quick root_tests;
          test_case "tests exercise production's pins" `Quick
            shared_test_dependency;
          test_case "no version discovery on replay" `Quick offline;
          test_case "recheck cache contents and filenames" `Quick cache_contents;
          test_case "lock is neither policy nor authority" `Quick edited_lock;
          test_case "reject unknown or duplicate fields" `Quick malformed;
        ] );
    ]
