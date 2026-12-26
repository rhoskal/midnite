open Alcotest
open Selection
open Acceptance
module Contract = Semantics.Contract

let id name = Option.get (Common.Package_id.of_string name)
let stack = id "company:garden/stack"
let parser = id "company:community/parser"
let queue = id "company:garden/queue"
let batch = id "company:garden/queue-batch"
let jobs = id "company:shop/jobs"
let batches = id "company:shop/batches"
let garden = { account = "nursery"; key = "first" }
let community = { account = "authors"; key = "parser" }
let shop = { account = "staff"; key = "build" }
let v1 = (1, 0, 0)
let v12 = (1, 2, 0)
let v13 = (1, 3, 0)
let v2 = (2, 0, 0)
let v3 = (3, 0, 0)
let need ?(since = v1) ?(before = v2) target = { target; since; before }
let read path = In_channel.with_open_bin path In_channel.input_all

let submit owner version requires dir path =
  let file p = (p, read (Filename.concat dir p)) in
  {
    owner;
    version;
    requires;
    sources = [ file "midnite.toml"; file ("src/" ^ path ^ ".nite") ];
  }

let original = submit stack v12 [] "stack" "Stack"
let lazy_stack = submit stack v2 [] "stack-lazy" "Stack"
let parsing = submit parser v1 [ need ~before:v3 stack ] "parser" "Parser"
let client = submit batches v1 [ need parser ] "batches" "Batches"

let edit s f =
  let change (p, text) = (p, if p = "midnite.toml" then text else f text) in
  { s with sources = List.map change s.sources }

let larger =
  edit { original with version = v13 } (fun text ->
      String.replace_first ~sub:", to_list" ~by:", size\n    , to_list" text
      ^ "\n\nfun size(stack) = List.length(to_list(stack))\n")

let explain = function
  | Unauthorized -> "unauthorized"
  | Version_taken -> "version taken"
  | Invalid message | Storage message -> message
  | Resolution error -> Selection.explain error
  | Check d -> d.message
  | Major_required _ -> "major required"
  | Environment_unavailable _ -> "environment unavailable"
  | Not_found -> "release not found"
  | Damaged_history -> "damaged history"

let ok = function Ok x -> x | Error e -> fail (explain e)
let rejected = function Ok _ -> fail "unexpected success" | Error e -> e

let expect e result =
  let got = rejected result in
  if got <> e then failf "expected %s, got %s" (explain e) (explain got)

let publish t publisher s =
  match ok (accept t ~publisher s) with
  | Accepted r -> r
  | Already_accepted _ -> fail "expected a new release"

let retry t publisher s =
  match ok (accept t ~publisher s) with
  | Already_accepted r -> r
  | Accepted _ -> fail "retry wrote another release"

let comparison r =
  match r.comparisons with [ c ] -> c | _ -> fail "expected one upgrade"

let pins r =
  List.map (fun (r : release) -> (r.package, r.version)) r.graph.releases

let same label a b = check bool label true (a = b)

let grant ?(authority = "company") t scope p =
  ok (assign t ~authority ~scope (Some p))

let rec remove path =
  if (Unix.lstat path).st_kind = S_DIR then begin
    Array.iter
      (fun part -> remove (Filename.concat path part))
      (Sys.readdir path);
    Unix.rmdir path
  end
  else Unix.unlink path

let service ?(language = "trial-1") ?(library = Standard_library.modules)
    ?(policy = Advise) directory =
  let staging =
    Filename.temp_dir ~temp_dir:(Filename.dirname directory) "writer-" ""
  in
  local ~directory ~staging ~language ~library ~policy

let trial ?(policy = Advise) test () =
  let dir = Unix.realpath (Filename.temp_dir "midnite-accept-" "") in
  Fun.protect ~finally:(fun () -> remove dir) @@ fun () ->
  let directory = Filename.concat dir "history" in
  Unix.mkdir directory 0o700;
  let t = service ~policy directory in
  grant t "garden" garden;
  grant t "community" community;
  grant t "shop" shop;
  test directory t

let retries directory t =
  let first = publish t garden original in
  let accept = accept t ~publisher:garden in
  same "reordered files, same receipt" first
    (retry (service directory) garden
       { original with sources = List.rev original.sources });
  expect Version_taken (accept (edit original (fun text -> text ^ "\n")));
  let p = publish t community parsing in
  expect Version_taken
    (Acceptance.accept t ~publisher:community
       { parsing with requires = [ need stack ] });
  let minor = publish t garden larger in
  same "added size" Minor (comparison minor).advice;
  same "one write per release" (first.sequence + 2) minor.sequence;
  same "retry does not update Stack" p
    (retry (service directory) community parsing);
  same "earlier selection" [ (stack, v12) ] (pins p);
  let patch = publish t garden { larger with version = (1, 3, 1) } in
  same "same checked surface" Patch (comparison patch).advice

let delegation directory t =
  let first = publish t garden original in
  let rotated = { garden with key = "second" } in
  expect Unauthorized (accept t ~publisher:rotated original);
  grant t "garden" rotated;
  expect Unauthorized (accept t ~publisher:garden original);
  same "key rotation preserves attribution" first (retry t rotated original);
  let next = publish t rotated larger in
  ok (assign t ~authority:"company" ~scope:"garden" None);
  expect Unauthorized (accept t ~publisher:rotated larger);
  grant t "garden" shop;
  expect Version_taken
    (accept t ~publisher:shop { lazy_stack with version = v12 });
  same "transfer doesn't rewrite authorship" next (retry t shop larger);
  let after = publish (service directory) shop lazy_stack in
  same "same history under new management" v13 (comparison after).earlier;
  expect Unauthorized (accept t ~publisher:shop parsing);
  let elsewhere = { original with owner = id "public:garden/stack" } in
  expect Unauthorized (accept t ~publisher:shop elsewhere);
  grant ~authority:"public" t "garden" garden;
  same "independent history" [] (publish t garden elsewhere).comparisons

let inputs _ t =
  let reject s =
    match rejected (accept t ~publisher:garden s) with
    | Invalid _ -> ()
    | e -> fail (explain e)
  in
  let extra path =
    { original with sources = (path, "extra") :: original.sources }
  in
  List.iter
    (fun p -> reject (extra p))
    [
      "midnite.toml";
      "src/Stack.nite";
      "src/STACK.nite";
      "src/../Stack.nite";
      "/src/Stack.nite";
      "test/StackTest.nite";
      "src/Unused.nite";
      ".env";
    ];
  reject (edit original (fun _ -> "\xff"));
  reject { original with version = (0, 1, 0) };
  reject { original with requires = [ need ~since:v2 parser ] };
  reject { original with requires = [ need parser; need parser ] };
  let bad_manifest = { original with owner = queue } in
  List.iter
    (fun s ->
      match rejected (accept t ~publisher:garden s) with
      | Check _ -> ()
      | e -> fail (explain e))
    [
      bad_manifest;
      { original with requires = [ need parser ] };
      edit original (fun text -> text ^ "\nwrong : Int = True\n");
    ];
  expect Not_found (replay t stack v12);
  ignore (publish t garden original)

let private_source directory t =
  let encoding = id "company:community/encoding" in
  let hex = submit encoding v1 [] "encoding" "Hex" in
  (* Table exists on disk beside Hex. Only submitted bytes count. *)
  (match rejected (accept t ~publisher:community hex) with
  | Check d ->
      check bool "missing helper" true
        (String.includes ~affix:"`Table`" d.message)
  | e -> fail (explain e));
  let helper = read "encoding/src/Table.nite" in
  let with_table text =
    { hex with sources = ("src/Table.nite", text) :: hex.sources }
  in
  let first = publish t community (with_table helper) in
  let r, contract = ok (replay (service directory) encoding v1) in
  same "complete snapshot" first r;
  same "only Hex is exposed" [ "Hex" ] (Contract.modules contract);
  same "no test kit" [] (pins r);
  let modified = with_table (helper ^ "\n") in
  expect Version_taken (accept t ~publisher:community modified);
  let update = publish t community { modified with version = (1, 0, 1) } in
  same "private helper bytes changed, API did not" Patch
    (comparison update).advice

let access_policy directory t =
  let remote = id "public:garden/stack" in
  grant ~authority:"public" t "garden" garden;
  ignore (publish t garden { original with owner = remote });
  let p = { parsing with requires = [ need remote ] } in
  let denied = Resolution (Denied { from = parser; dependency = remote }) in
  ok (access t ~from:batches ~target:remote true);
  expect denied (accept t ~publisher:community p);
  ok (access t ~from:parser ~target:remote true);
  let external_parser = publish t community p in
  let old = publish t shop client in
  same "explicit external owner" [ (parser, v1); (remote, v12) ] (pins old);
  ok (access t ~from:parser ~target:remote false);
  expect denied (replay (service directory) batches v1);
  same "a receipt is not permission to use the release" external_parser
    (retry t community p);
  ignore (publish t garden original);
  let local = { parsing with version = v12; requires = [ need stack ] } in
  (* The new graph is permitted, but comparing it still needs the old one. *)
  expect denied (accept t ~publisher:community local);
  ok (access t ~from:parser ~target:remote true);
  let moved = publish t community local in
  same "only the supplier's authority changed" external_parser.release.digest
    moved.release.digest;
  let report = comparison moved in
  same "different dependencies"
    [ (stack, Added); (remote, Removed) ]
    report.requirements;
  same "the public type changed owner" [ Contract.Review ]
    (List.map (fun (c : Contract.change) -> c.impact) report.api);
  same "audit uses exact pins" old (fst (ok (replay t batches v1)))

let intervals _ t =
  ignore (publish t garden original);
  ignore (publish t community parsing);
  let next patch requirement change =
    let r =
      publish t community
        { parsing with version = (1, 0, patch); requires = [ requirement ] }
    in
    let c = comparison r in
    same "unchanged source, API and selected versions"
      (parsing.sources |> digest, [], [])
      (r.release.digest, c.api, c.pins);
    same "direct requirement" [ (stack, change) ] c.requirements;
    same "not a patch verdict" Review c.advice
  in
  next 1 (need ~since:v12 stack) Narrowed;
  next 2 (need stack) Widened;
  next 3 (need ~since:v12 ~before:v3 stack) Shifted

let private_edge _ t =
  ignore (publish t garden original);
  let metrics version uses =
    let dependencies =
      if uses then "\n[dependencies]\n'garden/stack' = { modules = ['Stack'] }"
      else ""
    in
    let body =
      if uses then
        "import Stack\ncount = List.length(Stack.to_list(Stack.empty()))"
      else "count = 0"
    in
    {
      owner = id "company:shop/metrics";
      version;
      requires = (if uses then [ need stack ] else []);
      sources =
        [
          ( "midnite.toml",
            "[package]\nname = 'shop/metrics'\nexposes = ['Metrics']"
            ^ dependencies );
          ("src/Metrics.nite", "module Metrics exposing (count)\n" ^ body);
        ];
    }
  in
  ignore (publish t shop (metrics v1 false));
  List.iter
    (fun (v, uses, change) ->
      let report = comparison (publish t shop (metrics v uses)) in
      same "private use, same public API" [] report.api;
      same "changed requirements" [ (stack, change) ] report.requirements;
      same "review" Review report.advice)
    [ (v12, true, Added); (v13, false, Removed) ]

let same_client = { client with version = (1, 0, 1) }

let loses_equality t =
  match rejected (accept t ~publisher:shop same_client) with
  | Check d ->
      check bool "the unchanged client loses ==" true
        (String.includes ~affix:"`==` can't compare" d.message)
  | e -> fail (explain e)

let history directory t =
  ignore (publish t garden original);
  let first = publish t community parsing in
  let old = publish t shop client in
  ignore (publish t garden lazy_stack);
  let t = service directory in
  (* There isn't even a second Parser yet. A new resolution of the first
     release already selects Stack 2, unlike its original locked graph. *)
  loses_equality t;
  let update = publish t community { parsing with version = (1, 1, 0) } in
  let report = comparison update in
  same "identical parser bytes" first.release.digest update.release.digest;
  same "no change to the interval" [] report.requirements;
  same "different shared release" [ (stack, Some v12, Some v2) ] report.pins;
  same "not a patch" Major report.advice;
  (match report.api with
  | [ { impact = Breaking; message } ] ->
      check string "what broke"
        "`company:garden/stack:Stack.Stack` lost `Eq`; clients can no longer \
         use `==`"
        message
  | _ -> fail "expected loss of structural equality");
  same "recheck the original three-package graph" old
    (fst (ok (replay t batches v1)));
  let prior, previous = ok (replay t parser v1) in
  let later, current = ok (replay t parser (1, 1, 0)) in
  same "prior receipt" first prior;
  same "new receipt" update later;
  same "reproduced from the two stored graphs" (Ok report.api)
    (Contract.changes ~previous ~current);
  loses_equality t

let enforce _ t =
  ignore (publish t garden original);
  ignore (publish t community parsing);
  ignore (publish t shop client);
  ignore (publish t garden lazy_stack);
  (match
     rejected
       (accept t ~publisher:community { parsing with version = (1, 1, 0) })
   with
  | Major_required c -> same "same evidence, refused" Major c.advice
  | e -> fail (explain e));
  expect Not_found (replay t parser (1, 1, 0));
  let major = publish t community { parsing with version = v2 } in
  same "no failed baseline" v1 (comparison major).earlier;
  (* Requiring a major bump doesn't protect new users of Parser 1.0.0. *)
  loses_equality t;
  (* Fix the old release line by tightening the interval. The later major
     must neither supply the baseline nor be retroactively re-compared. *)
  let patch =
    publish t community
      { parsing with version = (1, 0, 1); requires = [ need stack ] }
  in
  same "maintenance release" v1 (comparison patch).earlier;
  same "the narrower interval restores a fresh build"
    [ (parser, (1, 0, 1)); (stack, v12) ]
    (pins (publish t shop same_client));
  same "original evidence for v2" major
    (retry t community { parsing with version = v2 })

let late_minor _ t =
  ignore (publish t garden original);
  let later = publish t garden { original with version = (1, 4, 0) } in
  (* size would appear in 1.3.0, then disappear again in the already
     accepted 1.4.0. Checking only 1.2.0 -> 1.3.0 misses this break. *)
  (match rejected (accept t ~publisher:garden larger) with
  | Major_required c ->
      same "forward upgrade" (v13, (1, 4, 0)) (c.earlier, c.later)
  | e -> fail (explain e));
  expect Not_found (replay t stack v13);
  let safe = publish t garden { original with version = v13 } in
  let upgrades =
    List.map (fun c -> (c.earlier, c.later, c.advice)) safe.comparisons
  in
  same "both adjacent upgrades"
    [ (v12, v13, Patch); (v13, (1, 4, 0), Patch) ]
    upgrades;
  same "two stored comparisons" safe (fst (ok (replay t stack v13)));
  same "no rewrite of 1.4.0" later (fst (ok (replay t stack (1, 4, 0))))

let diamond _ t =
  let q = submit queue v1 [ need ~since:v12 stack ] "queue" "Queue" in
  let b =
    submit batch v1
      [ need queue; need ~before:v3 stack ]
      "queue-batch" "Queue/Batch"
  in
  let app =
    submit jobs v1 [ need parser; need queue; need batch ] "jobs" "Main"
  in
  List.iter (fun s -> ignore (publish t garden s)) [ original; q; b ];
  ignore (publish t community parsing);
  let r = publish t shop app in
  same "one shared Stack, no test-only dependencies"
    [ (parser, v1); (queue, v1); (batch, v1); (stack, v12) ]
    (pins r);
  ignore (publish t garden larger);
  same "order does not cause a fresh selection" r
    (retry t shop { app with requires = List.rev app.requires });
  let update = publish t shop { app with version = (1, 0, 1) } in
  same "only a transitive pin changed"
    [ (stack, Some v12, Some v13) ]
    (comparison update).pins;
  same "a different pin alone needs review" Review (comparison update).advice;
  ignore (publish t garden lazy_stack);
  let second = publish t community { parsing with version = v12 } in
  same "Parser checked with Stack 2" [ (stack, v2) ] (pins second);
  let composed = publish t shop { app with version = (1, 0, 2) } in
  same "the same Parser also checks with Queue's Stack 1"
    [ (parser, v12); (queue, v1); (batch, v1); (stack, v13) ]
    (pins composed);
  same "the old graph remains valid" r (fst (ok (replay t jobs v1)))

let environment directory t =
  let first = publish t garden original in
  let other = service ~language:"trial-2" directory in
  let missing = Environment_unavailable first.environment in
  expect missing (replay other stack v12);
  expect missing (accept other ~publisher:garden larger);
  expect missing (accept other ~publisher:community parsing);
  same "the receipt is not a new compilation" first
    (retry other garden original);
  let library = List.remove_assoc "Test" Standard_library.modules in
  let different_library = service ~library directory in
  expect missing (replay different_library stack v12);
  expect missing (accept different_library ~publisher:garden larger);
  ignore (publish t garden larger)

let record directory r =
  Filename.concat directory (Printf.sprintf "%08d.json" r.sequence)

let damage directory r ~sub ~by =
  let path = record directory r in
  let stored = read path in
  let bytes = String.replace_first ~sub ~by stored in
  check bool "changed stored evidence" true (bytes <> stored);
  Out_channel.with_open_bin path (fun ch -> output_string ch bytes)

let damaged directory t =
  let first = publish t garden original in
  ignore (publish t community parsing);
  damage directory first ~sub:"Stack(value :: items)" ~by:"Stack(items)";
  expect Damaged_history (replay (service directory) parser v1);
  expect Damaged_history (accept t ~publisher:garden larger)

let damaged_interval directory t =
  ignore (publish t garden original);
  let first = publish t community parsing in
  damage directory first ~sub:"3.0.0" ~by:"2.0.0";
  expect Damaged_history (replay (service directory) parser v1)

let missing_record directory t =
  let first = publish t garden original in
  ignore (publish t garden larger);
  Unix.unlink (record directory first);
  expect Damaged_history (replay t stack v13);
  expect Damaged_history (accept (service directory) ~publisher:garden original)

(* A second process takes the next slot while the first already has a
   checked decision and a complete but still unnamed file. Never sleep or
   depend on which process the scheduler favours. *)
let child ?(exit = 0) operation =
  match Unix.fork () with
  | 0 ->
      Unix._exit
        (try
           operation ();
           0
         with _ -> 1)
  | pid -> (
      match snd (Unix.waitpid [] pid) with
      | WEXITED code -> check int "child exit" exit code
      | WSIGNALED _ | WSTOPPED _ -> fail "child interrupted")

let intervene directory f =
  let first = ref true in
  fun () ->
    if !first then begin
      first := false;
      child (fun () -> f (service directory))
    end

let competitors directory t =
  let wins publisher submission =
    intervene directory (fun other ->
        ignore (publish other publisher submission))
  in
  expect Version_taken
    (accept ~staged:(wins garden original) t ~publisher:garden
       (edit original (fun text -> text ^ "\n")));
  let first = retry t garden original in
  let duplicate =
    ok (accept ~staged:(wins community parsing) t ~publisher:community parsing)
  in
  same "one result for concurrent retries"
    (Already_accepted (retry t community parsing))
    duplicate;
  let update = { parsing with version = v12 } in
  expect Version_taken
    (accept ~staged:(wins community update) t ~publisher:community
       { update with requires = [ need stack ] });
  let last = retry (service directory) community update in
  same "one committed slot per release" (first.sequence + 2) last.sequence;
  same "winner's original requirements" parsing.requires last.release.requires

let revocation directory t =
  let staged = intervene directory (fun admin -> grant admin "garden" shop) in
  expect Unauthorized (accept ~staged t ~publisher:garden original);
  expect Not_found (replay t stack v12);
  ignore (publish t shop original);
  let staged =
    intervene directory (fun admin ->
        ok (access admin ~from:parser ~target:stack false))
  in
  expect
    (Resolution (Denied { from = parser; dependency = stack }))
    (accept ~staged t ~publisher:community parsing);
  expect Not_found (replay t parser v1)

let selection_race directory t =
  ignore (publish t garden original);
  ignore (publish t community parsing);
  let staged =
    intervene directory (fun writer ->
        ignore (publish writer garden lazy_stack))
  in
  let update = { parsing with version = v12 } in
  let r = ok (accept ~staged t ~publisher:community update) in
  let latest = retry (service directory) community update in
  same "new acceptance" (Accepted latest) r;
  same "reselected after losing the slot" [ (stack, v2) ] (pins latest);
  same "repeated the comparison too" Major (comparison latest).advice

let baseline_race directory t =
  ignore (publish t garden original);
  let staged =
    intervene directory (fun writer -> ignore (publish writer garden larger))
  in
  let update = { original with version = (1, 4, 0) } in
  match rejected (accept ~staged t ~publisher:garden update) with
  | Major_required c ->
      same "check against the intervening addition" v13 c.earlier;
      expect Not_found (replay t stack update.version)
  | e -> fail (explain e)

let interruption directory t =
  (* [_exit] skips normal unwinding and descriptor cleanup by the library. *)
  let disappear () = Unix._exit 42 in
  child ~exit:42 (fun () ->
      ignore
        (accept ~staged:disappear (service directory) ~publisher:garden original));
  expect Not_found (replay t stack v12);
  let first = publish t garden original in
  child ~exit:42 (fun () ->
      ignore (publish (service directory) community parsing);
      disappear ());
  let stored = retry (service directory) community parsing in
  same "lost reply, one stored result" (first.sequence + 1) stored.sequence;
  same "complete graph" [ (stack, v12) ] (pins stored);
  same "complete sources" stored (fst (ok (replay t parser v1)))

let () =
  let test name f = test_case name `Quick (trial f) in
  run "Release acceptance"
    [
      ( "identity",
        [
          test "retry, source and requirements" retries;
          test "key rotation and transfer" delegation;
          test "reject invalid inputs before taking a version" inputs;
          test "retain private source but not test dependencies" private_source;
          test "authority grants belong to individual edges" access_policy;
        ] );
      ( "commit",
        [
          test "competing sources, identical retries and competing intervals"
            competitors;
          test "transfer or revoke access while a writer is staging" revocation;
          test "a new supplier wins the slot" selection_race;
          test_case "a new comparison baseline wins the slot" `Quick
            (trial ~policy:Require_major baseline_race);
          test "abrupt exit before commit and lost reply after it" interruption;
        ] );
      ( "history",
        [
          test "requirements only" intervals;
          test "a dependency hidden from the API" private_edge;
          test "compare original graphs, then try the unchanged client" history;
          test_case "reject a proven break under the same major" `Quick
            (trial ~policy:Require_major enforce);
          test_case "a late minor must not break a subsequent upgrade" `Quick
            (trial ~policy:Require_major late_minor);
          test "one transitive pin across four imports" diamond;
          test "no substitute language environment" environment;
          test "no fallback on damaged sources" damaged;
          test "detect damaged intervals even when the pin still fits"
            damaged_interval;
          test "a hole in the history is not a free version" missing_record;
        ] );
    ]
