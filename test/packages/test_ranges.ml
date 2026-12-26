open Alcotest
open Selection
open Acceptance
open Ranges
module Contract = Semantics.Contract

let id s = Option.get (Common.Package_id.of_string s)
let stack = id "company:garden/stack"
let parser = id "company:community/parser"
let queue = id "company:garden/queue"
let batch = id "company:garden/queue-batch"
let jobs = id "company:shop/jobs"
let batches = id "company:shop/batches"
let replicas = id "company:tools/replicas"
let intake = id "company:shop/intake"
let v1 = (1, 0, 0)
let patch = (1, 0, 1)
let v12 = (1, 2, 0)
let v2 = (2, 0, 0)
let v3 = (3, 0, 0)
let v4 = (4, 0, 0)
let need ?(since = v1) ?(before = v2) target = { target; since; before }

let source owner version requires dir path =
  let file path =
    ( path,
      In_channel.with_open_bin (Filename.concat dir path) In_channel.input_all
    )
  in
  {
    owner;
    version;
    requires;
    sources = [ file "midnite.toml"; file ("src/" ^ path ^ ".nite") ];
  }

let original = source stack v12 [] "stack" "Stack"
let lazy_stack = source stack v2 [] "stack-lazy" "Stack"
let parsing = source parser v1 [ need ~before:v3 stack ] "parser" "Parser"
let client = source batches v1 [ need parser ] "batches" "Batches"
let buffering = source queue v1 [ need stack ] "queue" "Queue"

let bridge =
  source batch v1
    [ need queue; need ~before:v3 stack ]
    "queue-batch" "Queue/Batch"

let shop = source jobs v1 [ need parser; need queue; need batch ] "jobs" "Main"
let primary = source replicas v1 [] "replicas" "Replicas"
let agree = source replicas v2 [] "replicas-agree" "Replicas"

let intake_app =
  source intake v1
    [ need ~before:v4 parser; need ~before:v3 replicas ]
    "intake" "Intake"

let change version ~sub ~by =
  let edit (p, text) =
    if p = "src/Stack.nite" then (p, String.replace_first ~sub ~by text)
    else (p, text)
  in
  { original with version; sources = List.map edit original.sources }

let named = change v2 ~sub:"push(stack, value)" ~by:"push(stack, ~value)"

let ok = function
  | Ok x -> x
  | Error (Resolution e) -> fail (explain e)
  | Error (Check d) -> fail d.message
  | Error (Storage s | Invalid s) -> fail s
  | Error _ -> fail "unexpected acceptance failure"

let publisher scope = { account = scope; key = scope ^ "-key" }

let trial test () =
  let base = Unix.realpath (Filename.temp_dir "midnite-ranges-" "") in
  let directory = Filename.temp_dir ~temp_dir:base "history-" "" in
  let staging = Filename.temp_dir ~temp_dir:base "writer-" "" in
  let cleanup () =
    Array.iter
      (fun f -> Unix.unlink (Filename.concat directory f))
      (Sys.readdir directory);
    List.iter Unix.rmdir [ directory; staging; base ]
  in
  Fun.protect ~finally:cleanup @@ fun () ->
  let t =
    local ~directory ~staging ~language:"trial-1"
      ~library:Standard_library.modules ~policy:Require_major
  in
  List.iter
    (fun scope ->
      ok (assign t ~authority:"company" ~scope (Some (publisher scope))))
    [ "community"; "garden"; "tools"; "shop" ];
  test t

let publish t s =
  match ok (accept t ~publisher:(publisher s.owner.scope) s) with
  | Accepted r -> r
  | Already_accepted _ -> fail "expected a new version"

let add t s = ignore (publish t s)
let inspect t s = ok (survey ~budget:64 t s.owner s.version)
let same label expected actual = check bool label true (expected = actual)

let pin target row =
  (List.find (fun r -> r.package = target) row.selection.releases).version

let matrix targets study expected =
  let show row =
    let pins = List.map (fun id -> number (pin id row)) targets in
    let result =
      match row.checked with
      | Ok [] -> "ok"
      | Ok _ -> "changed"
      | Error _ -> "fails"
    in
    String.concat " / " pins ^ ": " ^ result
  in
  check (list string) "all feasible graphs, newest first" expected
    (List.map show study.samples)

let counterexample claim study =
  match assess claim study with
  | Refuted [ witness ] -> witness
  | _ -> fail "expected one counterexample"

let diagnostic row path line column =
  match row.checked with
  | Ok _ -> fail "expected a compiler error"
  | Error d ->
      let at = d.location in
      check bool "original module" true (Filename.check_suffix at.filename path);
      check (pair int int) "failing use" (line, column)
        (at.position.line, at.position.column);
      d

let lower t =
  add t (change v1 ~sub:"    , to_list\n" ~by:"");
  add t original;
  let wide = { buffering with requires = [ need ~before:v3 stack ] } in
  let accepted = publish t wide in
  let study = inspect t wide in
  same "already knowable at acceptance" accepted.sequence study.through;
  matrix [ stack ] study [ "1.2.0: ok"; "1.0.0: fails" ];
  let bad, repair = counterexample Builds study in
  let d = diagnostic bad "src/Queue.nite" 33 23 in
  check string "missing capability" "`Stack` does not expose `to_list`"
    d.message;
  same "raise only the lower bound"
    (Narrow [ need ~since:v12 ~before:v3 stack ])
    repair;
  add t named;
  let minimum = need ~since:v12 stack in
  (match assess Builds (inspect t wide) with
  | Refuted [ (_, a); (_, b) ] ->
      same "both ends need attention"
        (Narrow [ minimum ], Narrow [ minimum ])
        (a, b)
  | _ -> fail "expected two failures with one common repair");
  let fixed = { buffering with version = patch; requires = [ minimum ] } in
  add t fixed;
  same "rechecked" No_counterexample (assess Builds (inspect t fixed))

let interior t =
  add t original;
  let wide = { parsing with requires = [ need ~before:v4 stack ] } in
  let baseline = publish t wide in
  add t named;
  let before = inspect t wide in
  let bad, repair = counterexample Builds before in
  let d = diagnostic bad "src/Parser.nite" 20 50 in
  same "compiler's source fix" (Some "write `~value`") d.hint;
  same "upper bound in the earlier catalogue" (Narrow [ need stack ]) repair;
  add t { original with version = v3 };
  let after = inspect t wide in
  check int "one more release" (before.through + 1) after.through;
  same "never changed the original graph" baseline after.baseline;
  matrix [ stack ] after [ "3.0.0: ok"; "2.0.0: fails"; "1.2.0: ok" ];
  let _, why = counterexample Builds after in
  same "no interval keeps both working ends" (Interior stack) why

let indirect t =
  add t original;
  add t parsing;
  let first = publish t client in
  List.iter (add t) [ buffering; bridge; shop ];
  add t lazy_stack;
  let library = inspect t parsing in
  matrix [ stack ] library [ "2.0.0: changed"; "1.2.0: ok" ];
  same "Parser always checks" No_counterexample (assess Builds library);
  let loss, repair = counterexample Keeps_api library in
  (match loss.checked with
  | Ok [ { impact = Contract.Breaking; message } ] ->
      check bool "lost equality" true
        (String.includes ~affix:"lost `Eq`" message)
  | _ -> fail "expected a checked breaking change");
  same "only Parser declares this edge" (Narrow [ need stack ]) repair;
  let bad, why = counterexample Builds (inspect t client) in
  let d = diagnostic bad "src/Batches.nite" 15 5 in
  check bool "the same client loses ==" true
    (String.includes ~affix:"`==` can't compare" d.message);
  same "no direct edit separates these graphs; identify the supplier's edge"
    (Transitive
       [
         {
           requester = (parser, v1);
           request = need ~before:v3 stack;
           working = v12;
           failing = v2;
         };
       ])
    why;
  (* Queue's upper bound makes Stack 2 impossible in Jobs. Don't blame
     that client for a graph it cannot select. *)
  matrix [ stack ] (inspect t shop) [ "1.2.0: ok" ];
  add t { parsing with version = patch; requires = [ need stack ] };
  matrix [ parser; stack ] (inspect t client)
    [ "1.0.1 / 1.2.0: ok"; "1.0.0 / 2.0.0: fails"; "1.0.0 / 1.2.0: ok" ];
  let fixed =
    { client with version = patch; requires = [ need ~since:patch parser ] }
  in
  add t fixed;
  same "exclude the old promise too" No_counterexample
    (assess Builds (inspect t fixed));
  same "historical replay unaffected" first (fst (ok (replay t batches v1)))

let reference t =
  (* Same final catalogue, but was Parser accepted before or after Stack 2? *)
  let history order t =
    List.iter (add t) order;
    let study = inspect t parsing in
    match accept t ~publisher:(publisher "shop") client with
    | Error (Check d) -> (study, d)
    | _ -> fail "fresh Batches should fail on Stack 2"
  in
  let early, d = history [ original; parsing; lazy_stack ] t in
  let late, e = trial (history [ original; lazy_stack; parsing ]) () in
  same "same published Parser" early.baseline.release late.baseline.release;
  let graphs study = List.map (fun s -> s.selection) study.samples in
  same "same set of possible graphs" (graphs early) (graphs late);
  same "same downstream failure" d e;
  matrix [ stack ] early [ "2.0.0: changed"; "1.2.0: ok" ];
  matrix [ stack ] late [ "2.0.0: ok"; "1.2.0: changed" ];
  let loss, _ = counterexample Keeps_api early in
  same "early baseline: Stack 2 takes away equality" v2 (pin stack loss);
  match assess Keeps_api late with
  | Review
      [
        ({ checked = Ok [ { impact = Contract.Addition; message } ]; _ } as gain);
      ] ->
      same "late baseline: Stack 1 adds equality" v12 (pin stack gain);
      check bool "the opposite direction" true
        (String.includes ~affix:"gained `Eq`" message)
  | _ -> fail "the accepted contract never promised equality"

let review t =
  add t original;
  add t parsing;
  add t client;
  add t (change v2 ~sub:"pop(stack)" ~by:"pop(~stack)");
  let study = inspect t parsing in
  same "Parser doesn't call pop" No_counterexample (assess Builds study);
  (match assess Keeps_api study with
  | Review [ { checked = Ok [ { impact = Contract.Review; message } ]; _ } ] ->
      check bool "shared supplier" true
        (String.includes ~affix:"Stack.pop" message)
  | _ -> fail "a shared supplier edit alone is not a proven break");
  matrix [ stack ] (inspect t client) [ "2.0.0: ok"; "1.2.0: ok" ]

let same_major t =
  (* Every interval stays in one major. A change classified as Review
     still passes the stricter major-version check. *)
  let v11 = (1, 1, 0) in
  add t lazy_stack;
  add t { parsing with requires = [ need ~since:v2 ~before:v3 stack ] };
  add t primary;
  let middle = publish t { agree with version = v11 } in
  (match middle.comparisons with
  | [ { advice = Acceptance.Review; _ } ] -> ()
  | _ -> fail "new equality constraint should require review");
  add t { primary with version = v12 };
  let app = { intake_app with requires = [ need parser; need replicas ] } in
  add t app;
  let study = inspect t app in
  matrix [ replicas ] study [ "1.2.0: ok"; "1.1.0: fails"; "1.0.0: ok" ];
  let _, why = counterexample Builds study in
  same "not just a cross-major hazard" (Interior replicas) why

let behaviour t =
  List.iter (add t) [ original; parsing; buffering; bridge; shop ];
  (* ranges.t actually runs this edit. The input types and result type
     say nothing about whether the jobs are appended in the right order. *)
  let remove_reverse (p, text) =
    (p, String.replace_first ~sub:"    |> List.reverse()\n" ~by:"" text)
  in
  let changed =
    publish t
      {
        bridge with
        version = patch;
        sources = List.map remove_reverse bridge.sources;
      }
  in
  check bool "different bytes" true
    (changed.release.digest <> digest bridge.sources);
  let study = inspect t shop in
  matrix [ batch ] study [ "1.0.1: ok"; "1.0.0: ok" ];
  same "neither check proves FIFO order" No_counterexample
    (assess Keeps_api study)

let mixed t =
  (* Each Parser major uses the matching Stack major. Replicas has no
     dependency on either of them. Every supplier checks in isolation. *)
  let matching version before =
    { parsing with version; requires = [ need ~since:version ~before stack ] }
  in
  List.iter (add t)
    [
      original;
      matching v1 v2;
      lazy_stack;
      matching v2 v3;
      { original with version = v3 };
      matching v3 v4;
      primary;
      agree;
    ];
  let accepted = publish t intake_app in
  let study = inspect t intake_app in
  same "all six combinations already exist" accepted.sequence study.through;
  matrix [ parser; replicas ] study
    [
      "3.0.0 / 2.0.0: ok";
      "3.0.0 / 1.0.0: ok";
      "2.0.0 / 2.0.0: fails";
      "2.0.0 / 1.0.0: ok";
      "1.0.0 / 2.0.0: ok";
      "1.0.0 / 1.0.0: ok";
    ];
  let bad, why = counterexample Builds study in
  same "both pins work elsewhere" Combination why;
  let d = diagnostic bad "src/Intake.nite" 16 27 in
  check bool "the two changes meet at choose" true
    (String.includes ~affix:"Replicas.choose" d.message);
  check bool "the joint requirement" true
    (String.includes ~affix:"needs `Eq`" (Option.get d.hint));
  same "enough for the first graph isn't enough for the claim"
    (Error (Resolution Budget_exhausted))
    (survey ~budget:3 t intake v1);
  (* Realise the counterexample with ordinary newest-first selection: a
     second client of Parser needs its 2.x line. Intake is unchanged. *)
  let daily since before =
    {
      owner = id "company:shop/daily";
      version = v1;
      requires = [ need intake; need ~since ~before parser ];
      sources =
        [
          ( "midnite.toml",
            {|[package]
name = "shop/daily"
exposes = ["Daily"]
[dependencies]
"shop/intake" = { modules = ["Intake"] }
"community/parser" = { modules = ["Parser"] }
|}
          );
          ( "src/Daily.nite",
            {|module Daily exposing (accept?, preview)
import Intake
import Parser
fun preview(text) = Parser.batch(text, String.to_int)
fun accept?(a, b) = Intake.accept?(a, b)
|}
          );
        ];
    }
  in
  same "a downstream consumer selects the exact failing call" (Error (Check d))
    (accept t ~publisher:(publisher "shop") (daily v2 v3));
  add t (daily v3 v4)

let denied t =
  let remote = id "public:garden/stack" in
  ok (assign t ~authority:"public" ~scope:"garden" (Some (publisher "garden")));
  add t { original with owner = remote };
  add t original;
  let allow yes = ok (access t ~from:parser ~target:remote yes) in
  allow true;
  add t { parsing with requires = [ need remote ] };
  add t { parsing with version = v2; requires = [ need stack ] };
  let app = { client with requires = [ need ~before:v3 parser ] } in
  let accepted = publish t app in
  allow false;
  same "one graph still works" accepted (fst (ok (replay t batches v1)));
  same "no complete claim after denial on the older branch"
    (Error (Resolution (Denied { from = parser; dependency = remote })))
    (survey ~budget:64 t batches v1)

let () =
  let test name f = test_case name `Quick (trial f) in
  run "Dependency promises"
    [
      ( "ranges",
        [
          test "newest works, oldest fails" lower;
          test "a new working endpoint conceals a broken middle" interior;
          test "builds, but loses an accepted capability" indirect;
          test "identical choices, different reference graphs" reference;
          test "review is not a counterexample" review;
          test "a broken middle within a single major" same_major;
          test "four passing corners and one incompatible pair" mixed;
          test "unchanged API, different job order" behaviour;
          test "no partial approval when an alternate graph is denied" denied;
        ] );
    ]
