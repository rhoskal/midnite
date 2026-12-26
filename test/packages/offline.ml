open Frontend
open Selection

let stop message =
  prerr_endline message;
  exit 1

type action =
  | Select of version
  | Replay
  | Fixtures
  | Check_scope of string
  | Check_pin

let first = (1, 0, 0)
let next_parser = (1, 1, 0)

(* Model two installations with independent approvals of the same sources.
   Only the caller decides which installation is in use, never the lock. *)
let authority, action, records =
  match Sys.argv with
  | [| _; ("company" | "public") as source; "select" |] ->
      (source, Select first, None)
  | [| _; ("company" | "public") as source; "select"; "--new-parser" |] ->
      (source, Select next_parser, None)
  | [| _; ("company" | "public") as source; "replay" |] -> (source, Replay, None)
  (* Private interface to the TUF test parent, not options for Midnite. *)
  | [| _; "company"; "fixtures" |] -> ("company", Fixtures, None)
  | [| _; "company"; "check-scope"; scope |] ->
      ("company", Check_scope scope, None)
  | [| _; "company"; "check-pin" |] -> ("company", Check_pin, None)
  | [| _; "company"; "select"; "--test-records"; file; unavailable |] ->
      let scopes =
        if unavailable = "" then [] else String.split_on_char ',' unavailable
      in
      ("company", Select first, Some (file, scopes))
  | [| _; "company"; "replay"; "--test-records"; file |] ->
      ("company", Replay, Some (file, []))
  | _ ->
      stop
        "usage: offline.exe (company | public) (select [--new-parser] | replay)"

let id name = Option.get (Common.Package_id.of_string name)
let jobs = id "company:shop/jobs"
let package scope name = id (authority ^ ":" ^ scope ^ "/" ^ name)
let parser = package "community" "parser"
let queue = package "garden" "queue"
let batch = package "garden" "queue-batch"
let stack = package "garden" "stack"
let second = (2, 0, 0)
let with_to_list = (1, 2, 0)
let need ?(since = first) ?(before = second) target = { target; since; before }

(* Stand in for previously authenticated release records. In particular, do
   not compute the expected digests from the same cache we're about to use.
   The two newer releases are the named-argument edits in versions.t. *)
let fixtures =
  let entry package version requires digest =
    { package; version; requires; digest }
  in
  [
    entry parser first
      [ need stack ]
      "3c6b85a4b0cd73303d82315b9a2cde6ebd87a67de55c1efdc293565dc6a2d9c5";
    entry parser next_parser
      [ need ~since:second ~before:(3, 0, 0) stack ]
      "26183f15b7843e04a5e1c26b158e2b13ae67dd8e27498d8964f6e896be2cc027";
    entry queue first
      [ need ~since:with_to_list stack ]
      "413ff6a3f087a1400eafdc08ce61c0f58390fce5095398236dad2b6a35ca3089";
    entry batch first
      [ need queue; need ~since:with_to_list ~before:(3, 0, 0) stack ]
      "9b31ba4b0e9aff70ff8dc3fb9fb5bab397e5528e5a6f448118ef6750cd83f4d2";
    entry stack with_to_list []
      "f7b0a005ab88d3fec038faf00560a35724e9fb439568c9586384dedc94c573b5";
    entry stack second []
      "9b3755d17b0a74cc700d30bb9075aa9edbcbc59e6c4a9fc9f38489acaef8c12c";
  ]

let policy approved =
  {
    allow =
      (fun ~from target ->
        (from = jobs || from.authority = Some authority)
        && target.authority = Some authority);
    approved = (fun r -> List.mem r approved);
  }

let lookup approved unavailable id =
  Printf.eprintf "catalogue %s\n%!" (name id);
  if List.mem id.scope unavailable then None
  else Some (List.filter (fun r -> r.package = id) approved)

let physical path =
  let open Host.Directory in
  with_existing (Filename.dirname path) @@ fun dir ->
  using (file_at dir (Filename.basename path) Read) read_all

(* The lock never supplies a path. The trust trial also stages a patch
   release under stack-update, with its own independently approved digest. *)
let cache =
  [
    ((parser, first), ("parser", "src/Parser.nite"));
    ((queue, first), ("queue", "src/Queue.nite"));
    ((batch, first), ("queue-batch", "src/Queue/Batch.nite"));
    ((stack, with_to_list), ("stack", "src/Stack.nite"));
    ((stack, (1, 2, 1)), ("stack-update", "src/Stack.nite"));
  ]

let read id version =
  Printf.eprintf "cache %s@%s\n%!" (name id) (number version);
  Option.bind (List.assoc_opt (id, version) cache) @@ fun (dir, source) ->
  let file path = (path, physical (Filename.concat dir path)) in
  try Some [ file Workspace.manifest; file source ]
  with Unix.Unix_error _ -> None

let decoded = function Ok x -> x | Error message -> stop message

let get = function
  | Ok x -> x
  | Error e ->
      (* Give the test parent the failed lookup on stdout. It can explain
         its own decision without parsing diagnostics or an unchecked lock. *)
      (if Option.is_some records then
         match e with
         | Unavailable id -> print_string id.scope
         | Unapproved (id, version) ->
             Printf.printf "%s@%s" (name id) (number version)
         | Conflict { target; requests; _ } ->
             let packages =
               List.concat_map (fun r -> List.map fst r.via) requests
             in
             List.sort_uniq compare (target :: packages)
             |> List.iter (fun id -> print_endline (name id))
         | _ -> ());
      stop (explain e)

let targets requirements = List.map (fun r -> r.target) requirements
let absolute path = Filename.concat (Sys.getcwd ()) path

(* Serve only this snapshot, under the original paths. Neither listing nor
   reading a module has a fallback to the working tree. *)
let check root snapshot =
  let inputs (r, files) =
    let dir, source = List.assoc (r.package, r.version) cache in
    let directory = absolute dir in
    let package =
      Workspace.bind ~owner:r.package ~directory ~requires:(targets r.requires)
        (List.assoc Workspace.manifest files)
    in
    (package, (Filename.concat directory source, List.assoc source files))
  in
  let dependencies, sources = List.split (List.map inputs snapshot) in
  let files =
    let main = "jobs/src/Main.nite" in
    (absolute main, physical main) :: sources
  in
  let read path =
    List.assoc_opt path files |> Option.to_result ~none:"not selected"
  in
  let list dir =
    let rec child path =
      let parent = Filename.dirname path in
      if parent = dir then Some (Filename.basename path)
      else if parent = path then None
      else child parent
    in
    List.filter_map (fun (path, _) -> child path) files
    |> List.sort_uniq compare
  in
  let files = Loader.{ read; list; workspace = None } in
  let library = Standard_library.modules in
  match
    Result.bind
      (Loader.load_selected ~library ~files ~root ~dependencies)
      (Semantics.Type_checker.check_package ~library)
  with
  | Error d -> stop d.message
  | Ok contract ->
      Printf.printf "Checked %s: %s\n"
        (Semantics.Contract.name contract)
        (String.concat ", " (Semantics.Contract.modules contract))

let inputs since =
  let dependencies = [ need ~since parser; need queue; need batch ] in
  let project = { root = jobs; dependencies; test_dependencies = [] } in
  (* Check the mutable project's requests before any catalogue or cache read. *)
  let root =
    Workspace.bind ~owner:project.root ~directory:(absolute "jobs")
      ~requires:(targets project.dependencies)
      ~test_dependencies:(targets project.test_dependencies)
      (physical "jobs/midnite.toml")
  in
  let approved, unavailable =
    match records with
    | None -> (fixtures, [])
    | Some (file, scopes) ->
        (decoded (Lockfile.decode_releases (physical file)), scopes)
  in
  (project, root, policy approved, lookup approved unavailable)

let run = function
  | Fixtures -> print_string (Lockfile.encode_releases fixtures)
  | Check_pin -> (
      match Lockfile.pin (In_channel.input_all stdin) with
      | Some (id, _) when id.authority = Some authority -> print_string id.scope
      | _ ->
          stop "expected a company release such as company:garden/stack@1.2.0")
  | Check_scope scope ->
      (* TUF delegates a target path, not the names inside that target. *)
      let rows =
        decoded (Lockfile.decode_releases (In_channel.input_all stdin))
      in
      List.iter
        (fun { package; _ } ->
          if package.authority <> Some authority || package.scope <> scope then
            stop (Printf.sprintf "%s cannot publish %s" scope (name package)))
        rows;
      print_string (Lockfile.encode_releases rows)
  | Select since ->
      let project, _, policy, lookup = inputs since in
      print_string (Lockfile.encode (get (select ~policy ~lookup project)))
  | Replay ->
      let project, root, policy, _ = inputs first in
      let lock = decoded (Lockfile.decode (In_channel.input_all stdin)) in
      check root (get (replay ~policy ~read project lock))

let () =
  try run action with
  | Unix.Unix_error (error, _, _) -> stop (Unix.error_message error)
  | Common.Diagnostics.Error d -> stop d.message
