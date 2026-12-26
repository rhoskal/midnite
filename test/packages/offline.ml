open Frontend
open Selection

let stop message =
  prerr_endline message;
  exit 1

type action = Select | Require_new_parser | Replay

(* Model two installations with independent approvals of the same sources.
   Only the caller decides which installation is in use, never the lock. *)
let authority, action =
  match Sys.argv with
  | [| _; ("company" | "public") as source; "select" |] -> (source, Select)
  | [| _; ("company" | "public") as source; "select"; "--new-parser" |] ->
      (source, Require_new_parser)
  | [| _; ("company" | "public") as source; "replay" |] -> (source, Replay)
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
let first = (1, 0, 0)
let second = (2, 0, 0)
let next_parser = (1, 1, 0)
let with_to_list = (1, 2, 0)
let need ?(since = first) ?(before = second) target = { target; since; before }

(* Stand in for previously authenticated release records. In particular, do
   not compute the expected digests from the same cache we're about to use.
   The two newer releases are the named-argument edits in versions.t. *)
let approved =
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

let policy =
  {
    allow =
      (fun ~from target ->
        (from = jobs || from.authority = Some authority)
        && target.authority = Some authority);
    approved = (fun r -> List.mem r approved);
  }

let lookup id =
  Printf.eprintf "catalogue %s\n%!" (name id);
  Some (List.filter (fun r -> r.package = id) approved)

let physical path =
  let open Host.Directory in
  with_existing (Filename.dirname path) @@ fun dir ->
  using (file_at dir (Filename.basename path) Read) read_all

(* The lock never supplies a path. Only these exact releases are on disk. *)
let cache =
  [
    ((parser, first), ("parser", "src/Parser.nite"));
    ((queue, first), ("queue", "src/Queue.nite"));
    ((batch, first), ("queue-batch", "src/Queue/Batch.nite"));
    ((stack, with_to_list), ("stack", "src/Stack.nite"));
  ]

let read id version =
  Printf.eprintf "cache %s@%s\n%!" (name id) (number version);
  Option.bind (List.assoc_opt (id, version) cache) @@ fun (dir, source) ->
  let file path = (path, physical (Filename.concat dir path)) in
  try Some [ file Workspace.manifest; file source ]
  with Unix.Unix_error _ -> None

let get = function Ok x -> x | Error e -> stop (explain e)

(* Version intervals are inputs to the trial, not manifest syntax. Check
   production edges everywhere, and test requirements only at the root. *)
let check_edges ?tests owner requires text =
  let scoped = Common.Package_id.scoped in
  let mismatch () =
    stop ("manifest does not match release inputs for " ^ name owner)
  in
  let table (v : Manifest.t) =
    match v.value with Table xs -> xs | _ -> mismatch ()
  in
  let doc = table (Manifest.parse ~filename:Workspace.manifest text) in
  let section key =
    List.assoc_opt key doc |> Option.fold ~none:[] ~some:table
  in
  let check key needs =
    let keys = List.map (fun r -> scoped r.target) needs in
    if List.sort compare (List.map fst (section key)) <> List.sort compare keys
    then mismatch ()
  in
  (match List.assoc_opt "name" (section "package") with
  | Some { value = Text id; _ } when id = scoped owner -> ()
  | _ -> mismatch ());
  check "dependencies" requires;
  Option.iter (check "test-dependencies") tests

(* Serve only this snapshot, under the original paths. Neither listing nor
   reading a module has a fallback to the working tree. *)
let check manifest snapshot =
  let base = Sys.getcwd () in
  let project = Filename.concat base "jobs" in
  let home = Filename.concat (Filename.dirname base) Workspace.manifest in
  let inputs (r, files) =
    check_edges r.package r.requires (List.assoc Workspace.manifest files);
    let dir, _ = List.assoc (r.package, r.version) cache in
    List.map
      (fun (path, text) ->
        (Filename.concat base (Filename.concat dir path), text))
      files
  in
  let files =
    (home, physical home)
    :: (Filename.concat project Workspace.manifest, manifest)
    :: (Filename.concat project "src/Main.nite", physical "jobs/src/Main.nite")
    :: List.concat_map inputs snapshot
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
  let workspace =
    Loader.
      { locate = (fun _ -> None); files = { read; list; workspace = None } }
  in
  let library = Standard_library.modules in
  match
    Result.bind
      (Loader.load_package ~library ~workspace ~directory:project)
      (Semantics.Type_checker.check_package ~library)
  with
  | Error d -> stop d.message
  | Ok contract ->
      Printf.printf "Checked %s: %s\n"
        (Semantics.Contract.name contract)
        (String.concat ", " (Semantics.Contract.modules contract))

let run () =
  let since = if action = Require_new_parser then next_parser else first in
  let dependencies = [ need ~since parser; need queue; need batch ] in
  let project = { root = jobs; dependencies; test_dependencies = [] } in
  let manifest = physical "jobs/midnite.toml" in
  check_edges ~tests:project.test_dependencies jobs dependencies manifest;
  match action with
  | Select | Require_new_parser ->
      print_string (Lockfile.encode (get (select ~policy ~lookup project)))
  | Replay ->
      let lock =
        match Lockfile.decode (In_channel.input_all stdin) with
        | Ok lock -> lock
        | Error msg -> stop msg
      in
      check manifest (get (replay ~policy ~read project lock))

let () =
  try run () with
  | Unix.Unix_error (error, _, _) -> stop (Unix.error_message error)
  | Common.Diagnostics.Error d -> stop d.message
