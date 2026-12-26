open Common
open Frontend
open Semantics
open Selection
module Directory = Host.Directory
module Publication = Host.Publication

type policy = Advise | Require_major
type principal = { account : string; key : string }

type submission = {
  owner : Scope.id;
  version : version;
  requires : requirement list;
  sources : files;
}

type interval = Added | Removed | Narrowed | Widened | Shifted
type advice = Patch | Minor | Review | Major

type comparison = {
  earlier : version;
  later : version;
  api : Contract.change list;
  requirements : (Scope.id * interval) list;
  pins : (Scope.id * version option * version option) list;
  advice : advice;
}

type environment = { language : string; checker : string; library : string }

type receipt = {
  sequence : int;
  publisher : principal;
  release : release;
  graph : lock;
  environment : environment;
  comparisons : comparison list;
}

type outcome = Accepted of receipt | Already_accepted of receipt

type error =
  | Unauthorized
  | Version_taken
  | Invalid of string
  | Resolution of Selection.error
  | Check of Diagnostics.t
  | Major_required of comparison
  | Environment_unavailable of environment
  | Not_found
  | Damaged_history
  | Storage of string

exception Refused of error

let refuse error = raise_notrace (Refused error)
let get f = function Ok x -> x | Error e -> refuse (f e)
let resolution result = get (fun e -> Resolution e) result
let checked result = get (fun d -> Check d) result

type t = {
  directory : string;
  staging : string;
  installed : environment;
  library : (string * string) list;
  policy : policy;
}

(* Conservative for this trial: even a different build of the test harness
   is not automatically a substitute for the accepted checker. *)
let checker = lazy Digest.BLAKE256.(to_hex (file Sys.executable_name))

let local ~directory ~staging ~language ~library ~policy =
  let installed =
    { language; checker = Lazy.force checker; library = digest library }
  in
  { directory; staging; installed; library; policy }

type entry = { receipt : receipt; sources : files }

type history = {
  next : int;
  publishers : ((string * string) * principal option) list;
  edges : ((Scope.id * Scope.id) * bool) list;
  entries : entry list;
}

let empty = { next = 1; publishers = []; edges = []; entries = [] }

let authorized history (id : Scope.id) publisher =
  match id.authority with
  | None -> false
  | Some authority ->
      List.assoc_opt (authority, id.scope) history.publishers
      = Some (Some publisher)

let find history id version =
  List.find_opt
    (fun e ->
      let r = e.receipt.release in
      r.package = id && r.version = version)
    history.entries

let major (n, _, _) = n

(* A late 1.3.0 can introduce a function missing from an already accepted
   1.4.0. Check both upgrades, in version order rather than arrival order. *)
let neighbours history (r : release) =
  let same_package e = e.receipt.release.package = r.package in
  let version e = e.receipt.release.version in
  let oldest a b = compare (version a) (version b) in
  let newest a b = oldest b a in
  let before, after =
    List.filter same_package history.entries
    |> List.partition (fun e -> version e < r.version)
  in
  let same_major e = major (version e) = major r.version in
  List.take 1 (List.sort newest before)
  @ List.take 1 (List.sort oldest (List.filter same_major after))

let in_order (r : release) other proposed existing =
  if r.version < other.release.version then (proposed, existing)
  else (existing, proposed)

let permissions history =
  let allow ~(from : Scope.id) (target : Scope.id) =
    List.assoc_opt (from, target) history.edges
    |> Option.value ~default:(from.authority = target.authority)
  in
  let approved r =
    match find history r.package r.version with
    | Some e -> e.receipt.release = r
    | None -> false
  in
  { allow; approved }

let differences key describe old now =
  let index = List.map (fun r -> (key r, r)) in
  let a = index old and b = index now in
  List.map fst (a @ b)
  |> List.sort_uniq compare
  |> List.filter_map (fun id ->
      let before = List.assoc_opt id a and after = List.assoc_opt id b in
      if before = after then None else Some (describe id before after))

let comparison other release graph api =
  let (earlier, old_graph), (later, new_graph) =
    in_order release other (release, graph) (other.release, other.graph)
  in
  let interval id old now =
    let kind =
      match (old, now) with
      | None, Some _ -> Added
      | Some _, None -> Removed
      | Some a, Some b when a.since <= b.since && b.before <= a.before ->
          Narrowed
      | Some a, Some b when b.since <= a.since && a.before <= b.before ->
          Widened
      | Some _, Some _ -> Shifted
      | None, None -> assert false
    in
    (id, kind)
  in
  let requirements =
    differences (fun r -> r.target) interval earlier.requires later.requires
  in
  let version = Option.map (fun (r : release) -> r.version) in
  let pins =
    differences
      (fun r -> r.package)
      (fun id a b -> (id, version a, version b))
      old_graph.releases new_graph.releases
  in
  let has impact =
    List.exists (fun (c : Contract.change) -> c.impact = impact) api
  in
  let advice =
    if has Breaking then Major
    else if has Review || requirements <> [] || pins <> [] then Review
    else if has Addition then Minor
    else Patch
  in
  {
    earlier = earlier.version;
    later = later.version;
    api;
    requirements;
    pins;
    advice;
  }

(* The local journal is the authority, not a lock or the current checkout.
   An acceptance is one file: no interval with a visible version and missing
   sources, pins or comparison results. The journal is private to this trial. *)
let principal p = `List [ `String p.account; `String p.key ]
let pin id v = name id ^ "@" ^ number v

let encode { receipt = r; sources } =
  let change (c : Contract.change) =
    let kind =
      match c.impact with
      | Breaking -> "breaking"
      | Review -> "review"
      | Addition -> "addition"
    in
    `List [ `String kind; `String c.message ]
  in
  let upgrade c =
    `List
      [
        `String (number c.earlier);
        `String (number c.later);
        `List (List.map change c.api);
      ]
  in
  `Assoc
    [
      ("accepted", `String (pin r.release.package r.release.version));
      ("by", principal r.publisher);
      ("language", `String r.environment.language);
      ("checker", `String r.environment.checker);
      ("library", `String r.environment.library);
      ("digest", `String r.release.digest);
      ("sources", `Assoc (List.map (fun (p, text) -> (p, `String text)) sources));
      ("graph", Lockfile.json r.graph);
      ("upgrades", `List (List.map upgrade r.comparisons));
    ]

let damaged () = refuse Damaged_history
let required = function Some x -> x | None -> damaged ()

let read_principal = function
  | `List [ `String account; `String key ] -> { account; key }
  | _ -> damaged ()

let read_change = function
  | `List [ `String kind; `String message ] ->
      let impact =
        match kind with
        | "breaking" -> Contract.Breaking
        | "review" -> Review
        | "addition" -> Addition
        | _ -> damaged ()
      in
      Contract.{ impact; message }
  | _ -> damaged ()

let restore history (json : Yojson.Basic.t) =
  let next = history.next + 1 in
  match json with
  | `List [ `String "publisher"; `String authority; `String scope; holder ] ->
      let holder =
        match holder with `Null -> None | p -> Some (read_principal p)
      in
      {
        history with
        next;
        publishers = ((authority, scope), holder) :: history.publishers;
      }
  | `List [ `String "access"; `String from; `String target; `Bool allowed ] ->
      let id text = required (Package_id.of_string text) in
      {
        history with
        next;
        edges = ((id from, id target), allowed) :: history.edges;
      }
  | `Assoc
      [
        ("accepted", `String label);
        ("by", by);
        ("language", `String language);
        ("checker", `String checker);
        ("library", `String library);
        ("digest", `String expected);
        ("sources", `Assoc contents);
        ("graph", graph);
        ("upgrades", `List upgrades);
      ] ->
      let package, version = required (Lockfile.pin label) in
      let publisher = read_principal by in
      let graph = required (Lockfile.of_json graph) in
      let sources =
        List.map
          (function p, `String text -> (p, text) | _ -> damaged ())
          contents
      in
      if
        (not (authorized history package publisher))
        || Option.is_some (find history package version)
        || graph.project.root <> package
        || graph.project.test_dependencies <> []
        || digest sources <> expected
        || not (List.for_all (permissions history).approved graph.releases)
      then damaged ();
      let release =
        {
          package;
          version;
          digest = expected;
          requires = graph.project.dependencies;
        }
      in
      let upgrade other = function
        | `List [ `String earlier; `String later; `List changes ] ->
            let c =
              comparison other.receipt release graph
                (List.map read_change changes)
            in
            if earlier <> number c.earlier || later <> number c.later then
              damaged ();
            c
        | _ -> damaged ()
      in
      let adjacent = neighbours history release in
      if List.compare_lengths adjacent upgrades <> 0 then damaged ();
      let comparisons = List.map2 upgrade adjacent upgrades in
      let environment = { language; checker; library } in
      let receipt =
        {
          sequence = history.next;
          publisher;
          release;
          graph;
          environment;
          comparisons;
        }
      in
      { history with next; entries = { receipt; sources } :: history.entries }
  | _ -> damaged ()

let slot i = Printf.sprintf "%08d.json" i

(* Detect accidental damage to the whole entry, including the intervals and
   who authorised it. This is not authentication: the directory is trusted. *)
let checksum name event = digest [ (name, Yojson.Basic.to_string event) ]

let history parent =
  let read history _ =
    let name = slot history.next in
    let fd =
      match Directory.file_at parent name Read with
      | fd -> fd
      | exception Unix.Unix_error (ENOENT, _, _) -> damaged ()
    in
    let text = Directory.using fd Directory.read_all in
    match Yojson.Basic.from_string text with
    | `List [ `String expected; event ] when checksum name event = expected ->
        restore history event
    | _ -> damaged ()
  in
  (* The listing only sets the count. Read exactly the contiguous prefix,
     independent of directory order. A later append occupies our next slot. *)
  List.fold_left read empty (Directory.names parent)

let transact ?(staged = Fun.id) t decide =
  try
    Directory.with_existing t.directory @@ fun parent ->
    Publication.with_workspace (Some t.staging) @@ fun workspace ->
    let rec attempt () =
      let h = history parent in
      match decide h with
      | None, result -> Ok result
      | Some event, result -> (
          let name = slot h.next in
          let write fd =
            let contents = `List [ `String (checksum name event); event ] in
            Directory.write_all fd (Yojson.Basic.to_string contents);
            staged ();
            Ok ()
          in
          (* A concurrent grant, revocation or release takes this same slot.
             No decision made against the losing prefix is reused. *)
          match Publication.at workspace ~parent ~name write with
          | Ok () -> Ok result
          | Error _ as error -> error
          | exception Publication.Occupied -> attempt ())
    in
    attempt ()
  with
  | Refused error -> Error error
  | Diagnostics.Error d -> Error (Check d)
  | Yojson.Json_error _ -> Error Damaged_history
  | Publication.Unavailable ->
      Error (Storage "exclusive publication unavailable")
  | Unix.Unix_error (code, _, _) -> Error (Storage (Unix.error_message code))

let assign t ~authority ~scope publisher =
  transact t @@ fun _ ->
  if not (Package_id.valid_part authority && Package_id.valid_part scope) then
    refuse (Invalid "expected an authority and publisher scope");
  let by = Option.fold ~none:`Null ~some:principal publisher in
  ( Some (`List [ `String "publisher"; `String authority; `String scope; by ]),
    () )

let access t ~from ~target allowed =
  transact t @@ fun _ ->
  if
    Option.is_none from.Package_id.authority
    || Option.is_none target.Package_id.authority
  then refuse (Invalid "expected named authorities");
  ( Some
      (`List
         [
           `String "access";
           `String (name from);
           `String (name target);
           `Bool allowed;
         ]),
    () )

let canonical (s : submission) =
  let unique values =
    List.compare_lengths values (List.sort_uniq compare values) = 0
  in
  if
    not
      (stable s.version
      && List.for_all valid s.requires
      && unique (List.map (fun r -> r.target) s.requires))
  then
    refuse
      (Invalid
         "expected a stable release and one interval per direct dependency");
  let component part =
    match (Lexer.next_token (Lexer.create part "")).kind with
    | UpperIdent word -> word = part
    | _ -> false
  in
  let module_path path =
    Filename.check_suffix path Loader.extension
    &&
    match
      String.split_on_char '/' (Filename.chop_suffix path Loader.extension)
    with
    | "src" :: (_ :: _ as parts) -> List.for_all component parts
    | _ -> false
  in
  let paths = List.map fst s.sources in
  if
    not
      (List.mem Workspace.manifest paths
      && List.exists module_path paths
      && unique (List.map String.lowercase_ascii paths)
      && List.for_all
           (fun (path, text) ->
             String.is_valid_utf_8 text
             && (path = Workspace.manifest || module_path path))
           s.sources)
  then
    refuse
      (Invalid "expected midnite.toml and distinct UTF-8 modules under src/");
  let sources = List.sort compare s.sources in
  let release =
    {
      package = s.owner;
      version = s.version;
      requires = List.sort compare s.requires;
      digest = digest sources;
    }
  in
  (release, sources)

let project r =
  { root = r.package; dependencies = r.requires; test_dependencies = [] }

let bind ((r, _) as input) =
  let directory = "/accepted/" ^ name r.package in
  required (Snapshot.bind ~directory input)

let available t r =
  if r.environment <> t.installed then
    refuse (Environment_unavailable r.environment)

let compile t h release root graph =
  let read id version =
    Option.map
      (fun entry ->
        available t entry.receipt;
        entry.sources)
      (find h id version)
  in
  let snapshot =
    resolution
      (Selection.replay ~policy:(permissions h) ~read (project release) graph)
  in
  let dependencies = List.map bind snapshot in
  let library = t.library in
  let loaded = checked (Snapshot.load ~library ~root ~dependencies) in
  let _, own = root in
  List.iter
    (fun (path, _) ->
      if not (List.exists (fun (f : Loader.file) -> f.path = path) loaded.files)
      then refuse (Invalid ("not reachable from the exports: " ^ path)))
    own;
  checked (Type_checker.check_package ~library loaded)

let recheck t h entry =
  let r = entry.receipt in
  available t r;
  compile t h r.release (bind (r.release, entry.sources)) r.graph

let replay t id version =
  transact t @@ fun h ->
  match find h id version with
  | None -> refuse Not_found
  | Some entry -> (None, (entry.receipt, recheck t h entry))

let lookup h id =
  Some
    (List.filter_map
       (fun e ->
         let r = e.receipt.release in
         if r.package = id then Some r else None)
       h.entries)

type sample = {
  selection : lock;
  checked : (Contract.change list, Diagnostics.t) result;
}

type survey = { through : int; baseline : receipt; samples : sample list }

(* Unlike replay, deliberately vary the pins, but never the release, its
   requirements, the installed environment or the prefix of history. *)
let survey ~budget t id version =
  transact t @@ fun h ->
  let entry =
    match find h id version with
    | None -> refuse Not_found
    | Some entry -> entry
  in
  let baseline = entry.receipt in
  let release = baseline.release in
  let graphs =
    resolution
      (enumerate ~budget ~policy:(permissions h) ~lookup:(lookup h)
         (project release))
  in
  let previous = recheck t h entry in
  if not (List.mem baseline.graph graphs) then damaged ();
  let root = bind (release, entry.sources) in
  let inspect selection =
    let checked =
      if selection = baseline.graph then Ok []
      else
        match compile t h release root selection with
        | current ->
            Ok (get (fun s -> Invalid s) (Contract.changes ~previous ~current))
        | exception Refused (Check diagnostic) -> Error diagnostic
    in
    { selection; checked }
  in
  (None, { through = h.next - 1; baseline; samples = List.map inspect graphs })

let accept ?staged t ~publisher s =
  transact ?staged t @@ fun h ->
  if not (authorized h s.owner publisher) then refuse Unauthorized;
  let release, sources = canonical s in
  match find h s.owner s.version with
  | Some entry when entry.receipt.release = release && entry.sources = sources
    ->
      (None, Already_accepted entry.receipt)
  | Some _ -> refuse Version_taken
  | None ->
      let root = bind (release, sources) in
      let graph =
        resolution
          (select ~policy:(permissions h) ~lookup:(lookup h) (project release))
      in
      let current = compile t h release root graph in
      let upgrade other =
        let previous, current =
          in_order release other.receipt current (recheck t h other)
        in
        let api =
          get (fun s -> Invalid s) (Contract.changes ~previous ~current)
        in
        let report = comparison other.receipt release graph api in
        if
          t.policy = Require_major && report.advice = Major
          && major report.earlier = major report.later
        then refuse (Major_required report);
        report
      in
      let comparisons = List.map upgrade (neighbours h release) in
      let receipt =
        {
          sequence = h.next;
          publisher;
          release;
          graph;
          environment = t.installed;
          comparisons;
        }
      in
      (Some (encode { receipt; sources }), Accepted receipt)
