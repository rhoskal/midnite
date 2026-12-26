open Scope

type version = int * int * int
type requirement = { target : id; since : version; before : version }

type project = {
  root : id;
  dependencies : requirement list;
  test_dependencies : requirement list;
}

type files = (string * string) list

let digest files =
  let module Hash = Digest.BLAKE256 in
  (* Each entry contributes two fixed-width digests. Moving a byte across the
     boundary between a filename and its contents must change the input. *)
  let entry (name, bytes) = Hash.string name ^ Hash.string bytes in
  List.sort compare files |> List.map entry |> String.concat "" |> Hash.string
  |> Hash.to_hex

type release = {
  package : id;
  version : version;
  requires : requirement list;
  digest : string;
}

type policy = { allow : from:id -> id -> bool; approved : release -> bool }
type lock = { project : project; releases : release list }
type request = { via : (id * version) list; need : requirement }

type error =
  | Denied of { from : id; dependency : id }
  | Unavailable of id
  | Invalid_metadata of id
  | Unapproved of id * version
  | Conflict of { root : id; target : id; requests : request list }
  | Cycle of id
  | Budget_exhausted
  | Stale_project
  | Missing_pin of id
  | Extra_pin of id
  | Duplicate_pin of id
  | Cache_miss of id * version
  | Changed_contents of id * version

let name = Common.Package_id.to_string
let number (a, b, c) = Printf.sprintf "%d.%d.%d" a b c
let pin (id, version) = name id ^ "@" ^ number version

let explain = function
  | Conflict { root; target; requests } ->
      let path { via; need } =
        Printf.sprintf "  %s requires >=%s and <%s"
          (String.concat " -> " (name root :: List.map pin via))
          (number need.since) (number need.before)
      in
      Printf.sprintf "cannot share one release of %s in this selection:\n%s"
        (name target)
        (String.concat "\n" (List.map path requests))
  | Denied { from; dependency } ->
      name from ^ " cannot use " ^ name dependency ^ " under the current policy"
  | Unavailable id -> "no catalogue available for " ^ name id
  | Invalid_metadata id -> "invalid release metadata for " ^ name id
  | Unapproved (id, v) -> "unapproved release: " ^ pin (id, v)
  | Cycle id -> "dependency cycle through " ^ name id
  | Budget_exhausted -> "stopped before checking every dependency choice"
  | Stale_project -> "the lock does not match this project's requirements"
  | Missing_pin id -> "no locked release of " ^ name id
  | Extra_pin id -> "unreachable locked release of " ^ name id
  | Duplicate_pin id -> "more than one locked release of " ^ name id
  | Cache_miss (id, v) -> "missing offline input: " ^ pin (id, v)
  | Changed_contents (id, v) -> "wrong contents for " ^ pin (id, v)

let ( let* ) = Result.bind
let stable (major, minor, patch) = major > 0 && minor >= 0 && patch >= 0

let valid { target; since; before } =
  Option.is_some target.authority
  && stable since && stable before && since < before

let inputs project =
  {
    project with
    dependencies = List.sort compare project.dependencies;
    test_dependencies = List.sort compare project.test_dependencies;
  }

let find selected id = List.find_opt (fun r -> r.package = id) selected

(* A breadth-first choice can close a cycle through a path other than the
   first one that requested a package. Check the selected edges, not [via]. *)
let reachable selected roots =
  let seen = Hashtbl.create 8 in
  let rec visit { target; _ } =
    if not (Hashtbl.mem seen target) then begin
      Hashtbl.add seen target ();
      match find selected target with
      | None -> ()
      | Some r -> List.iter visit r.requires
    end
  in
  List.iter visit roots;
  Hashtbl.mem seen

let accepts { since; before; _ } v = since <= v && v < before
let requests_for id = List.filter (fun r -> r.need.target = id)

type search = First | All of { mutable remaining : int }

let step = function
  | First -> Ok ()
  | All budget when budget.remaining <= 0 -> Error Budget_exhausted
  | All budget ->
      budget.remaining <- budget.remaining - 1;
      Ok ()

let solve search ~policy ~choices project =
  let root = project.root in
  let conflict target requests = Error (Conflict { root; target; requests }) in
  let add selected ~from ~via acc need =
    let* requests = acc in
    let target = need.target in
    if not (policy.allow ~from target) then
      Error (Denied { from; dependency = target })
    else if not (valid need) then Error (Invalid_metadata from)
    else if target = root || reachable selected [ need ] from then
      Error (Cycle target)
    else
      let request = { via; need } in
      let earlier = requests_for target requests in
      (* A pair of disjoint intervals already proves a conflict. Don't probe
         another package or blame a third interval that would allow either. *)
      let disjoint other =
        other.need.before <= need.since || need.before <= other.need.since
      in
      match List.find_opt disjoint earlier with
      | Some other -> conflict target [ other; request ]
      | None -> (
          match find selected target with
          | Some r when not (accepts need r.version) ->
              conflict target (earlier @ [ request ])
          | _ -> Ok (requests @ [ request ]))
  in
  (* Only catalogue reads survive a failed branch. The selected releases and
     their requests, including provenance for diagnostics, belong to it. *)
  let rec extend selected previous ~from ~via needs =
    let* requests =
      List.fold_left (add selected ~from ~via) (Ok previous) needs
    in
    let pending r = Option.is_none (find selected r.need.target) in
    match List.find_opt pending requests with
    | None ->
        let releases =
          List.sort (fun a b -> compare a.package b.package) selected
        in
        Ok [ { project; releases } ]
    | Some { need; via } ->
        let target = need.target in
        let reasons = requests_for target requests in
        let* candidates = choices target in
        (* For a range check, continue after a solution. A later conflict
           doesn't erase it, but a policy or inventory failure is still fatal. *)
        let rec try_next found failure = function
          | [] -> if found = [] then failure else Ok (List.rev found)
          | r :: rest
            when not (List.for_all (fun q -> accepts q.need r.version) reasons)
            ->
              try_next found failure rest
          | r :: _ when not (policy.approved r) ->
              Error (Unapproved (target, r.version))
          | r :: rest -> (
              let* () = step search in
              let via = via @ [ (target, r.version) ] in
              match
                extend (r :: selected) requests ~from:target ~via
                  (List.sort compare r.requires)
              with
              | Error (Conflict _ | Cycle _) as next -> try_next found next rest
              | Ok more when search <> First ->
                  try_next (List.rev_append more found) failure rest
              | result -> result)
        in
        try_next [] (conflict target reasons) candidates
  in
  if Option.is_none root.authority then Error (Invalid_metadata root)
  else
    let needs = project.dependencies @ project.test_dependencies in
    extend [] [] ~from:root ~via:[] needs

let first ~policy ~choices project =
  let* plans = solve First ~policy ~choices project in
  match plans with [ lock ] -> Ok lock | _ -> assert false

let catalogue lookup =
  let cache = Hashtbl.create 8 in
  fun id ->
    match Hashtbl.find_opt cache id with
    | Some releases -> Ok releases
    | None -> (
        match lookup id with
        | None -> Error (Unavailable id)
        | Some releases ->
            let releases =
              List.sort (fun a b -> compare b.version a.version) releases
            in
            let rec valid_entries previous = function
              | [] -> true
              | r :: rest ->
                  r.package = id && stable r.version
                  && previous <> Some r.version
                  && valid_entries (Some r.version) rest
            in
            if not (valid_entries None releases) then
              Error (Invalid_metadata id)
            else begin
              Hashtbl.add cache id releases;
              Ok releases
            end)

let select ~policy ~lookup project =
  first ~policy ~choices:(catalogue lookup) (inputs project)

let enumerate ~budget ~policy ~lookup project =
  solve
    (All { remaining = budget })
    ~policy ~choices:(catalogue lookup) (inputs project)

let replay ?(tests = false) ~policy ~read project lock =
  let project = inputs project in
  if project <> lock.project then Error Stale_project
  else
    let choices id =
      match List.filter (fun r -> r.package = id) lock.releases with
      | [] -> Error (Missing_pin id)
      | [ r ] when stable r.version -> Ok [ r ]
      | [ _ ] -> Error (Invalid_metadata id)
      | _ -> Error (Duplicate_pin id)
    in
    let* plan = first ~policy ~choices project in
    match
      List.find_opt (fun r -> find plan.releases r.package = None) lock.releases
    with
    | Some r -> Error (Extra_pin r.package)
    | None ->
        let rec verify acc = function
          | [] -> Ok (List.rev acc)
          | r :: rest -> (
              match read r.package r.version with
              | None -> Error (Cache_miss (r.package, r.version))
              | Some files when digest files <> r.digest ->
                  Error (Changed_contents (r.package, r.version))
              | Some files -> verify ((r, files) :: acc) rest)
        in
        (* Select and validate once for both uses. Only the file inventory
           changes: a production build needn't have the test kit cached. *)
        let releases =
          if tests || project.test_dependencies = [] then plan.releases
          else
            let used = reachable plan.releases project.dependencies in
            List.filter (fun r -> used r.package) plan.releases
        in
        verify [] releases
