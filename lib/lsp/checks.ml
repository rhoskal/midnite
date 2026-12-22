open Lsp.Types
module Entries = Map.Make (String)
module Paths = Set.Make (String)

type contribution = {
  reads : string list;
  listings : string list;
  findings : Diagnostics.findings;
}

(* Only the active and most recent pending job can own input text. Capture it
   on the protocol domain: Lsp.Text_document.text mutates its zipper cache. *)
type job = {
  generation : int;
  documents : Documents.t;
  unsaved : (string * string) list;
  entries : string list;
}

type plan = Idle | Debounce of job | Ready of job

type t = {
  generation : int;
  plan : plan;
  (* Missing entries need checking. Keep the old publications until every
     replacement is ready, even across several superseded jobs. *)
  valid : contribution Entries.t;
  published : Diagnostics.t;
}

let empty =
  {
    generation = 0;
    plan = Idle;
    valid = Entries.empty;
    published = Diagnostics.empty;
  }

let next t = t.plan
let current t (job : job) = t.generation = job.generation && t.plan <> Idle
let midnite path = Filename.check_suffix path Frontend.Loader.extension

(* Adding a new Geometry/Solid/Cube.nite can resolve a lookup that stopped
   at Geometry, without the loader ever having tried to read Cube.nite. *)
let rec parents directories path =
  let parent = Filename.dirname path in
  if parent = path || Paths.mem parent directories then directories
  else parents (Paths.add parent directories) parent

let unaffected_by paths directories valid =
  let unaffected _ contribution =
    not
      (List.exists (fun path -> Paths.mem path paths) contribution.reads
      || List.exists
           (fun dir -> Paths.mem dir directories)
           contribution.listings)
  in
  Entries.filter unaffected valid

let schedule ~documents ~typing valid t =
  let unsaved =
    Documents.unsaved documents |> List.filter (fun (path, _) -> midnite path)
  in
  let entries =
    List.filter_map
      (fun (path, _) -> if Entries.mem path valid then None else Some path)
      unsaved
  in
  let generation = t.generation + 1 in
  let job = { generation; documents; unsaved; entries } in
  let plan = if typing then Debounce job else Ready job in
  { t with generation; plan; valid }

let document ~documents (event, (document : Documents.document)) t =
  match document.path with
  | Some path when midnite path ->
      let directories =
        match event with
        | Documents.Opened | Closed -> parents Paths.empty path
        | Changed | Saved -> Paths.empty
      in
      let valid = unaffected_by (Paths.singleton path) directories t.valid in
      schedule ~documents ~typing:(event = Changed) valid t
  | _ -> t

let watched ~documents changes t =
  let add (paths, directories) ({ uri; type_ } : FileEvent.t) =
    match Documents.local_path uri with
    | Some path
      when midnite path && Option.is_none (Documents.find documents uri) ->
        let directories =
          match type_ with
          | Created | Deleted -> parents directories path
          | Changed -> directories
        in
        (Paths.add path paths, directories)
    | _ -> (paths, directories)
  in
  let paths, directories =
    List.fold_left add (Paths.empty, Paths.empty) changes
  in
  if Paths.is_empty paths then t
  else
    let valid = unaffected_by paths directories t.valid in
    (* Map.filter preserves identity if nothing was removed. A pending job
       can still be discovering new dependencies for which we have no reads. *)
    match t.plan with
    | Idle when valid == t.valid -> t
    | Debounce _ -> schedule ~documents ~typing:true valid t
    | Idle | Ready _ -> schedule ~documents ~typing:false valid t

type completion = {
  started : int;
  contributions : (string * contribution) list;
}

let run ~library ~files ~client ~cancelled (job : job) =
  let rec loop contributions entries =
    if cancelled () then None
    else
      match entries with
      | [] -> Some { started = job.generation; contributions }
      | entry :: rest ->
          let snapshot =
            Analysis.check ~library ~files ~unsaved:job.unsaved ~entry
          in
          if cancelled () then None
          else
            let contribution =
              {
                reads = snapshot.reads;
                listings = snapshot.listings;
                findings = Diagnostics.findings ~client snapshot;
              }
            in
            loop ((entry, contribution) :: contributions) rest
  in
  loop [] job.entries

let finish ~client t result =
  match t.plan with
  | Idle -> (t, [])
  | _ when t.generation <> result.started -> (t, [])
  | Ready job | Debounce job ->
      let valid =
        List.fold_left
          (fun m (path, c) -> Entries.add path c m)
          t.valid result.contributions
      in
      let findings = Entries.fold (fun _ c acc -> c.findings :: acc) valid [] in
      let published, messages =
        Diagnostics.publish ~client ~documents:job.documents findings
          t.published
      in
      ({ t with valid; published; plan = Idle }, messages)
