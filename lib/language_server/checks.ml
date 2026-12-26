open Lsp.Types
open Editor

(* All the files of the standard library share one compiler invocation, even
   when several of them are open. Applications always use the embedded copy. *)
module Entry = struct
  type t = File of string | Library of Analysis.library_sources

  let compare = Stdlib.compare
end

module Entries = Map.Make (Entry)
module Paths = Set.Make (String)

type contribution = {
  reads : string list;
  listings : string list;
  findings : Diagnostics.findings;
  occurrences : Analysis.occurrence list;
  targets : (Common.Location.t, Location.t) Hashtbl.t;
}

(* Only the active and most recent pending job can own input text. Capture it
   on the protocol domain: Lsp.Text_document.text mutates its zipper cache. *)
type job = {
  generation : int;
  documents : Documents.t;
  unsaved : (string * string) list;
  entries : Entry.t list;
}

type plan = Idle | Debounce of job | Ready of job

type t = {
  sources : Analysis.library_sources option;
  generation : int;
  plan : plan;
  (* Missing entries need checking. Keep the old publications until every
     replacement is ready, even across several superseded jobs. *)
  valid : contribution Entries.t;
  published : Diagnostics.t;
}

let create ?sources () =
  {
    sources;
    generation = 0;
    plan = Idle;
    valid = Entries.empty;
    published = Diagnostics.empty;
  }

let next t = t.plan
let current t (job : job) = t.generation = job.generation && t.plan <> Idle

let entry t path =
  match t.sources with
  | Some sources when Analysis.in_library sources path ->
      Some (Entry.Library sources)
  | _ when Filename.check_suffix path Frontend.Loader.extension ->
      Some (Entry.File path)
  | _ -> None

(* Manifests affect the resolution of open files, but are not Midnite entries. *)
let input t path =
  Filename.basename path = Frontend.Workspace.manifest
  || Option.is_some (entry t path)

let may_fix t ~path ~range =
  match entry t path with
  | None -> false
  | Some key -> (
      match Entries.find_opt key t.valid with
      | None -> true
      | Some c -> Diagnostics.has_warning c.findings ~path ~range)

type resolution = {
  occurrence : Analysis.occurrence;
  target : Location.t option;
}

let resolve t ~path ~offset =
  match entry t path with
  | None -> `Resolved None
  | Some key -> (
      match Entries.find_opt key t.valid with
      | Some c ->
          let resolve (occurrence : Analysis.occurrence) =
            {
              occurrence;
              target = Hashtbl.find_opt c.targets occurrence.definition;
            }
          in
          `Resolved
            (Option.map resolve (Analysis.resolve c.occurrences ~path ~offset))
      | None -> (
          match t.plan with
          | (Ready job | Debounce job) when List.mem key job.entries -> `Pending
          | _ -> `Resolved None))

(* Adding a new Geometry/Solid/Cube.nite can resolve a lookup that stopped
   at Geometry, without the loader ever having tried to read Cube.nite. *)
let rec parents directories path =
  let parent = Filename.dirname path in
  if parent = path || Paths.mem parent directories then directories
  else parents (Paths.add parent directories) parent

let unaffected_by paths directories valid =
  let unaffected entry contribution =
    match entry with
    | Entry.Library sources ->
        (* The inputs are known even if a missing module stopped the check
           before it reached the file being edited. *)
        not (Paths.exists (Analysis.in_library sources) paths)
    | File _ ->
        not
          (List.exists (fun path -> Paths.mem path paths) contribution.reads
          || List.exists
               (fun dir -> Paths.mem dir directories)
               contribution.listings)
  in
  Entries.filter unaffected valid

let schedule ~documents ~typing valid t =
  let unsaved =
    Documents.unsaved documents |> List.filter (fun (path, _) -> input t path)
  in
  let entries =
    List.filter_map (fun (path, _) -> entry t path) unsaved
    |> List.filter (fun key -> not (Entries.mem key valid))
    |> List.sort_uniq Entry.compare
  in
  let generation = t.generation + 1 in
  let job = { generation; documents; unsaved; entries } in
  let plan = if typing then Debounce job else Ready job in
  { t with generation; plan; valid }

let document ~documents (event, (document : Documents.document)) t =
  match document.path with
  | Some path when input t path ->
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
      when input t path && Option.is_none (Documents.find documents uri) ->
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
  contributions : (Entry.t * contribution) list;
}

let run ~library ~files ~client ~cancelled (job : job) =
  let rec loop contributions entries =
    if cancelled () then None
    else
      match entries with
      | [] -> Some { started = job.generation; contributions }
      | entry :: rest ->
          let snapshot =
            match entry with
            | Entry.File path ->
                Analysis.check ~library ~files ~unsaved:job.unsaved ~entry:path
            | Library sources ->
                Analysis.check_library ~sources ~files ~unsaved:job.unsaved
          in
          if cancelled () then None
          else
            (* A target can be in an unopened file. Convert each definition
               once, in source order, before dropping the captured inputs. *)
            let occurrences = Analysis.occurrences snapshot in
            let locate = Documents.location ~source:snapshot.source in
            let targets = Hashtbl.create 64 in
            List.map (fun (o : Analysis.occurrence) -> o.definition) occurrences
            |> List.sort_uniq compare
            |> List.iter (fun at ->
                Option.iter (Hashtbl.add targets at) (locate at));
            let contribution =
              {
                reads = snapshot.reads;
                listings = snapshot.listings;
                findings = Diagnostics.findings ~client snapshot;
                occurrences;
                targets;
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
          (fun m (entry, c) -> Entries.add entry c m)
          t.valid result.contributions
      in
      let findings = Entries.fold (fun _ c acc -> c.findings :: acc) valid [] in
      let published, messages =
        Diagnostics.publish ~client ~documents:job.documents findings
          t.published
      in
      ({ t with valid; published; plan = Idle }, messages)
