open Common

let manifest = "midnite.toml"
let under dir path = if dir = "." then path else Filename.concat dir path

type t = {
  id : Package_id.t;
  directory : string;
  exports : (string * Location.t) list;
  imports : (string * selection) list;
  tests : (string * selection) list;
}

and selection = { supplier : t; original : string; selected_at : Location.t }

let directory t = t.directory
let id t = t.id
let name t = Package_id.to_string t.id
let exports t = t.exports
let exposes t name = List.mem_assoc name t.exports

let resolve t ~test spelling =
  List.assoc_opt spelling (if test then t.tests else t.imports)
  |> Option.map (fun s -> (s.supplier, s.original))

let identity package name = Module_id.make ?package:(Option.map id package) name
let fail at fmt = Printf.ksprintf (Diagnostics.fail at) fmt

let table key (v : Manifest.t) =
  match v.value with
  | Table fields -> fields
  | _ -> fail v.at "expected a table for `%s`" key

let keys allowed fields =
  List.iter
    (fun (key, (v : Manifest.t)) ->
      if not (List.mem key allowed) then
        fail v.key "unknown manifest key `%s`" key)
    fields

let required at key fields =
  match List.assoc_opt key fields with
  | Some value -> value
  | None -> fail at "missing `%s` in `%s`" key manifest

let string key (v : Manifest.t) =
  match v.value with
  | Text text -> text
  | _ -> fail v.at "expected a string for `%s`" key

let package_id ?from at name =
  match Package_id.of_string ?from name with
  | Some id -> id
  | None -> fail at "expected `scope/name` or `authority:scope/name`"

let declared_id at name =
  match Package_id.of_string name with
  | Some ({ authority = None; _ } as id) -> id
  | Some _ ->
      fail at
        "a package declares `scope/name`; only the workspace can assign an \
         authority"
  | _ ->
      fail at
        "expected `scope/name`, such as `midnite/check`, for a package name"

let module_name reserved key item =
  let name = string key item in
  let parts = String.split_on_char '.' name in
  let valid part =
    match (Lexer.next_token (Lexer.create part "")).kind with
    | UpperIdent identifier -> identifier = part
    | _ -> false
  in
  if (not (List.for_all valid parts)) || List.mem (List.hd parts) reserved then
    fail item.at "expected a non-standard module name, such as `Geometry.Shape`";
  name

let modules reserved key (v : Manifest.t) =
  match v.value with
  | Array items ->
      List.map
        (fun item -> (module_name reserved key item, item.Manifest.at))
        items
  | _ -> fail v.at "expected an array of module names for `%s`" key

type document = {
  at : Location.t;
  dir : string;
  fields : (string * Manifest.t) list;
}

let parse dir text =
  let parsed = Manifest.parse ~filename:(under dir manifest) text in
  let fields = table manifest parsed in
  keys [ "package"; "workspace"; "dependencies"; "test-dependencies" ] fields;
  { at = parsed.at; dir; fields }

let document ~from read dir =
  let filename = under dir manifest in
  match read filename with
  | Ok text -> parse dir text
  | Error reason -> fail from "could not read `%s`: %s" filename reason

let section doc key =
  match List.assoc_opt key doc.fields with
  | None -> []
  | Some value -> table key value

type package = {
  declared : Package_id.t;
  named_at : Location.t;
  package_fields : (string * Manifest.t) list;
}

let package doc =
  let header = required doc.at "package" doc.fields in
  let fields = table "package" header in
  keys [ "name"; "workspace"; "exposes" ] fields;
  let name = required header.key "name" fields in
  let declared = declared_id name.at (string "name" name) in
  { declared; named_at = name.at; package_fields = fields }

(* Only a local checkout uses this pointer. A member can refer to an
   ancestor's catalogue, not supply a directory for a dependency. *)
let catalogue_directory doc p =
  match List.assoc_opt "workspace" p.package_fields with
  | None -> (doc.dir, p.named_at)
  | Some value ->
      let parent dir step =
        if step <> ".." || Filename.dirname dir = dir then
          fail value.at
            "`package.workspace` must name an ancestor, such as `..`";
        Filename.dirname dir
      in
      let steps = String.split_on_char '/' (string "workspace" value) in
      (List.fold_left parent doc.dir steps, value.at)

let check_directories members =
  let directories = Hashtbl.create 8 in
  let claim (id, path, at) =
    match Hashtbl.find_opt directories path with
    | None -> Hashtbl.add directories path id
    | Some first ->
        fail at "`%s` cannot be the directory of both `%s` and `%s`" path
          (Package_id.to_string first)
          (Package_id.to_string id)
  in
  (* [src/] and [test/] already have an owner. Unlike catalogue paths, a
     snapshot path can also be a capitalised module directory. Don't let
     an importer reach a supplier's files as modules of its own. *)
  let place (_, path, at) =
    let rec check dir =
      let parent = Filename.dirname dir and name = Filename.basename dir in
      let capitalised = name <> "" && name.[0] >= 'A' && name.[0] <= 'Z' in
      if
        (capitalised || name = "src" || name = "test")
        && (parent = "." || Hashtbl.mem directories parent)
      then
        fail at
          "`%s` cannot be a workspace member; `%s/` belongs to the enclosing \
           project"
          path name;
      if capitalised && parent <> dir then check parent
    in
    check path
  in
  List.iter claim members;
  List.iter place members

let catalogue doc =
  let member (name, value) =
    let path = string name value in
    if not (List.for_all Package_id.valid_part (String.split_on_char '/' path))
    then
      fail value.at "a workspace member needs a directory below the workspace";
    (package_id value.key name, path, value.at)
  in
  let members = List.map member (section doc "workspace") in
  check_directories members;
  let members =
    List.map (fun (id, path, _) -> (id, under doc.dir path)) members
  in
  match List.assoc_opt "package" doc.fields with
  | None -> members
  | Some _ ->
      let p = package doc in
      if
        fst (catalogue_directory doc p) <> doc.dir
        || List.mem_assoc p.declared members
      then
        fail p.named_at "the workspace must declare `%s` in just one directory"
          (Package_id.scoped p.declared);
      (p.declared, doc.dir) :: members

let agrees id p = Package_id.scoped id = Package_id.scoped p.declared

type source = {
  owner : Package_id.t;
  declaration : package;
  directory : string;
  production : (Package_id.t * Manifest.t) list;
  for_tests : (Package_id.t * Manifest.t) list;
}

(* Both entry points establish the owner and bind requests before following
   them. Visibility, cycles and import spellings have just one definition. *)
let graph ~at ~reserved ~load_member root =
  let selected = Hashtbl.create 8 in
  let rec visit path from id =
    let label = Package_id.to_string id in
    match Hashtbl.find_opt selected id with
    | Some t -> t
    | None ->
        if List.mem id path then
          fail from "this dependency closes a package cycle through `%s`" label;
        let { declaration = p; directory; production; for_tests; _ } =
          load_member ~from id
        in
        let exports =
          modules reserved "exposes"
            (required p.named_at "exposes" p.package_fields)
        in
        let rec distinct seen = function
          | [] -> ()
          | (first, at) :: rest ->
              if List.mem first seen then
                fail at "`%s` is listed twice in `exposes`" first;
              distinct (first :: seen) rest
        in
        distinct [] exports;
        let add imports (target, spec) =
          let owner = Package_id.to_string target in
          let fields = table owner spec in
          keys [ "modules"; "prefix" ] fields;
          let wanted =
            modules reserved "modules" (required spec.key "modules" fields)
          in
          let prefix =
            match List.assoc_opt "prefix" fields with
            | None -> ""
            | Some value -> module_name reserved "prefix" value ^ "."
          in
          let supplier = visit (id :: path) spec.key target in
          List.fold_left
            (fun imports (original, selected_at) ->
              let spelling = prefix ^ original in
              if not (exposes supplier original) then
                fail selected_at "package `%s` does not expose `%s`" owner
                  original;
              if
                List.exists
                  (fun (_, s) ->
                    s.supplier.id = target && s.original = original)
                  imports
              then
                fail selected_at
                  "`%s` from `%s` is selected twice; select it just once"
                  original owner;
              match List.assoc_opt spelling imports with
              | Some other ->
                  Diagnostics.fail selected_at
                    ~related:
                      [
                        Diagnostics.related other.selected_at
                          "first selection here";
                      ]
                    ~hint:
                      "set `prefix` on one dependency and import its modules \
                       with that prefix"
                    (Printf.sprintf "both `%s` and `%s` supply `%s`"
                       (name other.supplier) owner spelling)
              | None ->
                  (spelling, { supplier; original; selected_at }) :: imports)
            imports wanted
        in
        let imports = List.fold_left add [] production in
        (* An export must be supplied by the package itself. An import with
           the same spelling mustn't stand in for a missing source file. *)
        List.iter
          (fun (spelling, at) ->
            match List.assoc_opt spelling imports with
            | None -> ()
            | Some s ->
                Diagnostics.fail at
                  ~related:[ Diagnostics.related s.selected_at "selected here" ]
                  ~hint:
                    "give the dependency a `prefix` or remove this module from \
                     `exposes`"
                  (Printf.sprintf
                     "`%s` both exposes `%s` and selects it from `%s`" label
                     spelling (name s.supplier)))
          exports;
        let tests = List.fold_left add imports for_tests in
        let t = { id; directory; exports; imports; tests } in
        Hashtbl.add selected id t;
        t
  in
  visit [] at root

let load ~at ~read ~directory ~reserved ~tests =
  let entry = document ~from:at read directory in
  let project = package entry in
  let home, home_at = catalogue_directory entry project in
  let workspace =
    if home = directory then entry else document ~from:home_at read home
  in
  let members = catalogue workspace in
  let root =
    match List.find_opt (fun (_, dir) -> dir = directory) members with
    | Some (id, _) when agrees id project -> id
    | _ ->
        fail project.named_at "`%s` is not a member at this path in `%s`"
          (Package_id.scoped project.declared)
          workspace.at.filename
  in
  let load_member ~from id =
    let label = Package_id.to_string id in
    let doc =
      match List.assoc_opt id members with
      | None ->
          fail from "`%s` is not in the local workspace `%s`" label
            workspace.at.filename
      | Some dir when dir = directory -> entry
      | Some dir when dir = home -> workspace
      | Some dir -> document ~from read dir
    in
    let p = if id = root then project else package doc in
    let catalogue, home_at = catalogue_directory doc p in
    if (not (agrees id p)) || catalogue <> home then
      fail
        (if not (agrees id p) then p.named_at else home_at)
        "expected package `%s` in workspace `%s`" label workspace.at.filename;
    (match List.assoc_opt "workspace" doc.fields with
    | Some field when doc.dir <> home ->
        fail field.key "only the workspace root can declare local package paths"
    | _ -> ());
    let bind (owner, (spec : Manifest.t)) =
      let target = package_id ~from:id spec.key owner in
      (* A member of a named source cannot opt into another source, even
         if that package was already loaded by the application. *)
      if Option.is_some id.authority && target.authority <> id.authority then
        fail spec.key "`%s` cannot select `%s` from another authority" label
          owner;
      (target, spec)
    in
    let production = List.map bind (section doc "dependencies") in
    let for_tests =
      if tests && id = root then List.map bind (section doc "test-dependencies")
      else []
    in
    { owner = id; declaration = p; directory = doc.dir; production; for_tests }
  in
  graph ~at:entry.at ~reserved ~load_member root

(* Bind the actual bytes, not a path to reopen later. For a preselected
   graph only the caller supplies paths and permitted edges. The original
   checkout's catalogue and its location play no part in this decision. *)
let bind ?test_dependencies ~owner ~directory ~requires text =
  let doc = parse directory text in
  let p = package doc in
  let label = Package_id.to_string owner in
  let require_authority at (id : Package_id.t) =
    if Option.is_none id.authority then
      fail at "a selected source needs an authority for `%s`"
        (Package_id.scoped id)
  in
  require_authority p.named_at owner;
  if not (agrees owner p) then fail p.named_at "expected package `%s`" label;
  let check key allowed =
    let edge (spelling, (spec : Manifest.t)) =
      let matches target =
        Package_id.to_string target = spelling
        || Package_id.scoped target = spelling
      in
      match List.filter matches allowed with
      | [ target ] ->
          require_authority spec.key target;
          (target, spec)
      | [] ->
          fail spec.key "`%s` in `[%s]` is not permitted for `%s`" spelling key
            label
      | _ -> fail spec.key "name the authority for `%s` in `%s`" spelling label
    in
    let edges = List.map edge (section doc key) in
    if List.sort compare (List.map fst edges) <> List.sort compare allowed then
      fail p.named_at "`[%s]` of `%s` does not match the supplied requirements"
        key label;
    edges
  in
  let production = check "dependencies" requires in
  (* Check the mutable root's test requirements before selection, without
     granting test imports or requiring the test kit for production. *)
  Option.iter
    (fun tests -> ignore (check "test-dependencies" tests))
    test_dependencies;
  { owner; declaration = p; directory; production; for_tests = [] }

let selected ~reserved ~root ~dependencies =
  let sources = Hashtbl.create 8 in
  let add source =
    let { owner; declaration; directory; _ } = source in
    if Hashtbl.mem sources owner then
      fail declaration.named_at "more than one source for `%s`"
        (Package_id.to_string owner);
    Hashtbl.add sources owner source;
    (owner, directory, declaration.named_at)
  in
  check_directories (List.map add (root :: dependencies));
  let load_member ~from id =
    match Hashtbl.find_opt sources id with
    | Some source -> source
    | None -> fail from "no selected source for `%s`" (Package_id.to_string id)
  in
  graph ~at:root.declaration.named_at ~reserved ~load_member root.owner
