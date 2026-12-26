open Common

let manifest = "midnite.toml"
let under dir path = if dir = "." then path else Filename.concat dir path

type t = {
  name : string;
  directory : string;
  root : bool;
  exports : (string * Location.t) list;
  imports : (string * selection) list;
  tests : (string * selection) list;
}

and selection = { supplier : t; original : string; selected_at : Location.t }

let directory t = t.directory
let name t = t.name
let exports t = t.exports
let exposes t name = List.mem_assoc name t.exports

let resolve t ~test spelling =
  List.assoc_opt spelling (if test then t.tests else t.imports)
  |> Option.map (fun s -> (s.supplier, s.original))

(* Neither separator can appear in a Midnite module name. This keeps indirect
   types distinct even if neither defining module is imported in the client. *)
let identity package name =
  match package with
  | Some { root = false; name = owner; _ } -> owner ^ ":" ^ name
  | _ -> name

let dependency key = String.contains key ':'

let supplier key =
  match String.index_opt key ':' with
  | None -> None
  | Some i ->
      let owner = String.sub key 0 i in
      let module_name = String.sub key (i + 1) (String.length key - i - 1) in
      Some (owner, module_name)

let components key =
  match supplier key with
  | None -> String.split_on_char '.' key
  | Some (owner, module_name) ->
      ("packages" :: String.split_on_char '/' owner)
      @ String.split_on_char '.' module_name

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

let slug s =
  s <> ""
  && s.[0] >= 'a'
  && s.[0] <= 'z'
  && String.for_all
       (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false)
       s

let scoped at name =
  match String.split_on_char '/' name with
  | [ scope; package ] when slug scope && slug package -> name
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

let document ~from read dir =
  let filename = under dir manifest in
  let text =
    match read filename with
    | Ok text -> text
    | Error reason -> fail from "could not read `%s`: %s" filename reason
  in
  let parsed = Manifest.parse ~filename text in
  let fields = table manifest parsed in
  keys [ "package"; "workspace"; "dependencies"; "test-dependencies" ] fields;
  { at = parsed.at; dir; fields }

let section doc key =
  match List.assoc_opt key doc.fields with
  | None -> []
  | Some value -> table key value

type package = {
  declared : string;
  named_at : Location.t;
  home : string;
  home_at : Location.t;
  package_fields : (string * Manifest.t) list;
}

let package doc =
  let header = required doc.at "package" doc.fields in
  let fields = table "package" header in
  keys [ "name"; "workspace"; "exposes" ] fields;
  let name = required header.key "name" fields in
  let declared = scoped name.at (string "name" name) in
  (* A member can refer to an ancestor's catalogue, not supply a directory
     for a dependency. The catalogue must name the member at this exact path. *)
  let home, home_at =
    match List.assoc_opt "workspace" fields with
    | None -> (doc.dir, name.at)
    | Some value ->
        let parent dir step =
          if step <> ".." || Filename.dirname dir = dir then
            fail value.at
              "`package.workspace` must name an ancestor, such as `..`";
          Filename.dirname dir
        in
        let steps = String.split_on_char '/' (string "workspace" value) in
        (List.fold_left parent doc.dir steps, value.at)
  in
  { declared; named_at = name.at; home; home_at; package_fields = fields }

let catalogue doc =
  let member (name, value) =
    let path = string name value in
    if not (List.for_all slug (String.split_on_char '/' path)) then
      fail value.at "a workspace member needs a directory below the workspace";
    (scoped value.key name, under doc.dir path)
  in
  let members = List.map member (section doc "workspace") in
  match List.assoc_opt "package" doc.fields with
  | None -> members
  | Some _ ->
      let p = package doc in
      if p.home <> doc.dir || List.mem_assoc p.declared members then
        fail p.named_at "the workspace must declare `%s` in just one directory"
          p.declared;
      (p.declared, doc.dir) :: members

let load ~at ~read ~directory ~reserved ~tests =
  let entry = document ~from:at read directory in
  let project = package entry in
  let root = project.declared and home = project.home in
  let workspace =
    if home = directory then entry else document ~from:project.home_at read home
  in
  let members = catalogue workspace in
  if List.assoc_opt root members <> Some directory then
    fail project.named_at "`%s` is not a member at this path in `%s`" root
      workspace.at.filename;
  let selected = Hashtbl.create 8 in
  let rec visit path from name =
    match Hashtbl.find_opt selected name with
    | Some t -> t
    | None ->
        if List.mem name path then
          fail from "this dependency closes a package cycle through `%s`" name;
        let doc =
          match List.assoc_opt name members with
          | None ->
              fail from "`%s` is not in the local workspace `%s`" name
                workspace.at.filename
          | Some dir when dir = directory -> entry
          | Some dir when dir = home -> workspace
          | Some dir -> document ~from read dir
        in
        let p = if name = root then project else package doc in
        if p.declared <> name || p.home <> home then
          fail
            (if p.declared <> name then p.named_at else p.home_at)
            "expected package `%s` in workspace `%s`" name workspace.at.filename;
        (match List.assoc_opt "workspace" doc.fields with
        | Some field when doc.dir <> home ->
            fail field.key
              "only the workspace root can declare local package paths"
        | _ -> ());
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
        let add imports (owner, spec) =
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
          let supplier =
            visit (name :: path) spec.key (scoped spec.key owner)
          in
          List.fold_left
            (fun imports (original, selected_at) ->
              let spelling = prefix ^ original in
              if not (exposes supplier original) then
                fail selected_at "package `%s` does not expose `%s`" owner
                  original;
              if
                List.exists
                  (fun (_, s) ->
                    s.supplier.name = owner && s.original = original)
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
                       other.supplier.name owner spelling)
              | None ->
                  (spelling, { supplier; original; selected_at }) :: imports)
            imports wanted
        in
        let imports = List.fold_left add [] (section doc "dependencies") in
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
                     "`%s` both exposes `%s` and selects it from `%s`" name
                     spelling s.supplier.name))
          exports;
        let is_root = name = root in
        let tests =
          if tests && is_root then
            List.fold_left add imports (section doc "test-dependencies")
          else imports
        in
        let t =
          { name; directory = doc.dir; root = is_root; exports; imports; tests }
        in
        Hashtbl.add selected name t;
        t
  in
  visit [] entry.at root
