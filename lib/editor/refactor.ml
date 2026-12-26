open Common
open Frontend
open Semantics

type checked = {
  files : Type_checker.checked list;
  physical : Location.t -> Location.t;
  examples : (Type_checker.checked list, string) result;
}

type t = {
  path : string;
  source : string -> string option;
  project : string -> string list * string option;
  load : changes:(string * string) list -> string -> (checked, string) result;
  input : checked;
  bindings : Bindings.t Lazy.t;
}

type edit = { at : Location.t; text : string }
type fix = { finding : Lint.finding; title : string; edits : edit list }

let source t = t.source

let bindings { files; physical; examples } =
  Bindings.collect ~physical (files @ Result.value ~default:[] examples)

let inspect ~path ~source ~project ~load run =
  match load ~changes:[] path with
  | Error _ -> None
  | Ok input ->
      run
        { path; source; project; load; input; bindings = lazy (bindings input) }

let selected t offset =
  Bindings.find (Lazy.force t.bindings) ~path:t.path ~offset

let declaration t (s : Bindings.site) =
  Bindings.declaration (Lazy.force t.bindings) s.definition

let source_root path name =
  List.fold_left (fun d _ -> Filename.dirname d) path (Loader.parts name)

module Paths = Set.Make (String)

(* A program's imports alone can't establish that a public name has no other
   uses. Follow the reverse edges of actual import lists, including test
   clients. The prelude only selects entries to check; it never proves a use. *)
let clients t directory name =
  let paths, problem = t.project directory in
  let problem = ref problem and imports = Hashtbl.create 16 in
  let index path =
    let unreadable () =
      problem := Some (Printf.sprintf "Can't check the imports of `%s`." path)
    in
    match t.source path with
    | None -> unreadable ()
    | Some text -> (
        match Parser.parse_prelude ~filename:path text with
        | Error _ -> unreadable ()
        | Ok (header, dependencies) ->
            List.iter
              (fun (i : Ast.import) ->
                Hashtbl.add imports i.module_name.node (path, header))
              dependencies)
  in
  let rec visit paths name =
    List.fold_left
      (fun paths (path, header) ->
        if Paths.mem path paths then paths
        else
          let paths = Paths.add path paths in
          match header with
          | None -> paths
          | Some (h : Ast.header) -> visit paths h.module_name.node)
      paths
      (Hashtbl.find_all imports name)
  in
  List.iter index paths;
  (Paths.elements (Paths.remove t.path (visit Paths.empty name)), !problem)

let dependents t (site : Bindings.site) =
  match declaration t site with
  | Some { clients = None; _ } -> ([], None)
  | Some { clients = Some id; _ } ->
      clients t (source_root site.definition.filename id.name) id.name
  | None ->
      (* Embedded names such as Comparable may be in scope without any
         explicit import. There is no source declaration to edit. *)
      let entry = List.hd (List.rev t.input.files) in
      let directory =
        match entry.name with
        | None -> Filename.dirname t.path
        | Some id -> source_root t.path id.name
      in
      let paths, problem = t.project directory in
      (List.filter (( <> ) t.path) paths, problem)

(* References can still show known uses in checked files if some clients are
   missing or broken. A rename must instead report that gap and stop. *)
let search t (site : Bindings.site) =
  let paths, problem = dependents t site in
  let problem = ref problem in
  let error path why =
    if !problem = None then
      problem := Some (Printf.sprintf "Can't check `%s`: %s" path why)
  in
  let entry path =
    match t.load ~changes:[] path with
    | Error message ->
        error path message;
        None
    | Ok input ->
        Result.iter_error (error path) input.examples;
        Some (path, bindings input)
  in
  Result.iter_error (error t.path) t.input.examples;
  let entries =
    (t.path, Lazy.force t.bindings) :: List.filter_map entry paths
  in
  let sites =
    List.concat_map (fun (_, b) -> Bindings.mentions b site.definition) entries
    |> List.sort_uniq compare
  in
  let complete =
    match !problem with Some reason -> Error reason | None -> Ok entries
  in
  (sites, complete)

let references t ~offset ~include_declaration =
  Option.map
    (fun (site : Bindings.site) ->
      let sites, _ = search t site in
      List.filter_map
        (fun (s : Bindings.site) ->
          if include_declaration || s.at <> site.definition then Some s.at
          else None)
        sites)
    (selected t offset)

let editable t site =
  match declaration t site with
  | Some { permission = Editable; _ } -> Ok ()
  | Some { permission = Package_api; _ } ->
      Error
        "This name is part of the package API. Rename it and its callers \
         together; the editor cannot check callers in other packages."
  | _ -> Error "This declaration can't be renamed."

let prepare t ~offset =
  Option.bind (selected t offset) (fun site ->
      if Result.is_ok (editable t site) then Some site.at else None)

let valid original name =
  let token s = (Lexer.next_token (Lexer.create s "")).kind in
  match (token original, token name) with
  | LowerIdent _, LowerIdent s | UpperIdent _, UpperIdent s -> s = name
  | _ -> false

let ( let* ) = Result.bind

(* Editing a label must not rename the local at a shorthand, nor vice versa. *)
let replace definition name (s : Bindings.site) =
  let text =
    match s.shorthand with
    | None -> name
    | Some label when label = s.definition -> name
    | Some label when label = definition -> name ^ " = " ^ s.name
    | Some _ -> s.name ^ " = " ^ name
  in
  { at = s.at; text }

let changes t original edits =
  let rec files changed = function
    | [] -> Ok changed
    | first :: _ as rest ->
        let path = first.at.filename in
        let here, later =
          List.partition (fun edit -> edit.at.filename = path) rest
        in
        let* source =
          Option.to_result ~none:("Can't read `" ^ path ^ "`.") (t.source path)
        in
        let buffer = Buffer.create (String.length source) in
        let rec apply offset = function
          | [] ->
              Buffer.add_substring buffer source offset
                (String.length source - offset);
              files ((path, Buffer.contents buffer) :: changed) later
          | { at; text } :: edits ->
              let { Location.start; stop } = at.span in
              if
                start < offset
                || stop > String.length source
                || stop - start <> String.length original
                || String.sub source start (stop - start) <> original
              then
                Error ("Can't verify the name at " ^ Location.to_string at ^ ".")
              else begin
                Buffer.add_substring buffer source offset (start - offset);
                Buffer.add_string buffer text;
                apply stop edits
              end
        in
        apply 0 here
  in
  files [] edits

let rename_site t (site : Bindings.site) name =
  let* () = editable t site in
  if name = Ast.unused then Error "`_` ignores a value; it doesn't bind a name."
  else if name = "main" then
    Error "Choose another name; `main` is the program entry."
  else if not (valid site.name name) then
    Error
      (Printf.sprintf
         "Choose a Midnite name like `%s`, with the same initial case."
         site.name)
  else if name = site.name then Ok []
  else
    let sites, complete = search t site in
    let* entries = complete in
    let edits = List.map (replace site.definition name) sites in
    let* changes = changes t site.name edits in
    let rec check = function
      | [] -> Ok edits
      | (path, before) :: rest ->
          let* after =
            Result.map_error
              (fun why ->
                Printf.sprintf "Can't rename to `%s` in `%s`: %s" name path why)
              (t.load ~changes path)
          in
          let* _ = after.examples in
          if
            Bindings.preserved before (bindings after)
              ~definition:site.definition ~name
          then check rest
          else
            Error
              (Printf.sprintf
                 "Renaming to `%s` would change a binding or a predicate's \
                  result type in `%s`."
                 name path)
    in
    check entries

let rename t ~offset ~name =
  Option.map (fun site -> rename_site t site name) (selected t offset)

let intersects (selection : Location.span) (name : Location.span) =
  if selection.start = selection.stop then
    name.start <= selection.start && selection.start <= name.stop
  else name.start < selection.stop && selection.start < name.stop

let fixes t selection =
  let fix ({ rule; diagnostic } : Lint.finding) =
    let ( let* ) = Option.bind in
    let at = t.input.physical diagnostic.location in
    if at.filename <> t.path || not (intersects selection at.span) then None
    else
      let* site = selected t at.span.start in
      if site.definition <> at || site.at <> at then None
      else
        let finding =
          Lint.{ rule; diagnostic = { diagnostic with location = at } }
        in
        match rule with
        | Unused_parameter -> (
            match Bindings.mentions (Lazy.force t.bindings) at with
            | [ _ ] ->
                Some
                  {
                    finding;
                    title = "Replace unused parameter with `_`";
                    edits = [ { at; text = Ast.unused } ];
                  }
            | _ -> None)
        | Predicate_suffix ->
            let name = site.name ^ "?" in
            let* edits = Result.to_option (rename_site t site name) in
            Some
              {
                finding;
                title = Printf.sprintf "Rename `%s` to `%s`" site.name name;
                edits;
              }
  in
  List.concat_map Lint.check t.input.files |> List.filter_map fix
