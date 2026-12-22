open Common
open Frontend
open Semantics

type library_sources = { directory : string; paths : (string * string) list }

let library_sources ~library ~(files : Loader.files) ~directory =
  let names = files.list directory in
  let paths =
    List.map
      (fun (name, _) ->
        (name, Filename.concat directory (name ^ Loader.extension)))
      library
  in
  match
    List.find_opt
      (fun (_, path) -> not (List.mem (Filename.basename path) names))
      paths
  with
  | Some (_, path) ->
      Error
        (Printf.sprintf
           "expected the standard library for this compiler in `%s`; missing \
            `%s`"
           directory (Filename.basename path))
  | None -> Ok { directory; paths }

let in_library sources path =
  List.exists
    (fun (_, file) -> path = file || path = Library_source.table file)
    sources.paths

type error =
  | Input of { path : string; message : string }
  | Diagnostic of Diagnostics.t

type t = {
  entry : string;
  library_sources : library_sources option;
  result : (Type_checker.program, error) result;
  reads : string list;
  listings : string list;
  source : string -> string option;
}

(* What [path] contributes to a listing of [directory]. A new file can
   introduce a directory at each step of a dotted import. *)
let rec child directory path =
  let parent = Filename.dirname path in
  if parent = path then None
  else if parent = directory then Some (Filename.basename path)
  else child directory parent

let capture ~(files : Loader.files) ~unsaved ~entry ~library_sources check =
  let reads = ref [] and listings = ref [] in
  let read path =
    let result =
      match List.assoc_opt path unsaved with
      | Some text -> Ok text
      | None -> files.read path
    in
    reads := (path, result) :: !reads;
    result
  in
  let list directory =
    listings := directory :: !listings;
    let add names (path, _) =
      match child directory path with
      | Some name when not (List.mem name names) -> name :: names
      | _ -> names
    in
    List.fold_left add (files.list directory) unsaved
  in
  let library, result = check { Loader.read; list } in
  let sources = !reads in
  let source path =
    match List.assoc_opt path sources with
    | Some result -> Result.to_option result
    | None -> Loader.standard_source ~library path
  in
  {
    entry;
    library_sources;
    result;
    reads = List.rev_map fst sources;
    listings = List.rev !listings;
    source;
  }

let check ~library ~files ~unsaved ~entry =
  capture ~files ~unsaved ~entry ~library_sources:None @@ fun files ->
  let result =
    match files.read entry with
    | Error message -> Error (Input { path = entry; message })
    | Ok source ->
        Result.bind
          (Loader.load ~library ~files ~path:entry ~source)
          (Type_checker.check_program ~library)
        |> Result.map_error (fun d -> Diagnostic d)
  in
  (library, result)

let read_library (files : Loader.files) sources =
  let ( let* ) = Result.bind in
  let names = files.list sources.directory in
  let present path = List.mem (Filename.basename path) names in
  let read path =
    Result.map_error (fun message -> Input { path; message }) (files.read path)
  in
  let rec load modules = function
    | [] -> Ok (List.rev modules)
    | (_, path) :: _ when not (present path) ->
        Error (Input { path; message = "missing standard module: " ^ path })
    | (name, path) :: rest ->
        let* source = read path in
        let table = Library_source.table path in
        let* generated =
          if present table then Result.map Option.some (read table) else Ok None
        in
        load ((name, Library_source.compose source generated) :: modules) rest
  in
  load [] sources.paths

let check_library ~sources ~files ~unsaved =
  capture ~files ~unsaved ~entry:sources.directory
    ~library_sources:(Some sources)
  @@ fun files ->
  match read_library files sources with
  | Error problem -> ([], Error problem)
  | Ok library ->
      let open Docs.Reference in
      let ( let* ) = Result.bind in
      let result =
        let* program = library_program ~library in
        let* _ = check_examples ~library program (of_library program) in
        Ok program
      in
      (library, Result.map_error (fun d -> Diagnostic d) result)

let location snapshot (at : Location.t) =
  match snapshot.library_sources with
  | None -> at
  | Some sources ->
      let resolve (name, path) =
        if Loader.standard_path name <> at.filename then None
        else
          Option.map
            (fun source -> Library_source.location ~path ~source at)
            (snapshot.source path)
      in
      Option.value (List.find_map resolve sources.paths) ~default:at

let entries snapshot (program : Type_checker.program) =
  match snapshot.library_sources with
  | None -> [ List.hd (List.rev program.modules) ]
  | Some _ ->
      List.filter
        (fun (file : Type_checker.checked) -> file.standard)
        program.modules

let lint snapshot =
  Result.map
    (fun program -> List.concat_map Lint.check (entries snapshot program))
    snapshot.result

module Outline = Outline

type hover = {
  location : Location.t;
  declaration : string;
  doc : string option;
}

type declarations = hover list

let describe snapshot (name : string Ast.located) declaration doc =
  {
    location = location snapshot name.location;
    declaration;
    doc = Option.map Doc_comment.text doc;
  }

(* Within a checked file each top-level name has one declaration. Never look
   up an arbitrary token (or a local helper) in this table. *)
let named snapshot items =
  let table = Hashtbl.create 16 in
  List.iter
    (fun (item : Type_checker.documented) ->
      Hashtbl.replace table item.name item)
    items;
  fun (name : string Ast.located) ->
    Option.map
      (fun (d : Type_checker.documented) ->
        describe snapshot name d.declaration d.doc)
      (Hashtbl.find_opt table name.node)

(* Headers and explicit imports name the public interface, not the private
   representation of a type. An alias names the same module. *)
let interface snapshot (file : Type_checker.checked) ?alias
    (name : string Ast.located) exposing =
  let title = "module " ^ name.node in
  let names =
    List.map
      (fun n -> describe snapshot n title file.module_doc)
      (name :: Option.to_list alias)
  in
  match exposing with
  | [] -> names
  | _ ->
      let public = Option.value ~default:[] (Type_checker.reference file) in
      let lookup = named snapshot public in
      names
      @ List.filter_map (fun item -> lookup (Ast.exposed_name item)) exposing

let definitions snapshot file syntax =
  let local = named snapshot (Type_checker.declarations file) in
  let own (s : Outline.symbol) = local s.name in
  (* A constructor or field can share a spelling with another declaration.
     Show the enclosing type at each of its names without a second lookup. *)
  let rec members description (s : Outline.symbol) =
    { description with location = location snapshot s.name.location }
    :: List.concat_map (members description) s.children
  in
  let declaration (s : Outline.symbol) =
    match s.kind with
    | Module | Implementation -> []
    | Effect | Constraint -> List.filter_map own (s :: s.children)
    | Type -> Option.fold ~none:[] ~some:(fun d -> members d s) (own s)
    | Function | Value -> Option.to_list (own s)
    | Operation | Constructor | Field -> []
  in
  List.concat_map declaration (Outline.of_program syntax)

let declarations snapshot =
  match snapshot.result with
  | Error _ -> []
  | Ok program ->
      let import (i : Ast.import) =
        if i.by_default then []
        else
          let imported (m : Type_checker.checked) =
            m.name = Some i.module_name.node
          in
          match List.find_opt imported program.modules with
          | None -> []
          | Some m ->
              interface snapshot m ?alias:i.alias i.module_name i.exposing
      in
      let file (checked : Type_checker.checked) =
        match checked.syntax with
        | None -> []
        | Some syntax ->
            let header (h : Ast.header) =
              interface snapshot checked h.module_name h.exposing
            in
            List.concat_map header (Option.to_list syntax.header)
            @ List.concat_map import syntax.imports
            @ definitions snapshot checked syntax
      in
      List.concat_map file (entries snapshot program)

let hover declarations ~path ~offset =
  List.find_opt
    (fun { location = { filename; span; _ }; _ } ->
      filename = path && span.start <= offset && offset < span.stop)
    declarations
