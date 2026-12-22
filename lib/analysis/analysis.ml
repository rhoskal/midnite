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

let lint snapshot =
  match snapshot.result with
  | Error _ as error -> error
  | Ok program -> (
      match snapshot.library_sources with
      | None -> Ok (Lint.check (List.hd (List.rev program.modules)))
      | Some _ ->
          let lint (file : Type_checker.checked) =
            if file.standard then Lint.check file else []
          in
          Ok (List.concat_map lint program.modules))
