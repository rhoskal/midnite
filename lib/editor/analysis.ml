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

let overlay ~(files : Loader.files) ~unsaved =
  let read path =
    match List.assoc_opt path unsaved with
    | Some text -> Ok text
    | None -> files.read path
  in
  let list directory =
    let add names (path, _) =
      match child directory path with
      | Some name when not (List.mem name names) -> name :: names
      | _ -> names
    in
    List.fold_left add (files.list directory) unsaved
  in
  { Loader.read; list }

let capture ~files ~unsaved ~entry ~library_sources check =
  let files = overlay ~files ~unsaved in
  let reads = ref [] and listings = ref [] in
  let read path =
    let result = files.read path in
    reads := (path, result) :: !reads;
    result
  in
  let list directory =
    listings := directory :: !listings;
    files.list directory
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

let application ~collect ~library ~(files : Loader.files) ~entry =
  match files.read entry with
  | Error message -> Error (Input { path = entry; message })
  | Ok source ->
      Result.bind
        (Loader.load ~library ~files ~path:entry ~source)
        (Type_checker.check_program ~library ~occurrences:collect)
      |> Result.map_error (fun d -> Diagnostic d)

let check ~library ~files ~unsaved ~entry =
  capture ~files ~unsaved ~entry ~library_sources:None @@ fun files ->
  ( library,
    application ~collect:(fun file -> file.path = entry) ~library ~files ~entry
  )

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

let checked_library ~library =
  Result.bind
    (Docs.Reference.library_files ~library)
    (Type_checker.check_program ~library ~occurrences:(fun file ->
         file.origin = Standard))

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
        let* program = checked_library ~library in
        let* _ = check_examples ~library program (of_library program) in
        Ok program
      in
      (library, Result.map_error (fun d -> Diagnostic d) result)

let physical sources source =
  (* Prepare the split once per module, not once per name in a table. *)
  let translate = Hashtbl.create (List.length sources.paths) in
  List.iter
    (fun (name, path) ->
      Option.iter
        (fun source ->
          Hashtbl.add translate
            (Loader.standard_path name)
            (Library_source.location ~path ~source))
        (source path))
    sources.paths;
  fun (at : Location.t) ->
    match Hashtbl.find_opt translate at.filename with
    | None -> at
    | Some physical -> physical at

let location snapshot =
  match snapshot.library_sources with
  | None -> Fun.id
  | Some sources -> physical sources snapshot.source

let entries snapshot (program : Type_checker.program) =
  match snapshot.library_sources with
  | None -> [ List.hd (List.rev program.modules) ]
  | Some _ ->
      List.filter
        (fun (file : Type_checker.checked) -> file.standard)
        program.modules

let lint snapshot =
  let check (file : Type_checker.checked) =
    let source =
      Option.bind file.syntax (fun syntax ->
          snapshot.source syntax.eof.filename)
    in
    Lint.check ?source file
  in
  Result.map
    (fun program -> List.concat_map check (entries snapshot program))
    snapshot.result

let assist ~sources ~library ~files ~unsaved ~path ~offset =
  let ( let* ) = Option.bind in
  let files = overlay ~files ~unsaved in
  let* source = Result.to_option (files.read path) in
  if offset < 0 || offset > String.length source then None
  else
    match sources with
    | Some sources when in_library sources path ->
        let* name, file =
          List.find_opt
            (fun (_, p) -> p = path || Library_source.table p = path)
            sources.paths
        in
        let read p = if p = path then Ok source else files.read p in
        let* library =
          Result.to_option (read_library { files with read } sources)
        in
        let combined = List.assoc name library in
        let start =
          if file = path then 0
          else String.length combined - String.length source
        in
        let filename = Loader.standard_path name in
        Assist.inspect ~library ~entry:`Standard ~filename ~source:combined
          ~start ~offset
    | _ when Filename.check_suffix path Loader.extension ->
        Assist.inspect ~library ~entry:(`File files) ~filename:path ~source
          ~start:0 ~offset
    | _ -> None

let refactor ~sources ~library ~files ~unsaved ~path ~project ~cancelled run =
  let exception Cancelled in
  let current () = if cancelled () then raise Cancelled in
  let configured path =
    Option.fold ~none:false ~some:(fun s -> in_library s path) sources
  in
  let input path =
    Filename.check_suffix path Loader.extension || configured path
  in
  let unsaved = List.filter (fun (path, _) -> input path) unsaved in
  let files = overlay ~files ~unsaved in
  (* A proposed rename and the original must see exactly the same imports.
     Share reads only for the duration of this request. *)
  let once f =
    let inputs = Hashtbl.create 16 in
    fun path ->
      match Hashtbl.find_opt inputs path with
      | Some input -> input
      | None ->
          current ();
          let input = f path in
          Hashtbl.add inputs path input;
          input
  in
  let files = Loader.{ read = once files.read; list = once files.list } in
  let source path = Result.to_option (files.read path) in
  let project tree =
    current ();
    let directory =
      match Filename.basename tree with
      | "src" | "test" -> Filename.dirname tree
      | _ -> tree
    in
    let paths, problem =
      match project directory with
      | Ok paths when tree = directory && List.mem "src" (files.list directory)
        ->
          ( paths,
            Some
              "This module is outside the project's `src/` tree; not all \
               callers can be checked." )
      | Ok paths -> (paths, None)
      | Error reason -> ([], Some reason)
    in
    let open_files =
      List.filter_map
        (fun (path, _) ->
          if
            Option.is_some (child directory path)
            && Filename.check_suffix path Loader.extension
          then Some path
          else None)
        unsaved
    in
    ( List.sort_uniq String.compare (paths @ open_files)
      |> List.filter (fun path -> not (configured path)),
      problem )
  in
  let load ~changes entry =
    current ();
    let ( let* ) = Result.bind in
    let files = overlay ~files ~unsaved:changes in
    let explain = function
      | Input { message; _ } -> message
      | Diagnostic d -> d.message
    in
    let check result =
      Result.map_error (fun (d : Diagnostics.t) -> d.message) result
    in
    let* library, program, physical, standard =
      match sources with
      | Some sources when in_library sources entry ->
          let* library =
            Result.map_error explain (read_library files sources)
          in
          let* program = check (checked_library ~library) in
          let physical =
            physical sources (fun path -> Result.to_option (files.read path))
          in
          Ok (library, program, physical, true)
      | _ ->
          let* program =
            Result.map_error explain
              (application
                 ~collect:(fun file -> file.origin <> Standard)
                 ~library ~files ~entry)
          in
          Ok (library, program, Fun.id, false)
    in
    current ();
    let open Docs.Reference in
    let pages = if standard then of_library program else of_program program in
    let examples =
      check (check_examples ~occurrences:true ~library program pages)
      |> Result.map (List.map (fun (x : Type_checker.examples) -> x.file))
    in
    let* () = if standard then Result.map ignore examples else Ok () in
    let files =
      List.filter
        (fun (m : Type_checker.checked) -> m.standard = standard)
        program.modules
    in
    Ok Refactor.{ files; physical; examples }
  in
  if input path then
    try Refactor.inspect ~path ~source ~project ~load run
    with Cancelled -> None
  else None

type occurrence = {
  location : Location.t;
  definition : Location.t option;
  declaration : string;
  doc : string option;
}

(* Match signatures to declarations within one file. Only a resolved definition
   location can select one of these descriptions at a use. *)
let descriptions (file : Type_checker.checked) syntax items =
  let names = Hashtbl.create 16 and sites = Hashtbl.create 16 in
  List.iter
    (fun (d : Type_checker.documented) ->
      Hashtbl.replace names d.name
        (d.declaration, Option.map Doc_comment.text d.doc))
    items;
  let rec add description (s : Outline.symbol) =
    Hashtbl.replace sites s.name.location description;
    (* Constructors and fields share their type's documentation, not that
       of an unrelated declaration with the same spelling. *)
    match s.kind with
    | Type | Constructor -> List.iter (add description) s.children
    | _ -> ()
  in
  let own (s : Outline.symbol) =
    Option.iter (fun d -> add d s) (Hashtbl.find_opt names s.name.node)
  in
  List.iter
    (fun (s : Outline.symbol) ->
      match s.kind with
      | Module ->
          add
            ( "module " ^ s.name.node,
              Option.map Doc_comment.text file.module_doc )
            s
      | Implementation -> ()
      | Effect | Constraint ->
          own s;
          List.iter own s.children
      | _ -> own s)
    (Outline.of_program syntax);
  sites

let occurrences snapshot =
  match snapshot.result with
  | Error _ -> []
  | Ok program ->
      let interfaces = Hashtbl.create 16 in
      List.iter
        (fun (file : Type_checker.checked) ->
          Option.iter
            (fun (syntax : Ast.program) ->
              Hashtbl.replace interfaces syntax.eof.filename
                (lazy
                  (descriptions file syntax
                     (Option.value ~default:[] (Type_checker.reference file)))))
            file.syntax)
        program.modules;
      let physical = location snapshot in
      let make at definition declaration doc =
        {
          location = physical at;
          definition = Some (physical definition);
          declaration;
          doc;
        }
      in
      let file (checked : Type_checker.checked) =
        match checked.syntax with
        | None -> []
        | Some syntax ->
            let local =
              descriptions checked syntax (Type_checker.declarations checked)
            in
            let own =
              Hashtbl.fold
                (fun at (text, doc) acc -> make at at text doc :: acc)
                local []
            in
            let in_header (at : Location.t) =
              Option.fold ~none:false
                ~some:(fun (h : Ast.header) ->
                  at.span.start < h.location.span.stop)
                syntax.header
            in
            let use (item : Type_checker.occurrence) =
              let at = item.name.location and target = item.definition in
              (* A module's own exposing list, like an import, shows only
                 its public view. In particular an opaque type stays opaque. *)
              let view =
                if target.filename = at.filename && not (in_header at) then
                  local
                else Lazy.force (Hashtbl.find interfaces target.filename)
              in
              let general, doc =
                Option.value
                  (Hashtbl.find_opt view target)
                  ~default:(item.name.node, None)
              in
              let signature =
                match item.value with
                | None -> general
                | Some v -> Type_checker.value_signature item.name.node v
              in
              make at target signature doc
            in
            (* A whole literal's spelling doesn't tell the reader which
               representation a call or an operator chose for it. *)
            let rec numbers items (expr : Ast.expr) =
              match expr.node with
              | Int _ | Dec _ | Float _ ->
                  let declaration =
                    match Core.type_of checked.core expr with
                    | Int -> "Int"
                    | Dec -> "Dec"
                    | Float -> "Float"
                    | _ -> invalid_arg "Analysis: unresolved numeric literal"
                  in
                  {
                    location = physical expr.location;
                    definition = None;
                    declaration;
                    doc = None;
                  }
                  :: items
              | _ -> List.fold_left numbers items (Ast.children expr)
            in
            List.fold_left
              (fun items d -> numbers items (Ast.decl_body d))
              (List.rev_append (List.map use checked.occurrences) own)
              (checked.functions @ checked.values)
      in
      List.concat_map file (entries snapshot program)

let resolve occurrences ~path ~offset =
  List.find_opt
    (fun { location = { filename; span; _ }; _ } ->
      filename = path && span.start <= offset && offset < span.stop)
    occurrences
