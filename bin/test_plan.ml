open Frontend
open Semantics
open Backend

let ( let* ) = Result.bind
let standard = Standard_library.modules

type filter = Every | Contains of string | Exact of string
type selection = All | Examples | Named of filter
type 'a batch = { cases : 'a array; compiled : Codegen.checks }

type t = {
  suites : Type_checker.test batch list;
  examples : Type_checker.example batch list;
  single : string option;
}

let matches filter id =
  match filter with
  | Every -> true
  | Contains affix -> String.includes ~affix id
  | Exact name -> name = id

let under directory name =
  if directory = "." then name else Filename.concat directory name

(* A full test name determines the suite's path. Use it to narrow discovery,
   never as a path to open: case, subtree and link rules still apply. *)
let on_path selection root =
  match selection with
  | Named (Exact id) -> (
      match String.rindex_opt id '.' with
      | Some dot when not (String.contains id '/') ->
          let suite = String.sub id 0 dot in
          let wanted = under root (Loader.module_path suite) in
          fun path ->
            path = wanted || String.starts_with ~prefix:(path ^ "/") wanted
      | _ -> Fun.const false)
  | _ -> Fun.const true

(* Descend through module directories, not fixtures, build output or links
   back up the tree. Only imports can bring in a helper. *)
let rec entries ?(keep = Fun.const true) ~suffix directory =
  Sys.readdir directory |> Array.to_list |> List.sort String.compare
  |> List.concat_map (fun name ->
      let path = under directory name in
      if not (keep path) then []
      else
        match (Unix.lstat path).st_kind with
        | S_DIR when name.[0] >= 'A' && name.[0] <= 'Z' ->
            entries ~keep ~suffix path
        | (S_REG | S_LNK) as kind
          when name.[0] <> '.' && Filename.check_suffix name suffix ->
            (* A linked source is still a source. Never recurse through a link. *)
            if kind = S_REG || (Unix.stat path).st_kind = S_REG then [ path ]
            else []
        | _ -> [])

let directory path = Sys.file_exists path && Sys.is_directory path

module Paths = Set.Make (String)

type candidates = { roots : Paths.t; paths : Paths.t }

(* Always check the initial entries, including an explicitly named file.
   The other suites are discovered either in a test tree or as companions
   of modules reached from the initial entries. *)
type suites = Discovered of string list | Companions of candidates
type targets = { initial : string list; suites : suites }

let targets selection path =
  let sources = entries ~suffix:Loader.extension in
  let suites ~root directory =
    Discovered
      (entries ~keep:(on_path selection root) ~suffix:Loader.suite_suffix
         directory)
  in
  let src = under path "src" and test = under path "test" in
  let project () =
    let initial =
      match selection with
      | Named _ -> []
      | All | Examples -> sources (if directory src then src else path)
    in
    let suites =
      match selection with
      | (All | Named _) when directory test -> suites ~root:test test
      | _ -> Discovered []
    in
    { initial; suites }
  in
  let source initial =
    let suites =
      match selection with
      | Examples -> Discovered []
      | All | Named _ -> Companions { roots = Paths.empty; paths = Paths.empty }
    in
    { initial; suites }
  in
  if directory path then
    (* A project may itself live under a directory called [src]. *)
    let targets =
      if directory src || directory test then project ()
      else
        match Loader.tree path with
        | Some (Test, root) -> { initial = []; suites = suites ~root path }
        | Some (Application, _) -> source (sources path)
        | _ -> project ()
    in
    (targets, None)
  else
    let targets =
      match Loader.tree (Filename.dirname path) with
      | Some (Test, _) -> { initial = [ path ]; suites = Discovered [] }
      | _ -> source [ path ]
    in
    (targets, Some path)

(* A source entry also selects the conventional suite of each module it
   reaches, not other suites which happen to import one of those modules. *)
let add_companions selection path (program : Type_checker.program) candidates =
  let entry = List.hd (List.rev program.modules) in
  let root =
    match entry.name with
    | None -> Filename.dirname path
    | Some id ->
        List.fold_left
          (fun dir _ -> Filename.dirname dir)
          path (Loader.parts id.name)
  in
  let project =
    if Filename.basename root = "src" then Filename.dirname root else root
  in
  let test = under project "test" in
  let keep = on_path selection test in
  (* Include the directories on the way to a companion, so discovery can
     skip other subtrees without opening a path on the strength of its name. *)
  let rec add paths path =
    if path = test || Paths.mem path paths then paths
    else add (Paths.add path paths) (Filename.dirname path)
  in
  let include_module found (file : Type_checker.checked) =
    match file.name with
    | Some id
      when (not file.standard) && not (Type_checker.dependency program file) ->
        let candidate = under test (Loader.module_path (id.name ^ "Test")) in
        if keep candidate then
          {
            roots = Paths.add test found.roots;
            paths = add found.paths candidate;
          }
        else found
    | _ -> found
  in
  List.fold_left include_module candidates program.modules

(* Use the same spelling and link rules as a project run. [Sys.file_exists]
   alone would select SHAPETest for Shape on a case-insensitive file system. *)
let find_companions { roots; paths } =
  let keep path = Paths.mem path paths in
  Paths.elements roots
  |> List.concat_map (fun root ->
      if directory root then entries ~keep ~suffix:Loader.suite_suffix root
      else [])

(* Only a readable header in the right file can rule a suite out. Otherwise
   let the normal compiler diagnose it, just as for an unfiltered run. *)
let could_match filter path source =
  match
    ( Loader.tree (Filename.dirname path),
      Parser.parse_header ~filename:path source )
  with
  | Some (Test, root), Ok (Some header)
    when path = under root (Loader.module_path header.module_name.node) ->
      List.exists
        (fun name ->
          matches filter
            (Ast.qualified_source { qualifier = header.module_name; name }))
        (Type_checker.test_names header)
  | _ -> true

let add_examples batches program = function
  | [] -> Ok batches
  | examples ->
      let* compiled = Codegen.generate_examples program examples in
      let cases =
        List.concat_map
          (fun (group : Type_checker.examples) -> group.each)
          examples
        |> Array.of_list
      in
      Ok ({ cases; compiled } :: batches)

let add_suite selection build suites (program : Type_checker.program) =
  let tests =
    match selection with
    | Examples -> []
    | All -> program.tests
    | Named filter ->
        List.filter
          (fun test -> matches filter (Type_checker.test_id test))
          program.tests
  in
  match tests with
  | [] -> Ok suites
  | first :: _ ->
      let* result = build program tests in
      Ok ((first.suite, result) :: suites)

let library () =
  match
    let* program = Docs.Reference.library_program ~library:standard in
    let* examples =
      Docs.Reference.check_examples ~library:standard program
        (Docs.Reference.of_library program)
    in
    let* examples = add_examples [] program examples in
    Ok { suites = []; examples; single = Some "the standard library" }
  with
  | Ok plan -> Ok plan
  | Error diagnostic ->
      Cli.report diagnostic;
      Error "could not compile the standard library"

(* Listing and running select the same checked tests. [build] decides what
   to keep from each program: just the names, or a runnable batch. *)
let compile_entries selection ~build (targets, single) =
  let seen = Hashtbl.create 16 in
  (* Examples of a module all come from the same source. Two entry graphs
     may share that source but give other modules the same short name. *)
  let first_visit (group : Type_checker.examples) =
    let path = (List.hd group.each).written_at.filename in
    if Hashtbl.mem seen path then false
    else (
      Hashtbl.add seen path ();
      true)
  in
  let compile ?source (suites, batches) path =
    Cli.compile ?source path ~emit:(fun program ->
        let* suites = add_suite selection build suites program in
        let* batches =
          match selection with
          | Named _ -> Ok batches
          | All | Examples ->
              let* () = Docs.Reference.no_examples_in_a_script program in
              let* examples =
                Docs.Reference.check_examples ~library:standard program
                  (Docs.Reference.of_program program)
              in
              add_examples batches program (List.filter first_visit examples)
        in
        Ok ((suites, batches), program))
  in
  let rec initial plan suites = function
    | [] ->
        let files =
          match suites with
          | Discovered files -> files
          | Companions candidates -> find_companions candidates
        in
        clients plan (List.sort_uniq String.compare files)
    | path :: rest ->
        let* plan, program = compile plan path in
        let suites =
          match suites with
          | Companions candidates ->
              Companions (add_companions selection path program candidates)
          | Discovered _ -> suites
        in
        initial plan suites rest
  and clients plan = function
    | [] ->
        let suites, batches = plan in
        let order (a, _) (b, _) = String.compare a b in
        Ok (List.sort order suites |> List.map snd, List.rev batches, single)
    | path :: rest -> (
        let take ?source () =
          let* plan, _ = compile ?source plan path in
          clients plan rest
        in
        match selection with
        | Named (Contains _ as filter) ->
            let source = In_channel.with_open_bin path In_channel.input_all in
            if could_match filter path source then take ~source ()
            else clients plan rest
        | _ -> take ())
  in
  initial ([], []) targets.suites targets.initial

let collect selection ~build path =
  try
    compile_entries selection ~build
      (targets selection (Cli.tree_path ~testing:true path))
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, path) ->
      Error (path ^ ": " ^ Unix.error_message error)

let discover selection path =
  let build program tests =
    let* compiled = Codegen.generate_tests program tests in
    Ok { cases = Array.of_list tests; compiled }
  in
  let* suites, examples, single = collect selection ~build path in
  Ok { suites; examples; single }

let list_tests filter path =
  let build _ tests = Ok (List.map Type_checker.test_id tests) in
  let* names, _, _ = collect (Named filter) ~build path in
  Ok (List.concat names)
