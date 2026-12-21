open Frontend
open Semantics
open Backend

let ( let* ) = Result.bind
let standard = Standard_library.modules

type selection = All | Examples | Named of (string -> bool)
type 'a batch = { cases : 'a array; compiled : Codegen.checks }

type t = {
  suites : Type_checker.test batch list;
  examples : Type_checker.example batch list;
  single : string option;
}

let empty single = { suites = []; examples = []; single }

let under directory name =
  if directory = "." then name else Filename.concat directory name

(* Descend through module directories, not fixtures, build output or links
   back up the tree. Only imports can bring in a helper. *)
let rec entries ~suffix directory =
  Sys.readdir directory |> Array.to_list |> List.sort String.compare
  |> List.concat_map (fun name ->
      let path = under directory name in
      match (Unix.lstat path).st_kind with
      | S_DIR when name.[0] >= 'A' && name.[0] <= 'Z' -> entries ~suffix path
      | (S_REG | S_LNK) as kind
        when name.[0] <> '.' && Filename.check_suffix name suffix ->
          (* A linked source is still a source. Never recurse through a link. *)
          if kind = S_REG || (Unix.stat path).st_kind = S_REG then [ path ]
          else []
      | _ -> [])

let directory path = Sys.file_exists path && Sys.is_directory path

(* A project selects both trees. A subtree selects only entries in that
   subtree, without moving the root for resolving their imports. *)
type targets = {
  production : string list;
  clients : string list;
  find_companions : bool;
}

let targets selection path =
  let sources = entries ~suffix:Loader.extension in
  let suites = entries ~suffix:Loader.suite_suffix in
  let src = under path "src" and test = under path "test" in
  let project () =
    let production =
      match selection with
      | Named _ -> []
      | All | Examples -> sources (if directory src then src else path)
    in
    let clients =
      match selection with
      | Examples -> []
      | All | Named _ -> if directory test then suites test else []
    in
    { production; clients; find_companions = false }
  in
  let source production =
    { production; clients = []; find_companions = true }
  in
  let tests clients = { production = []; clients; find_companions = false } in
  if directory path then
    (* A project may itself live under a directory called [src]. *)
    let targets =
      if directory src || directory test then project ()
      else
        match Loader.tree path with
        | Some (Test, _) -> tests (suites path)
        | Some (Application, _) -> source (sources path)
        | _ -> project ()
    in
    (targets, None)
  else
    let targets =
      match Loader.tree (Filename.dirname path) with
      | Some (Test, _) -> tests [ path ]
      | _ -> source [ path ]
    in
    (targets, Some path)

(* A source entry also selects the conventional suite of each module it
   reaches, not other suites which happen to import one of those modules. *)
let companions path (program : Type_checker.program) =
  let entry = List.hd (List.rev program.modules) in
  let root =
    match entry.name with
    | None -> Filename.dirname path
    | Some name ->
        List.fold_left
          (fun dir _ -> Filename.dirname dir)
          path (Loader.parts name)
  in
  let project =
    if Filename.basename root = "src" then Filename.dirname root else root
  in
  let test = under project "test" in
  List.filter_map
    (fun (file : Type_checker.checked) ->
      match file.name with
      | Some name when not file.standard ->
          let companion = under test (Loader.module_path (name ^ "Test")) in
          if Sys.file_exists companion then Some companion else None
      | _ -> None)
    program.modules

let add_examples plan program = function
  | [] -> Ok plan
  | examples ->
      let* compiled = Codegen.generate_examples program examples in
      let cases =
        List.concat_map
          (fun (group : Type_checker.examples) -> group.each)
          examples
        |> Array.of_list
      in
      Ok { plan with examples = { cases; compiled } :: plan.examples }

let add_suite selection plan (program : Type_checker.program) =
  let tests =
    match selection with
    | Examples -> []
    | All -> program.tests
    | Named matches ->
        List.filter
          (fun case -> matches (Type_checker.test_id case))
          program.tests
  in
  match tests with
  | [] -> Ok plan
  | _ ->
      let* compiled = Codegen.generate_tests program tests in
      Ok
        {
          plan with
          suites = { cases = Array.of_list tests; compiled } :: plan.suites;
        }

let library () =
  match
    let* program = Docs.Reference.library_program ~library:standard in
    let* examples =
      Docs.Reference.check_examples ~library:standard program
        (Docs.Reference.of_library program)
    in
    add_examples (empty (Some "the standard library")) program examples
  with
  | Ok plan -> Ok plan
  | Error diagnostic ->
      Cli.report diagnostic;
      Error "could not compile the standard library"

let compile_entries selection (targets, single) =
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
  let compile plan path =
    Cli.compile path ~emit:(fun program ->
        let* plan = add_suite selection plan program in
        let* plan =
          match selection with
          | Named _ -> Ok plan
          | All | Examples ->
              let* () = Docs.Reference.no_examples_in_a_script program in
              let* examples =
                Docs.Reference.check_examples ~library:standard program
                  (Docs.Reference.of_program program)
              in
              add_examples plan program (List.filter first_visit examples)
        in
        Ok (plan, program))
  in
  let rec sources plan tests = function
    | [] -> clients plan (List.sort_uniq String.compare tests)
    | path :: rest ->
        let* plan, program = compile plan path in
        let tests =
          match selection with
          | (All | Named _) when targets.find_companions ->
              companions path program @ tests
          | _ -> tests
        in
        sources plan tests rest
  and clients plan = function
    | [] ->
        let suite (batch : Type_checker.test batch) = batch.cases.(0).suite in
        let suites =
          List.sort (fun a b -> String.compare (suite a) (suite b)) plan.suites
        in
        Ok { plan with suites; examples = List.rev plan.examples }
    | path :: rest ->
        let* plan, _ = compile plan path in
        clients plan rest
  in
  sources (empty single) targets.clients targets.production

let discover selection path =
  try
    compile_entries selection
      (targets selection (Cli.tree_path ~testing:true path))
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, path) ->
      Error (path ^ ": " ^ Unix.error_message error)
