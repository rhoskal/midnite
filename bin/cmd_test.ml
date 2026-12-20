open Cmdliner
open Semantics
open Type_checker

(* Neither name can be the name of a module, even on a file system that
   ignores case. *)
let runner_file = "midnite-runner.mjs"
let launcher_file = "midnite-launcher.mjs"
let ( let* ) = Result.bind

type mode = Run | List_cases | Check
type kind = Example | Test

let kind = function Examples _ -> Example | Tests _ -> Test

(* The listing and the filter use the same name. In particular the number
   of an example is its number on its page, not in this selection. *)
let identity owner (case : test_case) =
  match owner with
  | Examples name -> Printf.sprintf "example %s #%s" name case.label
  | Tests file ->
      let name = Option.value file.name ~default:case.written_at.filename in
      Printf.sprintf "test %s: %s" name case.label

let contains part text =
  let length = String.length part in
  let rec search i =
    i + length <= String.length text
    && (String.sub text i length = part || search (i + 1))
  in
  search 0

let select ~filter ~only suites =
  let matches =
    match filter with None -> fun _ -> true | Some part -> contains part
  in
  List.filter_map
    (fun (suite : suite) ->
      match only with
      | Some wanted when wanted <> kind suite.owner -> None
      | _ ->
          let each =
            List.filter
              (fun case -> matches (identity suite.owner case))
              suite.each
          in
          if each = [] then None else Some { suite with each })
    suites

let cases suites =
  List.concat_map
    (fun (suite : suite) ->
      List.map (fun case -> (suite.owner, case)) suite.each)
    suites

type evidence = No_sides | Sides of string * string * string | Unavailable
type outcome = False of evidence | Stopped of string

(* Accept the entire report or none of it. A truncated report, including
   an empty one, is not a successful run. Check the numbers against the
   selected cases and their sites, not just against the total. *)
let failures each said =
  let exception Invalid in
  let index text =
    match int_of_string_opt text with
    | Some n when n >= 0 && string_of_int n = text -> n
    | _ -> raise Invalid
  in
  let cases = Array.of_list each in
  let total = Array.length cases in
  let rec read previous failed = function
    | [ last; "" ] when last = Printf.sprintf "done\t%d" total ->
        Ok (List.rev failed)
    | [] -> raise Invalid
    | line :: rest -> (
        match String.split_on_char '\t' line with
        | number :: status :: where :: details ->
            let n = index number in
            if n <= previous || n >= total then raise Invalid;
            let owner, (case : test_case) = cases.(n) in
            let location, comparison =
              if where = "-" && status = "stopped" then
                (case.body.location, None)
              else
                match List.nth_opt case.sites (index where) with
                | None -> raise Invalid
                | Some site -> (site.at, site.comparison)
            in
            let outcome =
              match (status, comparison, details) with
              | "false", None, [] -> False No_sides
              | "false", Some _, [ "unavailable" ] -> False Unavailable
              | "false", Some (op, _), [ left; right; difference ]
                when left <> "" && right <> ""
                     && (op = Frontend.Ast.Eq || difference = "") ->
                  False (Sides (left, right, difference))
              | "stopped", _, [ reason ] when reason <> "" -> Stopped reason
              | _ -> raise Invalid
            in
            read n ((owner, case, location, outcome) :: failed) rest
        | _ -> raise Invalid)
  in
  try read (-1) [] (String.split_on_char '\n' said)
  with Invalid ->
    Error "the test runner returned an incomplete or invalid report"

let report ~diagnose ~command (owner, case, location, outcome) =
  let subject =
    match owner with
    | Examples _ -> "this example"
    | Tests _ -> "test " ^ Frontend.Token.string_literal case.label
  in
  let message =
    match outcome with
    | False _ -> subject ^ " is `False`"
    | Stopped reason -> subject ^ " stops the program: " ^ reason
  in
  diagnose { Common.Diagnostics.location; message; hint = None };
  (match outcome with
  | False (Sides (left, right, difference)) ->
      Printf.eprintf "left:  %s\nright: %s\n" left right;
      if difference <> "" then Printf.eprintf "%s\n" difference;
      prerr_newline ()
  | False Unavailable -> Printf.eprintf "could not display the two sides\n\n"
  | False No_sides | Stopped _ -> ());
  match owner with
  | Examples _ -> ()
  | Tests _ ->
      Printf.eprintf "rerun: midnite test %s --filter %s\n\n" command
        (Filename.quote (identity owner case))

let execute ~diagnose ~command each (compiled : Backend.Codegen.tests) =
  match Cli.one_file compiled.modules with
  | Some message -> Error message
  | None ->
      let* status, said =
        Cli.run_node ~capture:true
          ((runner_file, compiled.runner)
          :: (launcher_file, Backend.Codegen.launcher)
          :: compiled.modules)
          [ launcher_file; runner_file ]
      in
      if status <> 0 then
        Error (Printf.sprintf "the test runner exited with code %d" status)
      else
        let* failed = failures each said in
        List.iter (report ~diagnose ~command) failed;
        Ok (List.length failed)

let counts each =
  let examples =
    List.fold_left
      (fun count (owner, _) ->
        if kind owner = Example then count + 1 else count)
      0 each
  in
  let describe n word =
    match n with
    | 0 -> []
    | 1 -> [ "1 " ^ word ]
    | _ -> [ Printf.sprintf "%d %ss" n word ]
  in
  String.concat ", "
    (describe examples "example" @ describe (List.length each - examples) "test")

(* Keep the familiar reports for programs with only doc examples. *)
let examples_only ~what ~failed total =
  match (failed, total) with
  | 0, 1 ->
      Printf.printf "The example of %s is `True`\n" what;
      Ok ()
  | 0, _ ->
      Printf.printf "The %d examples of %s are `True`\n" total what;
      Ok ()
  | _, 1 -> Error (Printf.sprintf "the example of %s is not `True`" what)
  | 1, _ ->
      Error
        (Printf.sprintf "1 of the %d examples of %s is not `True`" total what)
  | _ ->
      Error
        (Printf.sprintf "%d of the %d examples of %s are not `True`" failed
           total what)

let run file library mode filter only : (unit, string) result =
  let standard = Standard_library.modules in
  (* Check every case before selecting any. In particular a filter must not
     hide a type error. Neither listing nor checking starts Node.js. *)
  let prepare program =
    let* () = Docs.Reference.no_examples_in_a_script program in
    let pages =
      if library then Docs.Reference.of_library else Docs.Reference.of_program
    in
    let* examples =
      Docs.Reference.check_examples ~library:standard program (pages program)
    in
    let* tests = check_tests ~standard:library program in
    let all = examples @ tests in
    let selected = select ~filter ~only all in
    let* compiled =
      match (mode, selected) with
      | Run, _ :: _ ->
          Result.map Option.some
            (Backend.Codegen.generate_tests program selected)
      | _ -> Ok None
    in
    Ok (List.length (cases all), cases selected, compiled)
  in
  let* what, command, (prepared, diagnose) =
    match (file, library) with
    | Some _, true ->
        Error "--library tests the standard library, and takes no file"
    | None, false ->
        Error
          "name the file of the program to test, or write --library for the \
           standard library"
    | None, true -> (
        match
          Result.bind
            (Docs.Reference.library_for_tests ~library:standard)
            prepare
        with
        | Ok prepared ->
            Ok ("the standard library", "--library", (prepared, Cli.report))
        | Error diagnostic ->
            Cli.report diagnostic;
            Error "could not compile the standard library")
    | Some file, false ->
        let* prepared = Cli.compile_tests ~emit:prepare file in
        Ok (file, Filename.quote file, prepared)
  in
  let total, each, compiled = prepared in
  let omitted = total - List.length each in
  let note =
    if omitted = 0 then "" else Printf.sprintf "; %d not selected" omitted
  in
  match (each, mode, compiled) with
  | [], _, _ when filter <> None || only <> None ->
      Error "no tests or examples match; use --list to see their names"
  | [], _, _ ->
      Printf.printf "%s has no tests or examples to run\n" what;
      Ok ()
  | _, List_cases, _ ->
      List.iter
        (fun (owner, case) ->
          Printf.printf "%s  (%s)\n" (identity owner case)
            (Common.Location.to_string case.written_at))
        each;
      Ok ()
  | _, Check, _ ->
      Printf.printf "Checked %s%s\n" (counts each) note;
      Ok ()
  | _, Run, Some compiled ->
      let* failed = execute ~diagnose ~command each compiled in
      if
        omitted = 0
        && List.for_all (fun (owner, _) -> kind owner = Example) each
      then examples_only ~what ~failed total
      else if failed = 0 then (
        Printf.printf "%s passed%s\n" (counts each) note;
        Ok ())
      else Error (Printf.sprintf "%d failed (%s%s)" failed (counts each) note)
  | _, Run, None -> invalid_arg "Cmd_test: no compiled tests"

let cmd =
  let doc = "Run the tests and doc examples of a program" in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Checks and runs every named test and documentation example in \
         $(i,FILE) and the modules reached by its ordinary imports. A test \
         sees the private names of its file. An example sees only the public \
         interface. Each is a pure expression that must give $(b,True).";
      `P
        "Write $(b,test \"name\" = expression) in a module or script. A \
         $(b,test import) brings a module into scope only for that file's \
         named tests.";
      `P
        "Reports failures at the expression that decided the result, with both \
         sides of a comparison. Runs with Node.js, without invoking a command \
         in main or granting any host operations.";
      `P
        "Selection never skips type checking. A selection that matches nothing \
         is an error.";
    ]
  in
  let info = Cmd.info "test" ~doc ~man in
  let file =
    let doc = "The Midnite source file ($(b,.nite)) of a module or script." in
    Arg.(value & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)
  in
  let library =
    let doc = "Test the standard library instead of a file." in
    Arg.(value & flag & info [ "library" ] ~doc)
  in
  let mode =
    Arg.(
      value
      & vflag Run
          [
            ( List_cases,
              info [ "list" ]
                ~doc:"List the selected cases without running them." );
            ( Check,
              info [ "check" ]
                ~doc:
                  "Check the program, its tests and its examples without \
                   running them." );
          ])
  in
  let filter =
    let doc =
      "Select cases whose listed name contains $(i,TEXT), case sensitively."
    in
    Arg.(value & opt (some string) None & info [ "filter" ] ~docv:"TEXT" ~doc)
  in
  let only =
    let doc =
      "Select only named tests ($(b,test)) or documentation examples \
       ($(b,example))."
    in
    Arg.(
      value
      & opt (some (enum [ ("example", Example); ("test", Test) ])) None
      & info [ "kind" ] ~docv:"KIND" ~doc)
  in
  Cmd.make info Term.(const run $ file $ library $ mode $ filter $ only)
