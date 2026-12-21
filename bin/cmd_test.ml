open Cmdliner
open Semantics
open Test_plan

let ( let* ) = Result.bind

(* Each failure is one line with the case number first. The backend escapes
   strings, including a message supplied by a test, as Midnite literals. *)
let failure kind = function
  | [ "stopped"; why ] ->
      Some ("this " ^ kind ^ " stops the program: " ^ why, "")
  | [ "fail"; message ] when kind = "test" ->
      Some ("this test failed: " ^ message, "")
  | [ "different"; actual; expected ] when kind = "test" ->
      Some
        ( "the values differ",
          Printf.sprintf "expected: %s\nactual:   %s\n\n" expected actual )
  | [ "false" ] when kind = "example" -> Some ("this example is `False`", "")
  | [ "false"; left; right ] when kind = "example" ->
      Some
        ( "this example is `False`",
          Printf.sprintf "left:  %s\nright: %s\n\n" left right )
  | _ -> None

let report location (message, details) =
  Cli.report { location; message; hint = None };
  prerr_string details

let report_test (test : Type_checker.test) failure =
  let id = Type_checker.test_id test in
  Printf.eprintf "FAIL  %s\n\n" id;
  report test.written_at failure;
  Printf.eprintf "Run again:\n  midnite test --exact %s %s\n\n" id
    (Filename.quote test.written_at.filename)

let report_example (example : Type_checker.example) = report example.written_at

let run_batch ~kind ~what report { cases; compiled } =
  let* status, output =
    Cli.run_node ~capture:true ~runner:compiled.runner compiled.modules
  in
  if status = 130 then exit 130
  else if status <> 0 then
    Error (Printf.sprintf "could not run %s (exit code %d)" what status)
  else
    let invalid = Error ("invalid " ^ kind ^ " report from the runner") in
    let rec read previous count = function
      | [] | [ "" ] ->
          flush stderr;
          Ok count
      | line :: rest -> (
          match String.split_on_char '\t' line with
          | [] -> invalid
          | number :: parts -> (
              match (int_of_string_opt number, failure kind parts) with
              | Some index, Some outcome
                when index > previous && index < Array.length cases ->
                  report cases.(index) outcome;
                  read index (count + 1) rest
              | _ -> invalid))
    in
    read (-1) 0 (String.split_on_char '\n' output)

let count n item = Printf.sprintf "%d %s%s" n item (if n = 1 then "" else "s")

let run_all run batches =
  let rec loop total failed = function
    | [] -> Ok (total, failed)
    | batch :: rest ->
        let* errors = run batch in
        loop (total + Array.length batch.cases) (failed + errors) rest
  in
  loop 0 0 batches

(* Keep the familiar report for [test FILE] without a suite and [--library]. *)
let examples_only what (total, failed) =
  match (failed, total) with
  | 0, 0 -> Printf.printf "%s has no examples to run\n" what
  | 0, 1 -> Printf.printf "The example of %s is `True`\n" what
  | 0, _ -> Printf.printf "The %d examples of %s are `True`\n" total what
  | _, 1 -> Printf.eprintf "midnite: the example of %s is not `True`\n" what
  | _ ->
      Printf.eprintf "midnite: %d of the %d examples of %s %s not `True`\n"
        failed total what
        (if failed = 1 then "is" else "are")

let execute ~verbose plan =
  let suite (batch : Type_checker.test batch) =
    let what = batch.cases.(0).suite in
    let* failed = run_batch ~kind:"test" ~what report_test batch in
    if verbose then
      Printf.printf "%s  %s  %s\n%!"
        (if failed = 0 then "PASS" else "FAIL")
        what
        (count (Array.length batch.cases) "test");
    Ok failed
  in
  let examples =
    run_batch ~kind:"example" ~what:"the documentation examples" report_example
  in
  let rec check_files = function
    | [] -> Ok ()
    | batch :: rest -> (
        match Cli.one_file batch.compiled.modules with
        | None -> check_files rest
        | Some message -> Error message)
  in
  let* () = check_files plan.suites in
  let* () = check_files plan.examples in
  let* tests = run_all suite plan.suites in
  let* docs = run_all examples plan.examples in
  let summary item (total, failed) =
    if total > 0 then Printf.printf "%s passed\n" (count (total - failed) item);
    if failed > 0 then Printf.printf "%s failed\n" (count failed item)
  in
  (match (plan.single, tests) with
  | Some what, (0, _) -> examples_only what docs
  | _ ->
      summary "test" tests;
      summary "documentation example" docs);
  if snd tests + snd docs <> 0 then exit 1;
  Ok ()

let run path library examples filter exact list_only verbose =
  let* selection =
    match (filter, exact) with
    | Some _, Some _ -> Error "use either --filter or --exact, not both"
    | _
      when (examples || library)
           && (list_only || filter <> None || exact <> None) ->
        Error
          "--filter, --exact and --list select named tests, not documentation \
           examples"
    | Some affix, None -> Ok (Named (String.includes ~affix))
    | None, Some id -> Ok (Named (String.equal id))
    | None, None when list_only -> Ok (Named (fun _ -> true))
    | None, None -> Ok (if examples then Examples else All)
  in
  let* plan =
    match (path, library) with
    | Some _, true ->
        Error
          "--library runs the examples of the standard library, and takes no \
           file"
    | None, true -> Test_plan.library ()
    | _, false -> discover selection (Option.value path ~default:".")
  in
  match (plan.suites, filter, exact) with
  | [], Some text, _ -> Error (Printf.sprintf "no test name contains `%s`" text)
  | [], _, Some id -> Error (Printf.sprintf "there is no test named `%s`" id)
  | [], _, _ when list_only ->
      Error
        "no tests found; put a module such as `CounterTest` in \
         `test/CounterTest.nite`"
  | [], _, _ when plan.examples = [] && plan.single = None ->
      Error
        (if examples then "no documentation examples found"
         else
           "no tests or documentation examples found; put a module such as \
            `CounterTest` in `test/CounterTest.nite`")
  | _ when list_only ->
      List.iter
        (fun batch ->
          Array.iter
            (fun test -> print_endline (Type_checker.test_id test))
            batch.cases)
        plan.suites;
      Ok ()
  | _ -> execute ~verbose plan

let cmd =
  let doc = "Run tests and documentation examples" in
  let exits =
    Cmd.Exit.(
      info 1 ~doc:"A test or documentation example failed."
      :: info 130 ~doc:"Testing was interrupted."
      :: defaults)
  in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Runs the tests in $(b,test/) and executable documentation examples \
         with Node.js. By default the project is the current directory. Its \
         application modules are in $(b,src/) if that directory exists, \
         otherwise in the project directory.";
      `P
        "Each $(b,*Test.nite) module in the test tree exposes its tests: pure \
         functions taking no arguments and returning a $(b,Test.Check) of a \
         concrete type. Tests can import application modules and test helpers, \
         but application modules cannot import test helpers.";
      `P
        "Select a suite, a subtree or a project by path. A source file also \
         selects the companion suites of the modules it reaches. A name filter \
         selects just named tests, not examples.";
    ]
  in
  let info = Cmd.info "test" ~doc ~man ~exits in
  let path =
    let doc =
      "A project, a directory in its source or test tree, or a Midnite source \
       file."
    in
    Arg.(value & pos 0 (some file) None & info [] ~docv:"PATH" ~doc)
  in
  let flag name doc = Arg.(value & flag & info [ name ] ~doc) in
  let name_filter name doc =
    Arg.(value & opt (some string) None & info [ name ] ~docv:"NAME" ~doc)
  in
  let library =
    flag "library" "Run the examples of the embedded standard library instead."
  in
  let examples = flag "examples" "Run only documentation examples." in
  let filter =
    name_filter "filter"
      "Run tests whose full name contains $(i,NAME), case-sensitively."
  in
  let exact =
    name_filter "exact" "Run the test with the full name $(i,NAME)."
  in
  let list_only = flag "list" "List matching tests without running them." in
  let verbose = flag "verbose" "Show the result of each suite." in
  Cmd.make info
    Term.(
      const run $ path $ library $ examples $ filter $ exact $ list_only
      $ verbose)
