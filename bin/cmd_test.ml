open Cmdliner
open Semantics
open Test_plan

let ( let* ) = Result.bind

type kind = Test | Predicate | Equality
type failure = { message : string; details : string }
type outcome = Passed | Failed of failure

let failed ?(details = "") message = Some (Failed { message; details })

let difference kind first second where =
  match kind with
  | Test ->
      failed "the values differ"
        ~details:
          (Printf.sprintf "%sexpected: %s\nactual:   %s\n\n" where second first)
  | Equality ->
      failed "this example is `False`"
        ~details:
          (Printf.sprintf "%sleft:  %s\nright: %s\n\n" where first second)
  | Predicate -> None

let outcome kind = function
  | [ "pass" ] -> Some Passed
  | [ "stopped"; why ] ->
      let which = match kind with Test -> "test" | _ -> "example" in
      failed ("this " ^ which ^ " stops the program: " ^ why)
  | [ "fail"; message ] when kind = Test ->
      failed ("this test failed: " ^ message)
  | [ "false" ] when kind = Predicate -> failed "this example is `False`"
  | [ "different"; first; second ] -> difference kind first second ""
  | [ "different"; first; second; path ] ->
      difference kind first second ("difference at " ^ path ^ "\n")
  | _ -> None

(* A successful exit alone doesn't say that a single case ran. Require a
   complete, ordered report before attributing any result to a source line. *)
let failures ~kind cases input =
  let rec read index failed =
    match In_channel.input_line input with
    | Some "" when index = Array.length cases -> Some (List.rev failed)
    | Some line when index < Array.length cases -> (
        match String.split_on_char '\t' line with
        | number :: fields
          when number = string_of_int index && not (List.mem "" fields) -> (
            let case = cases.(index) in
            match outcome (kind case) fields with
            | Some Passed -> read (index + 1) failed
            | Some (Failed failure) ->
                read (index + 1) ((case, failure) :: failed)
            | None -> None)
        | _ -> None)
    | _ -> None
  in
  read 0 []

let report location { message; details } =
  Cli.report { location; message; related = []; hint = None };
  prerr_string details

let report_test (test : Checked.test) failure =
  let id = Checked.test_id test in
  Printf.eprintf "FAIL  %s\n\n" id;
  report test.written_at failure;
  Printf.eprintf "Run again:\n  midnite test --exact %s %s\n\n" id
    (Filename.quote test.written_at.filename)

let report_example (example : Checked.example) = report example.written_at

(* The runner numbers results from zero within each batch. Keep the cases
   in the same order without retaining the program that produced them. *)
type 'a batch = { cases : 'a array; compiled : Javascript.Runner.checks }

let prepare_suite program tests =
  let compiled = Javascript.Runner.generate_tests program tests in
  { cases = Array.of_list tests; compiled }

let prepare_examples program groups =
  let compiled = Javascript.Runner.generate_examples program groups in
  let cases =
    List.concat_map (fun (group : Checked.examples) -> group.each) groups
    |> Array.of_list
  in
  { cases; compiled }

(* A suite and a batch of examples have different kinds of cases. Keep the
   reader that knows those cases with the code that will report them. *)
type job = {
  what : string;
  checks : Javascript.Runner.checks;
  read : In_channel.t -> (unit -> unit) option;
}

let job ~kind ~what ~report ~finish { cases; compiled } =
  let read input =
    Option.map
      (fun failed () ->
        List.iter (fun (case, failure) -> report case failure) failed;
        flush stderr;
        finish (Array.length cases) (List.length failed))
      (failures ~kind cases input)
  in
  { what; checks = compiled; read }

(* Release a complete report as soon as it arrives, except for the last:
   that one also needs a clean end of output and a successful exit. *)
let read_group jobs input =
  let invalid job =
    (* Drain the pipe rather than breaking it while the child is writing. *)
    In_channel.fold_lines (fun () _ -> ()) () input;
    (job.what, None)
  in
  let rec next index = function
    | [] -> assert false
    | job :: rest -> (
        if In_channel.input_line input <> Some ("batch\t" ^ string_of_int index)
        then invalid job
        else
          match job.read input with
          | None -> invalid job
          | Some report when rest = [] ->
              if In_channel.input_line input = None then (job.what, Some report)
              else invalid job
          | Some report ->
              report ();
              next (index + 1) rest)
  in
  next 0 jobs

let run_group jobs =
  let checks = List.map (fun job -> job.checks) jobs in
  let* status, (what, report) = Node.run_checks checks (read_group jobs) in
  match (status, report) with
  | 130, _ -> exit 130
  | 0, Some report -> Ok (report ())
  | 0, None -> Error ("incomplete or invalid report from the runner for " ^ what)
  | status, _ ->
      Error (Printf.sprintf "could not run %s (exit code %d)" what status)

let run_all jobs =
  (* Bound how many independent module graphs we write to disk at once. *)
  let limit = 16 in
  let rec groups = function
    | [] -> Ok ()
    | remaining ->
        let* () = run_group (List.take limit remaining) in
        groups (List.drop limit remaining)
  in
  match List.find_map (fun job -> Cli.one_file job.checks.modules) jobs with
  | Some message -> Error message
  | None -> groups jobs

let count n item = Printf.sprintf "%d %s%s" n item (if n = 1 then "" else "s")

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
  let tests = ref (0, 0) and docs = ref (0, 0) in
  let add counts cases failures =
    let total, failed = !counts in
    counts := (total + cases, failed + failures)
  in
  let suite (batch : Checked.test batch) =
    let what = batch.cases.(0).suite in
    let finish cases failed =
      add tests cases failed;
      if verbose then
        Printf.printf "%s  %s  %s\n%!"
          (if failed = 0 then "PASS" else "FAIL")
          what (count cases "test")
    in
    job ~kind:(fun _ -> Test) ~what ~report:report_test ~finish batch
  in
  let examples =
    let kind (example : Checked.example) =
      match example.check with
      | Is_true _ -> Predicate
      | Are_equal _ -> Equality
    in
    job ~kind ~what:"the documentation examples" ~report:report_example
      ~finish:(add docs)
  in
  let* () =
    run_all (List.map suite plan.suites @ List.map examples plan.examples)
  in
  let tests = !tests and docs = !docs in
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
  let* names =
    match (filter, exact) with
    | Some _, Some _ -> Error "use either --filter or --exact, not both"
    | _
      when (examples || library)
           && (list_only || filter <> None || exact <> None) ->
        Error
          "--filter, --exact and --list select named tests, not documentation \
           examples"
    | Some text, None -> Ok (Contains text)
    | None, Some id -> Ok (Exact id)
    | None, None -> Ok Every
  in
  let no_tests () =
    match names with
    | Contains text -> Error (Printf.sprintf "no test name contains `%s`" text)
    | Exact id ->
        Error
          (Printf.sprintf
             "there is no test named `%s`; use --list to see full test names" id)
    | Every ->
        Error
          "no tests found; put a module such as `CounterTest` in \
           `test/CounterTest.nite`"
  in
  let target = Option.value path ~default:"." in
  if list_only then
    let* ids = list_tests names target in
    if ids = [] then no_tests () else Ok (List.iter print_endline ids)
  else
    let* plan =
      match (path, library) with
      | Some _, true ->
          Error
            "--library runs the examples of the standard library, and takes no \
             file"
      | None, true -> Test_plan.library ~prepare_examples
      | _, false ->
          let selection =
            match names with
            | Every -> if examples then Examples else All
            | _ -> Named names
          in
          discover ~prepare_suite ~prepare_examples selection target
    in
    if plan.suites = [] && names <> Every then no_tests ()
    else if plan.suites = [] && plan.examples = [] && plan.single = None then
      Error
        (if examples then "no documentation examples found"
         else
           "no tests or documentation examples found; put a module such as \
            `CounterTest` in `test/CounterTest.nite`")
    else execute ~verbose plan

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
        "Each $(b,*Test.nite) module in the test tree lists at least one test \
         in its header. Each value listed directly must be a test: a pure \
         function taking no arguments and returning a $(b,Test.Check) of a \
         concrete type. A suite can also expose its own types. Tests can \
         import application modules and test helpers, but application modules \
         cannot import test helpers.";
      `P
        "Select a suite, a subtree or a project by path. A source file also \
         selects the companion suites of the modules it reaches. A name filter \
         selects just named tests, not examples. An exact name selects a suite \
         by path; a substring searches suite headers. Each matching suite is \
         checked in full, as is any file named on the command line.";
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
      "Select tests whose full name contains $(i,NAME), case-sensitively."
  in
  let exact =
    name_filter "exact"
      "Select the test with the full name $(i,NAME) shown by $(b,--list)."
  in
  let list_only =
    flag "list"
      "Check and list matching tests without generating or running JavaScript."
  in
  let verbose = flag "verbose" "Show the result of each suite." in
  Cmd.make info
    Term.(
      const run $ path $ library $ examples $ filter $ exact $ list_only
      $ verbose)
