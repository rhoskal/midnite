open Cmdliner
open Semantics

(* The files that the run writes beside the modules of the program. A module
   is named after a Midnite module, which has no dash in its name, so neither
   of these can be taken for one, whatever the file system makes of case. *)
let runner_file = "midnite-runner.mjs"
let launcher_file = "midnite-launcher.mjs"

(* What the runner says of an example that is not [True]. *)
type outcome =
  | False of (string * string) option
      (** It is [False], with its two sides as they are written if it is an
          [==]. *)
  | Stopped of string  (** It stops the program, with why. *)

(* A line of the runner: the number of an example among all of them, and what
   happened to it. {!Backend.Codegen.generate_examples} says what a line is. *)
let outcome line =
  let numbered index outcome =
    Option.map (fun index -> (index, outcome)) (int_of_string_opt index)
  in
  match String.split_on_char '\t' line with
  | [ index; "false" ] -> numbered index (False None)
  | [ index; "false"; left; right ] ->
      numbered index (False (Some (left, right)))
  | [ index; "stopped"; message ] -> numbered index (Stopped message)
  | _ -> None

(* Say that an example is not [True], where it is written. *)
let report (example : Type_checker.example) outcome =
  let message, sides =
    match outcome with
    | False sides -> ("this example is `False`", sides)
    | Stopped message -> ("this example stops the program: " ^ message, None)
  in
  Cli.report { location = example.written_at; message; hint = None };
  Option.iter
    (fun (left, right) -> Printf.eprintf "left:  %s\nright: %s\n\n" left right)
    sides

(* Run the examples of [what], which have been checked and compiled, and say
   which of them is not [True]. *)
let run_examples ~what
    ( (examples : Type_checker.examples list),
      (compiled : Backend.Codegen.examples) ) =
  let each =
    List.concat_map
      (fun (examples : Type_checker.examples) -> examples.each)
      examples
  in
  match (each, Cli.one_file compiled.modules) with
  | [], _ ->
      Printf.printf "%s has no examples to run\n" what;
      Ok ()
  | _, Some message -> Error message
  | _, None -> (
      match
        Cli.run_node ~capture:true
          ((runner_file, compiled.runner)
          :: (launcher_file, Backend.Codegen.launcher)
          :: compiled.modules)
          [ launcher_file; runner_file ]
      with
      | Error message -> Error message
      | Ok (status, _) when status <> 0 ->
          Error (Printf.sprintf "the examples exited with code %d" status)
      | Ok (_, said) -> (
          let lines =
            List.filter
              (fun line -> line <> "")
              (String.split_on_char '\n' said)
          in
          (* Each line with the example that it is about. *)
          let outcomes =
            List.map
              (fun line ->
                Option.bind (outcome line) (fun (index, outcome) ->
                    Option.map
                      (fun example -> (example, outcome))
                      (List.nth_opt each index)))
              lines
          in
          if List.mem None outcomes then
            Error "the examples wrote something that is no report of one"
          else
            let total = List.length each in
            let failed = List.filter_map Fun.id outcomes in
            List.iter (fun (example, outcome) -> report example outcome) failed;
            match (failed, total) with
            | [], 1 ->
                Printf.printf "The example of %s is `True`\n" what;
                Ok ()
            | [], _ ->
                Printf.printf "The %d examples of %s are `True`\n" total what;
                Ok ()
            | _, 1 ->
                Error (Printf.sprintf "the example of %s is not `True`" what)
            | [ _ ], _ ->
                Error
                  (Printf.sprintf "1 of the %d examples of %s is not `True`"
                     total what)
            | _ ->
                Error
                  (Printf.sprintf "%d of the %d examples of %s are not `True`"
                     (List.length failed) total what)))

let run file library : (unit, string) result =
  let ( let* ) = Result.bind in
  let standard = Standard_library.modules in
  (* The examples on [pages], which are pages of [program], once each has
     passed the type checker, and the ES modules that run them. *)
  let compiled program pages =
    let* examples =
      Docs.Reference.check_examples ~library:standard program pages
    in
    let* compiled = Backend.Codegen.generate_examples program examples in
    Ok (examples, compiled)
  in
  match (file, library) with
  | Some _, true ->
      Error
        "--library runs the examples of the standard library, and takes no file"
  | None, false ->
      Error
        "name the file of the program whose examples to run, or write \
         --library for the standard library"
  | None, true -> (
      match
        let* program = Docs.Reference.library_program ~library:standard in
        compiled program (Docs.Reference.of_library program)
      with
      | Ok compiled -> run_examples ~what:"the standard library" compiled
      | Error diagnostic ->
          (* A mistake in the library is one in the compiler. *)
          Cli.report diagnostic;
          Error "could not compile the standard library")
  | Some file, false ->
      let* compiled =
        Cli.compile
          ~emit:(fun program ->
            let* () = Docs.Reference.no_examples_in_a_script program in
            compiled program (Docs.Reference.of_program program))
          file
      in
      run_examples ~what:file compiled

let cmd =
  let doc = "Run the examples in the doc comments of a program" in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Runs every example in the doc comments of the module in $(i,FILE) and \
         of every module of the program that it reaches through its imports, \
         with Node.js. An example is a line of a code block that says nothing \
         about what it holds, and it has to be $(b,True). One that is not is \
         reported where it is written, with its two sides if it is an $(b,==).";
      `P
        "With $(b,--library) and no $(i,FILE), runs the examples of the \
         standard library that this compiler has.";
    ]
  in
  let info = Cmd.info "test" ~doc ~man in

  let file =
    let doc =
      "The Midnite source file ($(b,.nite)) of a module or of a script. A \
       script has no examples of its own, and those of the modules that it \
       imports are run."
    in
    Arg.(value & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)
  in
  let library =
    let doc = "Run the examples of the standard library instead of a file's." in
    Arg.(value & flag & info [ "library" ] ~doc)
  in

  Cmd.make info Term.(const run $ file $ library)
