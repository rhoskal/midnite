open Cmdliner

(* The files that the run writes beside the modules of the program. A module
   is named after a Midnite module, which has no dash in its name, so none of
   these can be taken for one, whatever the file system makes of case. *)
let entry_file = "midnite-entry.mjs"
let runner_file = "midnite-runner.mjs"
let launcher_file = "midnite-launcher.mjs"

let run file : (unit, string) result =
  let emit = Backend.Codegen.generate_run ~entry:entry_file in
  match Cli.compile ~runs:true ~emit file with
  | Error message -> Error message
  | Ok ((compiled : Backend.Codegen.compiled), runner) -> (
      match Cli.one_file compiled.modules with
      | Some message -> Error message
      | None -> (
          match
            Cli.run_node
              ((entry_file, compiled.entry)
              :: (runner_file, runner)
              :: (launcher_file, Backend.Codegen.launcher)
              :: compiled.modules)
              [ launcher_file; runner_file ]
          with
          | Error message -> Error message
          | Ok (0, _) -> Ok ()
          | Ok (status, _) when status = Backend.Codegen.application_failure ->
              (* The application has reported its own failure. Returning an
                 [Error] would add a message and give Cmdliner's status 123. *)
              exit 1
          | Ok (status, _) ->
              Error (Printf.sprintf "the program exited with code %d" status)))

let cmd =
  let doc =
    "Run the command-line program in $(b,main) or print its value with Node.js"
  in
  let info = Cmd.info "run" ~doc in

  Cmd.make info Term.(const run $ Cli.source_file)
