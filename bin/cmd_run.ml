open Cmdliner

(* The exit code a shell reports when it cannot find the command. *)
let command_not_found = 127

(* The files that the run writes beside the modules of the program. A module
   is named after a Midnite module, which has no dash in its name, so none of
   these can be taken for one, whatever the file system makes of case. *)
let entry_file = "midnite-entry.mjs"
let runner_file = "midnite-runner.mjs"
let launcher_file = "midnite-launcher.mjs"

let run file : (unit, string) result =
  let emit program =
    Result.map
      (fun compiled ->
        (compiled, Backend.Codegen.runner ~entry:entry_file program))
      (Backend.Codegen.generate_program program)
  in
  match Cli.compile ~runs:true ~emit file with
  | Error message -> Error message
  | Ok ((compiled : Backend.Codegen.compiled), runner) -> (
      match Cli.one_file compiled.modules with
      | Some message -> Error message
      | None -> (
          match
            let directory = Filename.temp_dir "midnite-" "" in
            let files =
              (entry_file, compiled.entry)
              :: (runner_file, runner)
              :: (launcher_file, Backend.Codegen.launcher)
              :: compiled.modules
            in
            let path name = Filename.concat directory name in
            (* A module with a dotted name is in directories, and the modules
               of the standard library are one directory down. *)
            let directories =
              List.map path (Cli.module_directories (List.map fst files))
            in
            Fun.protect
              ~finally:(fun () ->
                List.iter
                  (fun (name, _) ->
                    if Sys.file_exists (path name) then Sys.remove (path name))
                  files;
                List.iter
                  (fun made -> if Sys.file_exists made then Sys.rmdir made)
                  directories;
                Sys.rmdir directory)
              (fun () ->
                List.iter
                  (fun (name, source) ->
                    Cli.write_module ~directory name source)
                  files;
                flush stdout;
                Sys.command
                  (Filename.quote_command "node"
                     [ path launcher_file; path runner_file ]))
          with
          | exception Sys_error message -> Error message
          | 0 -> Ok ()
          | status when status = command_not_found ->
              Error
                "could not run `node`; is Node.js installed and on your PATH?"
          | status ->
              Error (Printf.sprintf "the program exited with code %d" status)))

let cmd =
  let doc = "Compile a program and run it with Node.js, printing $(b,main)" in
  let info = Cmd.info "run" ~doc in

  Cmd.make info Term.(const run $ Cli.source_file)
