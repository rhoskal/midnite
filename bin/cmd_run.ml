open Cmdliner

(* The exit code a shell reports when it cannot find the command. *)
let command_not_found = 127

let run file : (unit, string) result =
  match Cli.compile ~emit:Backend.Codegen.generate_runnable file with
  | Error message -> Error message
  | Ok javascript -> (
      let script = Filename.temp_file "midnite-" ".mjs" in
      let launcher = Filename.temp_file "midnite-run-" ".mjs" in
      let write path source =
        Out_channel.with_open_bin path (fun channel ->
            Out_channel.output_string channel source)
      in
      let status =
        Fun.protect
          ~finally:(fun () ->
            Sys.remove script;
            Sys.remove launcher)
          (fun () ->
            write script javascript;
            write launcher Backend.Codegen.launcher;
            flush stdout;
            Sys.command (Filename.quote_command "node" [ launcher; script ]))
      in
      match status with
      | 0 -> Ok ()
      | status when status = command_not_found ->
          Error "could not run `node`; is Node.js installed and on your PATH?"
      | status ->
          Error (Printf.sprintf "the program exited with code %d" status))

let cmd =
  let doc = "Compile a program and run it with Node.js, printing $(b,main)" in
  let info = Cmd.info "run" ~doc in

  Cmd.make info Term.(const run $ Cli.source_file)
