open Cmdliner

let run file output : (unit, string) result =
  match Cli.compile ~emit:Backend.Codegen.generate file with
  | Error message -> Error message
  | Ok javascript -> (
      let target =
        match output with
        | Some target -> target
        | None -> Filename.remove_extension file ^ ".mjs"
      in
      match
        Out_channel.with_open_bin target (fun channel ->
            Out_channel.output_string channel javascript)
      with
      | exception Sys_error message -> Error message
      | () ->
          Printf.printf "Compiled %s to %s\n" file target;
          Ok ())

let cmd =
  let doc = "Compile a program to a JavaScript module" in
  let info = Cmd.info "build" ~doc in

  let output =
    let doc =
      "Where to write the JavaScript module. Defaults to $(i,FILE) with its \
       extension replaced by $(b,.mjs)."
    in
    Arg.(
      value & opt (some string) None & info [ "o"; "output" ] ~docv:"PATH" ~doc)
  in

  Cmd.make info Term.(const run $ Cli.source_file $ output)
