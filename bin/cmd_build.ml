open Cmdliner

let run file output : (unit, string) result =
  match Cli.compile ~emit:Backend.Codegen.generate_program file with
  | Error message -> Error message
  | Ok (compiled : Backend.Codegen.compiled) -> (
      let target =
        match output with
        | Some target -> target
        | None -> Filename.remove_extension file ^ ".mjs"
      in
      (* Every module of the program goes beside the entry under its own
         name. A file system that ignores case would take two names that
         differ only in case for one file. *)
      let directory = Filename.dirname target in
      let same_file name =
        String.lowercase_ascii name
        = String.lowercase_ascii (Filename.basename target)
      in
      match
        List.find_opt (fun (name, _) -> same_file name) compiled.modules
      with
      | Some (name, _) ->
          Error
            (Printf.sprintf
               "%s is where the module `%s` of this program goes; choose \
                another name with -o"
               target
               (Filename.remove_extension name))
      | None -> (
          match
            List.iter
              (fun (name, javascript) ->
                Cli.write (Filename.concat directory name) javascript)
              compiled.modules;
            Cli.write target compiled.entry
          with
          | exception Sys_error message -> Error message
          | () ->
              Printf.printf "Compiled %s to %s\n" file target;
              Ok ()))

let cmd =
  let doc = "Compile a program to JavaScript modules" in
  let info = Cmd.info "build" ~doc in

  let output =
    let doc =
      "Where to write the JavaScript module of $(i,FILE). Defaults to \
       $(i,FILE) with its extension replaced by $(b,.mjs). Every module that \
       $(i,FILE) imports is written into the same directory, under its own \
       name."
    in
    Arg.(
      value & opt (some string) None & info [ "o"; "output" ] ~docv:"PATH" ~doc)
  in

  Cmd.make info Term.(const run $ Cli.source_file $ output)
