open Cmdliner

(* The files that the run writes beside the modules of the program. A module
   is named after a Midnite module, which has no dash in its name, so none of
   these can be taken for one, whatever the file system makes of case. *)
let entry_file = "midnite-entry.mjs"
let runner_file = "midnite-runner.mjs"
let launcher_file = "midnite-launcher.mjs"

let run file read write : (unit, string) result =
  let ( let* ) = Result.bind in
  let emit program =
    let* compiled, runner =
      Backend.Codegen.generate_run ~entry:entry_file program
    in
    (* Only open grants for groups the selected action can reach. *)
    let grants group paths =
      match program.action with
      | Some action when List.mem_assoc group action.requires -> paths
      | _ -> []
    in
    Ok (compiled, runner, grants "File.Read" read, grants "File.Write" write)
  in
  let* compiled, runner, allow_read, allow_write =
    Cli.compile ~runs:true ~emit file
  in
  match Cli.one_file compiled.modules with
  | Some message -> Error message
  | None -> (
      let* status, _ =
        Cli.run_node ~allow_read ~allow_write
          ((entry_file, compiled.entry)
          :: (runner_file, runner)
          :: (launcher_file, Backend.Codegen.launcher)
          :: compiled.modules)
          [ launcher_file; runner_file ]
      in
      match status with
      | 0 -> Ok ()
      | 130 -> exit 130
      | status when status = Backend.Codegen.application_failure ->
          (* The application has reported its own failure. Returning an
             [Error] would add a message and give Cmdliner's status 123. *)
          exit 1
      | status ->
          Error (Printf.sprintf "the program exited with code %d" status))

let cmd =
  let doc =
    "Run the command-line program in $(b,main) or print its value with Node.js"
  in
  let exits =
    Cmd.Exit.(
      info 1 ~doc:"The program returned $(b,Cli.Failure)."
      :: info 130 ~doc:"The program was interrupted."
      :: defaults)
  in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Run the selected command-line program or print its main value. File \
         access is denied by default. Paths are relative to the working \
         directory. A directory grants its tree, a file just its name. No \
         symbolic links are followed.";
      `P
        "These grants govern the program's $(b,File) operations, not the \
         compiler, Node.js or standard streams. They are not a sandbox for \
         untrusted code.";
    ]
  in
  let info = Cmd.info "run" ~doc ~exits ~man in
  let grant name doc =
    let parser path =
      if path = "" then Error "expected a non-empty path"
      else if not (String.is_valid_utf_8 path) then
        Error "expected a UTF-8 path"
      else Ok path
    in
    let permission = Arg.Conv.of_conv ~parser Arg.path in
    Arg.(value & opt_all permission [] & info [ name ] ~docv:"PATH" ~doc)
  in
  let read =
    grant "allow-read"
      "Allow reading a file or listing and reading a directory tree. Repeat \
       for more paths. Does not allow writes. No paths by default."
  and write =
    grant "allow-write"
      "Allow creating or overwriting a file, or files in a directory tree. \
       Repeat for more paths. Does not allow reads. No paths by default."
  in
  Cmd.make info Term.(const run $ Cli.source_file $ read $ write)
