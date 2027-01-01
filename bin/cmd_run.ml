open Cmdliner

(* The dash keeps the entry distinct from every imported module. *)
let entry_file = "midnite-entry.mjs"

let run file read write env listen args : (unit, string) result =
  let ( let* ) = Result.bind in
  let emit (context : Semantics.Type_checker.context) =
    let program = context.program in
    let* compiled, runner =
      Javascript.Codegen.generate_run ~entry:entry_file program
    in
    let required =
      match program.action with Some action -> action.requires | None -> []
    in
    Ok (compiled, runner, required)
  in
  let* compiled, runner, required = Cli.compile ~runs:true ~emit file in
  (* Only supply inputs for groups the selected action can reach. *)
  let inputs groups supplied =
    if List.exists (fun group -> List.mem_assoc group required) groups then
      supplied
    else []
  in
  match Cli.one_file compiled.modules with
  | Some message -> Error message
  | None -> (
      let* status =
        Cli.run_node
          ~allow_read:(inputs [ "File.Inspect"; "File.Read" ] read)
          ~allow_write:
            (inputs [ "File.Write"; "File.Create"; "File.Publish" ] write)
          ~allow_env:(inputs [ "Env.Read" ] env)
          ?allow_listen:
            (if List.mem_assoc "Http.Server.Listen" required then Some listen
             else None)
          ~argv:(inputs [ "Cli.Arguments" ] args)
          ~runner
          ((entry_file, compiled.entry) :: compiled.modules)
      in
      match status with
      | 0 -> Ok ()
      | 130 -> exit 130
      | status when status = Javascript.Codegen.application_failure ->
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
        "Run the selected command-line program or print its main value. Use \
         $(b,--) before the program's arguments to pass options to it rather \
         than to $(b,midnite run).";
      `P
        "File access, environment access and listening are denied by default. \
         Paths are relative to the working directory. A directory grants its \
         tree, a file just its name. No symbolic links are followed. \
         Environment grants are for exact names.";
      `P
        "These grants govern the program's $(b,File), $(b,Env) and \
         $(b,Http.Server) operations, not the compiler, Node.js or standard \
         streams. They are not a sandbox for untrusted code.";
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
      "Allow inspecting and reading a file, or inspecting, listing and reading \
       a directory tree. Repeat for more paths. Does not allow writes. No \
       paths by default."
  and write =
    grant "allow-write"
      "Allow creating, publishing or overwriting a file, or files in a \
       directory tree. Repeat for more paths. Does not allow reads. No paths \
       by default."
  in
  let allow_env =
    let doc =
      "Allow reading one environment variable. Repeat for more names."
    in
    let parser name =
      if
        name = "" || String.contains name '='
        || not (String.is_valid_utf_8 name)
      then Error "expected a non-empty UTF-8 name without '='"
      else Ok name
    in
    let name = Arg.Conv.of_conv ~parser Arg.string in
    Arg.(value & opt_all name [] & info [ "allow-env" ] ~docv:"NAME" ~doc)
  in
  let allow_listen =
    let doc =
      "Allow listening on one exact IPv4 address and port, e.g. \
       127.0.0.1:8080. Only 127.0.0.1:0 allows a port chosen by the OS. Repeat \
       for more endpoints."
    in
    let parser text =
      match Host.Endpoint.parse text with
      | Some endpoint -> Ok endpoint
      | None -> Error "expected an IPv4 address and port such as 127.0.0.1:8080"
    in
    let pp fmt endpoint =
      Format.pp_print_string fmt (Host.Endpoint.to_string endpoint)
    in
    let endpoint = Arg.Conv.make ~docv:"IP:PORT" ~parser ~pp () in
    Arg.(value & opt_all endpoint [] & info [ "allow-listen" ] ~doc)
  in
  let args =
    let doc =
      "An argument for the program, available through $(b,Cli.arguments)."
    in
    let parser text =
      if String.is_valid_utf_8 text then Ok text
      else Error "expected UTF-8 text"
    in
    let argument = Arg.Conv.of_conv ~parser Arg.string in
    Arg.(value & pos_right 0 argument [] & info [] ~docv:"ARG" ~doc)
  in
  Cmd.make info
    Term.(
      const run $ Cli.source_file $ read $ write $ allow_env $ allow_listen
      $ args)
