open Cmdliner

let run file : (unit, string) result =
  (* The declarations of the file that the command names, and of no other. *)
  let emit (context : Semantics.Type_checker.context) =
    Ok (String.concat "\n" (Semantics.Signatures.file context.program.entry))
  in
  match Cli.compile ~emit file with
  | Error message -> Error message
  | Ok signatures ->
      print_endline signatures;
      Ok ()

let cmd =
  let doc =
    "Type check a program and print the type of every top-level declaration"
  in
  let info = Cmd.info "check" ~doc in

  Cmd.make info Term.(const run $ Cli.source_file)
