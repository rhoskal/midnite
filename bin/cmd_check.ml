open Cmdliner

let run file : (unit, string) result =
  let emit checked =
    Ok (String.concat "\n" (Semantics.Type_checker.signatures checked))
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
