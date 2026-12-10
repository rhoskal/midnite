open Cmdliner

let run () : (unit, string) result =
  print_endline "init command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Create a new project" in
  let info = Cmd.info "init" ~doc in

  Cmd.make info Term.(const run $ const ())
