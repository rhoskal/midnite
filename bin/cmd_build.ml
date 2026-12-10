open Cmdliner

let run () : (unit, string) result =
  print_endline "build command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Build the project" in
  let info = Cmd.info "build" ~doc in

  Cmd.make info Term.(const run $ const ())
