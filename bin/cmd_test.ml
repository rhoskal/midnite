open Cmdliner

let run () : (unit, string) result =
  print_endline "test command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Run project tests" in
  let info = Cmd.info "test" ~doc in

  Cmd.make info Term.(const run $ const ())
