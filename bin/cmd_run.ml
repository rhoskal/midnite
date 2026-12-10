open Cmdliner

let run () : (unit, string) result =
  print_endline "run command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Execute a program" in
  let info = Cmd.info "run" ~doc in

  Cmd.make info Term.(const run $ const ())
