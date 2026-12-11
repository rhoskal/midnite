open Cmdliner

let run () : (unit, string) result =
  print_endline "repl command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Start interactive shell (REPL)" in
  let info = Cmd.info "repl" ~doc in

  Cmd.make info Term.(const run $ const ())
