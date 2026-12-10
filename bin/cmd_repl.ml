open Cmdliner
open Frontend

let run () : (unit, string) result =
  Repl.run ();
  Ok ()

let cmd =
  let doc = "Start interactive shell (REPL)" in
  let info = Cmd.info "repl" ~doc in

  Cmd.make info Term.(const run $ const ())
