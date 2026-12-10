open Cmdliner

let run () : (unit, string) result =
  print_endline "lint command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Lint source code" in
  let info = Cmd.info "lint" ~doc in

  Cmd.make info Term.(const run $ const ())
