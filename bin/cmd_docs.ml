open Cmdliner

let run () : (unit, string) result =
  print_endline "docs command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Generate documentation" in
  let info = Cmd.info "docs" ~doc in

  Cmd.make info Term.(const run $ const ())
