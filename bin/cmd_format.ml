open Cmdliner

let run () : (unit, string) result =
  print_endline "fmt command - not implemented yet";
  Ok ()

let cmd =
  let doc = "Format source code file or directory" in
  let info = Cmd.info "fmt" ~doc in

  Cmd.make info Term.(const run $ const ())
