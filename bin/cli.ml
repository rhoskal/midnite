open Cmdliner
open Frontend
open Semantics

let extension = ".mn"

let source_file =
  let doc = "The Midnite source file ($(b,.mn))." in
  Arg.(required & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)

let compile ~emit path =
  if not (Filename.check_suffix path extension) then
    Error (Printf.sprintf "%s is not a %s file" path extension)
  else
    match In_channel.with_open_bin path In_channel.input_all with
    | exception Sys_error message -> Error message
    | source -> (
        let ( let* ) = Result.bind in
        let output =
          let* program = Parser.parse_program ~filename:path source in
          let* checked = Type_checker.check program in
          emit checked
        in
        match output with
        | Ok output -> Ok output
        | Error diagnostic ->
            prerr_string (Common.Diagnostics.render ~source diagnostic);
            prerr_newline ();
            Error (Printf.sprintf "could not compile %s" path))
