open Cmdliner
open Frontend
open Semantics

let extension = Loader.extension

let source_file =
  let doc = "The Midnite source file ($(b,.mn))." in
  Arg.(required & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)

let write path source =
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel source)

let write_module ~directory name source =
  let path = Filename.concat directory name in
  let subdirectory = Filename.dirname path in
  if not (Sys.file_exists subdirectory) then Sys.mkdir subdirectory 0o777;
  write path source

let compile ?runs ~emit path =
  if not (Filename.check_suffix path extension) then
    Error (Printf.sprintf "%s is not a %s file" path extension)
  else
    (* The text of every file that is read, by its path: a diagnostic shows a
       line of the file it is about, which is not always the entry. *)
    let sources = Hashtbl.create 8 in
    let read path =
      match In_channel.with_open_bin path In_channel.input_all with
      | exception Sys_error message -> Error message
      | source ->
          Hashtbl.replace sources path source;
          Ok source
    in
    let list directory =
      match Sys.readdir directory with
      | exception Sys_error _ -> []
      | names -> Array.to_list names
    in
    match read path with
    | Error message -> Error message
    | Ok source -> (
        let ( let* ) = Result.bind in
        let library = Standard_library.modules in
        let output =
          let* files =
            Loader.load ~library ~files:{ read; list } ~path ~source
          in
          let* program = Type_checker.check_program ?runs ~library files in
          emit program
        in
        match output with
        | Ok output -> Ok output
        | Error diagnostic ->
            let about = diagnostic.location.filename in
            let source =
              match Hashtbl.find_opt sources about with
              | Some source -> source
              | None ->
                  Option.value
                    (Loader.standard_source ~library about)
                    ~default:source
            in
            prerr_string (Common.Diagnostics.render ~source diagnostic);
            prerr_newline ();
            Error (Printf.sprintf "could not compile %s" path))
