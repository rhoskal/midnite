open Cmdliner
open Frontend
open Semantics

let extension = Loader.extension

let source_file =
  let doc = "The Midnite source file ($(b,.nite))." in
  Arg.(required & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)

let rec make_directory path =
  if not (Sys.file_exists path) then begin
    make_directory (Filename.dirname path);
    Sys.mkdir path 0o777
  end

let write path source =
  make_directory (Filename.dirname path);
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel source)

let write_module ~directory name source =
  write (Filename.concat directory name) source

let rec directories_of name =
  match Filename.dirname name with
  | "." -> []
  | directory -> directory :: directories_of directory

let module_directories names =
  List.concat_map directories_of names
  |> List.sort_uniq String.compare
  |> List.sort (fun one other ->
      Int.compare (String.length other) (String.length one))

let one_file modules =
  let in_library name =
    List.mem Loader.standard_directory (directories_of name)
  in
  let module_of name =
    String.concat "."
      (String.split_on_char '/' (Filename.remove_extension name))
  in
  let rec first_two = function
    | [] -> None
    | name :: rest -> (
        let same other =
          String.lowercase_ascii other = String.lowercase_ascii name
        in
        match List.find_opt same rest with
        | Some other ->
            (* The one to rename is a module of the program. *)
            let mine = if in_library name then other else name in
            Some
              (Printf.sprintf
                 "%s and %s would be one file where a file system ignores \
                  case; give the module `%s` another name"
                 name other (module_of mine))
        | None -> first_two rest)
  in
  first_two (List.map fst modules)

let compile ?runs ?(refuses = fun _ -> None) ~emit path =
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
        let library = Standard_library.modules in
        let loaded = Loader.load ~library ~files:{ read; list } ~path ~source in
        (* The entry is the last of the files. What a command refuses about
           it, it refuses before the program is checked. *)
        let refused =
          match loaded with
          | Ok files -> refuses (List.nth files (List.length files - 1))
          | Error _ -> None
        in
        match refused with
        | Some message -> Error message
        | None -> (
            match
              Result.bind
                (Result.bind loaded (Type_checker.check_program ?runs ~library))
                emit
            with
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
                Error (Printf.sprintf "could not compile %s" path)))
