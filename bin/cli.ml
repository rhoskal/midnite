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

let files : Loader.files =
  let list directory =
    match Sys.readdir directory with
    | exception Sys_error _ -> []
    | names -> Array.to_list names
  in
  let read path =
    try Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error message -> Error message
  in
  { read; list }

(* Don't lose the tree (or the leading directories of a module name) when
   called from inside it, or when given a path like [test/./Timer]. Resolve
   [..] through the file system but keep linked sources under their own names. *)
let tree_path ~testing path =
  let start =
    if not (Filename.is_relative path) then Filename.dir_sep
    else
      let cwd = Sys.getcwd () in
      match Loader.tree cwd with
      | Some (Test, _) -> cwd
      | Some (Application, _) when testing -> cwd
      | _ -> "."
  in
  let step dir = function
    | "" | "." -> dir
    | ".." -> (
        let up = Filename.concat dir ".." in
        try Unix.realpath up with Unix.Unix_error _ -> up)
    | name -> if dir = "." then name else Filename.concat dir name
  in
  let clean = List.fold_left step start (String.split_on_char '/' path) in
  if testing then
    (* For discovery the supplied subtree is the prefix of a suite's name.
       Use the same spelling as the loader, without resolving links. *)
    match Loader.tree clean with
    | Some (Test, root) when Sys.is_directory clean ->
        List.fold_left Filename.concat root
          (Loader.directory_names ~list:files.list ~root clean)
    | _ -> clean
  else
    match Loader.tree (Filename.dirname clean) with
    | Some (Test, _) -> clean
    | _ -> path

type problem =
  | Input of string
  | Diagnostic of {
      source : string -> string option;
      diagnostic : Common.Diagnostics.t;
    }

let report_with ~source diagnostic =
  prerr_endline (Common.Diagnostics.render_with ~source diagnostic)

let compile_file ?source ?runs ?(refuses = fun _ -> None) ~emit path =
  if not (Filename.check_suffix path extension) then
    Error (Input (Printf.sprintf "%s is not a %s file" path extension))
  else
    (* A diagnostic can point into several files. Show the sources that were
       checked, including an entry supplied by the caller. *)
    let sources = Hashtbl.create 8 in
    let read file =
      let result =
        match source with
        | Some text when file = path -> Ok text
        | _ -> files.read file
      in
      Result.iter (Hashtbl.replace sources file) result;
      result
    in
    match read path with
    | Error message -> Error (Input message)
    | Ok source -> (
        let library = Standard_library.modules in
        let loaded =
          Loader.load ~library ~files:{ files with read } ~path ~source
        in
        (* The entry is the last of the files. What a command refuses about
           it, it refuses before the program is checked. *)
        let refused =
          match loaded with
          | Ok files -> refuses (List.nth files (List.length files - 1))
          | Error _ -> None
        in
        match refused with
        | Some message -> Error (Input message)
        | None -> (
            match
              Result.bind
                (Result.bind loaded
                   (Type_checker.check_with_interfaces ?runs ~library))
                emit
            with
            | Ok output -> Ok output
            | Error diagnostic ->
                let source file =
                  match Hashtbl.find_opt sources file with
                  | Some _ as text -> text
                  | None -> Loader.standard_source ~library file
                in
                Error (Diagnostic { source; diagnostic })))

let check_source ~source path =
  let emit (context : Type_checker.context) = Ok context.program.entry in
  compile_file ~source ~emit (tree_path ~testing:true path)

let compile_with_interfaces ?source ?runs ?refuses ~emit path =
  let path = tree_path ~testing:false path in
  match compile_file ?source ?runs ?refuses ~emit path with
  | Ok output -> Ok output
  | Error (Input message) -> Error message
  | Error (Diagnostic { source; diagnostic }) ->
      report_with ~source diagnostic;
      Error (Printf.sprintf "could not compile %s" path)

let compile ?runs ?refuses ~emit path =
  compile_with_interfaces ?runs ?refuses path ~emit:(fun context ->
      emit context.program)

let source path =
  match Loader.standard_source ~library:Standard_library.modules path with
  | Some source -> Some source
  | None -> Result.to_option (files.read path)

let report = report_with ~source
