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
  if testing then clean
  else
    match Loader.tree (Filename.dirname clean) with
    | Some (Test, _) -> clean
    | _ -> path

let compile ?runs ?(refuses = fun _ -> None) ~emit path =
  let path = tree_path ~testing:false path in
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

let source path =
  match Loader.standard_source ~library:Standard_library.modules path with
  | Some source -> Some source
  | None -> (
      match In_channel.with_open_bin path In_channel.input_all with
      | exception Sys_error _ -> None
      | source -> Some source)

let report (diagnostic : Common.Diagnostics.t) =
  (match source diagnostic.location.filename with
  | Some source -> prerr_string (Common.Diagnostics.render ~source diagnostic)
  | None ->
      Printf.eprintf "%s: error: %s\n"
        (Common.Location.to_string diagnostic.location)
        diagnostic.message);
  prerr_newline ()

let missing_node =
  "could not run `node`; is Node.js installed and on your PATH?"

let rec wait pid =
  match Unix.waitpid [] pid with
  | _, WEXITED status -> status
  | _, WSIGNALED signal when signal = Sys.sigint -> 130
  | _, (WSIGNALED _ | WSTOPPED _) -> 1
  | exception Unix.Unix_error (EINTR, _, _) -> wait pid

(* Keep serving requests, including those of cleanup, after the first
   interrupt. A second interrupt need not wait for a job that never yields.
   Record the child as soon as it starts, before the host takes over. *)
let run_child start launch =
  let child = ref None and interrupts = ref 0 in
  let send pid =
    let signal = if !interrupts > 1 then Sys.sigkill else Sys.sigint in
    try Unix.kill pid signal with Unix.Unix_error (ESRCH, _, _) -> ()
  in
  let interrupt _ =
    incr interrupts;
    Option.iter send !child
  in
  let run args =
    let pid = start args in
    child := Some pid;
    if !interrupts > 0 then send pid;
    pid
  in
  let previous = Sys.signal Sys.sigint (Sys.Signal_handle interrupt) in
  Fun.protect
    ~finally:(fun () -> Sys.set_signal Sys.sigint previous)
    (fun () ->
      let status = wait (launch run) in
      (* A forced stop is an interrupt, not a runtime error. On the first
         interrupt still report any failure of cleanup. *)
      if !interrupts > 1 || (!interrupts = 1 && status = 0) then 130 else status)

(* A closed standard stream would let the next open take its number. A file
   grant or the request socket must never double as console input or output.
   Fill gaps in order, with descriptors on which that operation fails. *)
let with_standard_streams run =
  let rec reserve = function
    | [] -> run ()
    | (stream, mode) :: rest -> (
        match Unix.fstat stream with
        | _ -> reserve rest
        | exception Unix.Unix_error (EBADF, _, _) ->
            let fd = Unix.openfile "/dev/null" [ mode; O_KEEPEXEC ] 0 in
            Fun.protect
              ~finally:(fun () -> Unix.close fd)
              (fun () -> reserve rest))
  in
  reserve Unix.[ (stdin, O_WRONLY); (stdout, O_RDONLY); (stderr, O_WRONLY) ]

(* A module name has no dash, so these files can't collide with one, even
   on a file system that ignores case. *)
let launcher_file = "midnite-launcher.mjs"
let runner_file = "midnite-runner.mjs"
let output_file = "midnite-output.txt"

let run_node ?(capture = false) ?(allow_read = []) ?(allow_write = [])
    ?(allow_env = []) ?(argv = []) ~runner files =
  match
    let directory = Filename.temp_dir "midnite-" "" in
    let files =
      (launcher_file, Backend.Codegen.launcher)
      :: (runner_file, runner) :: files
    in
    let files = if capture then (output_file, "") :: files else files in
    let path name = Filename.concat directory name in
    (* A module with a dotted name is in directories, and the modules of the
       standard library are one directory down. *)
    let directories = List.map path (module_directories (List.map fst files)) in
    Fun.protect
      ~finally:(fun () ->
        List.iter
          (fun (name, _) ->
            if Sys.file_exists (path name) then Sys.remove (path name))
          files;
        List.iter
          (fun made -> if Sys.file_exists made then Sys.rmdir made)
          directories;
        Sys.rmdir directory)
      (fun () ->
        List.iter (fun (name, text) -> write_module ~directory name text) files;
        flush stdout;
        (* Reserve the channel slot even without grants. The first program
           argument, even if it looks like a descriptor, is always data. *)
        let start fd =
          let command =
            Array.of_list
              ("node" :: path launcher_file :: path runner_file
             :: string_of_int fd :: argv)
          in
          let spawn output =
            Unix.create_process "node" command Unix.stdin output Unix.stderr
          in
          if capture then
            Out_channel.with_open_bin (path output_file) (fun channel ->
                spawn (Unix.descr_of_out_channel channel))
          else spawn Unix.stdout
        in
        let launch start =
          with_standard_streams (fun () ->
              if allow_read = [] && allow_write = [] && allow_env = [] then
                start (-1)
              else
                Host.Files.with_grants ~workspace:directory ~read:allow_read
                  ~write:allow_write (fun grants ->
                    Request_host.serve grants ~env:allow_env start))
        in
        let status = run_child start launch in
        ( status,
          if capture then
            In_channel.with_open_bin (path output_file) In_channel.input_all
          else "" ))
  with
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (ENOENT, _, "node") -> Error missing_node
  | exception Unix.Unix_error (error, operation, _) ->
      Error (operation ^ ": " ^ Unix.error_message error)
  | ran -> Ok ran
