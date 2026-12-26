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

(* A manifest can select files the user didn't name. Only allow physical
   directories and singly linked regular files, including the manifests. *)
let workspace : Loader.workspace =
  let module Directory = Host.Directory in
  let list directory =
    try Directory.with_existing directory Directory.names
    with Unix.Unix_error _ -> []
  in
  let read path =
    try
      Directory.with_existing (Filename.dirname path) @@ fun dir ->
      let file = Directory.file_at dir (Filename.basename path) Read in
      Ok (Directory.using file Directory.read_all)
    with Unix.Unix_error (error, _, _) ->
      Error
        (match error with
        | ELOOP | EACCES ->
            "expected a physical path to a singly linked regular file"
        | _ -> Unix.error_message error)
  in
  let absolute path =
    let start =
      if Filename.is_relative path then Sys.getcwd () else Filename.dir_sep
    in
    List.fold_left
      (fun dir -> function
        | "" | "." -> dir
        | ".." -> Filename.dirname dir
        | part -> Filename.concat dir part)
      start
      (String.split_on_char '/' path)
  in
  let locate path =
    let directory = Filename.dirname path in
    match Sys.readdir directory with
    | entries when Array.mem (Filename.basename path) entries ->
        Some (absolute directory)
    | _ -> None
    | exception Sys_error _ -> None
  in
  { locate; files = { read; list; workspace = None } }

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
  { read; list; workspace = Some workspace }

(* Don't lose the tree (or the leading directories of a module name) when
   called from inside it, or when given a path like [test/./Timer]. Resolve
   [..] through the file system but keep linked sources under their own names. *)
let tree_path ~testing path =
  let packaged root =
    List.mem Workspace.manifest (files.list (Filename.dirname root))
  in
  let start =
    if not (Filename.is_relative path) then Filename.dir_sep
    else
      let cwd = Sys.getcwd () in
      match Loader.tree cwd with
      | Some (Test, _) -> cwd
      | Some (Application, root) when testing || packaged root -> cwd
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
    | Some (Application, root) when packaged root -> clean
    | _ -> path

type problem =
  | Input of string
  | Diagnostic of {
      source : string -> string option;
      diagnostic : Common.Diagnostics.t;
    }

let report_with ~source diagnostic =
  prerr_endline (Common.Diagnostics.render_with ~source diagnostic)

(* A diagnostic can point into several files. Only render sources actually
   checked, including an entry supplied by the caller. *)
let recording ?entry () =
  let sources = Hashtbl.create 8 in
  let record (input : Loader.files) =
    let read file =
      let result =
        match entry with
        | Some (path, text) when file = path -> Ok text
        | _ -> input.read file
      in
      Result.iter (Hashtbl.replace sources file) result;
      result
    in
    { input with read }
  in
  let source file =
    match Hashtbl.find_opt sources file with
    | Some _ as text -> text
    | None -> Loader.standard_source ~library:Standard_library.modules file
  in
  (record, source)

let check_package directory =
  let path = Filename.concat directory Workspace.manifest in
  match workspace.locate path with
  | None -> Error (Printf.sprintf "expected a package manifest at %s" path)
  | Some root -> (
      let library = Standard_library.modules in
      let record, source = recording () in
      let workspace = { workspace with files = record workspace.files } in
      match
        Result.bind
          (Loader.load_package ~library ~workspace ~directory:root)
          (Type_checker.check_package ~library)
      with
      | Ok contract -> Ok contract
      | Error diagnostic ->
          report_with ~source diagnostic;
          Error (Printf.sprintf "could not check package in %s" directory))

let compile_file ?source ?runs ?(refuses = fun _ -> None) ~emit path =
  if not (Filename.check_suffix path extension) then
    Error (Input (Printf.sprintf "%s is not a %s file" path extension))
  else
    let entry = Option.map (fun text -> (path, text)) source in
    let record, source = recording ?entry () in
    let files = Loader.map_files record files in
    match files.read path with
    | Error message -> Error (Input message)
    | Ok text -> (
        let library = Standard_library.modules in
        let loaded = Loader.load ~library ~files ~path ~source:text in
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
                (Result.bind loaded (Type_checker.check_program ?runs ~library))
                emit
            with
            | Ok output -> Ok output
            | Error diagnostic -> Error (Diagnostic { source; diagnostic })))

let check_source ~source path =
  let emit (program : Type_checker.program) =
    Ok (List.hd (List.rev program.modules))
  in
  compile_file ~source ~emit (tree_path ~testing:true path)

let compile ?source ?runs ?refuses ~emit path =
  let path = tree_path ~testing:false path in
  match compile_file ?source ?runs ?refuses ~emit path with
  | Ok output -> Ok output
  | Error (Input message) -> Error message
  | Error (Diagnostic { source; diagnostic }) ->
      report_with ~source diagnostic;
      Error (Printf.sprintf "could not compile %s" path)

let source path =
  match Loader.standard_source ~library:Standard_library.modules path with
  | Some source -> Some source
  | None -> Result.to_option (files.read path)

let report = report_with ~source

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
let run_child ~listens start launch =
  let child = ref None and interrupts = ref 0 and draining = ref false in
  let signal pid which =
    try Unix.kill pid which with Unix.Unix_error (ESRCH, _, _) -> ()
  in
  let send pid =
    signal pid (if !interrupts > 1 then Sys.sigkill else Sys.sigint)
  in
  let interrupt _ =
    incr interrupts;
    Option.iter send !child
  in
  let drain _ =
    if not !draining then (
      draining := true;
      Option.iter (fun pid -> signal pid Sys.sigterm) !child)
  in
  let run args =
    let pid = start args in
    child := Some pid;
    if !interrupts > 0 then send pid
    else if !draining then signal pid Sys.sigterm;
    pid
  in
  let previous = Sys.signal Sys.sigint (Sys.Signal_handle interrupt) in
  let term =
    if listens then Some (Sys.signal Sys.sigterm (Sys.Signal_handle drain))
    else None
  in
  Fun.protect
    ~finally:(fun () ->
      Option.iter (Sys.set_signal Sys.sigterm) term;
      Sys.set_signal Sys.sigint previous)
    (fun () ->
      let pid, result =
        match launch run with
        | launched -> launched
        | exception exn ->
            (* Serving requests or reading a report can fail after launch. *)
            Option.iter
              (fun pid ->
                signal pid Sys.sigkill;
                ignore (wait pid))
              !child;
            raise exn
      in
      let status = wait pid in
      (* A forced stop is an interrupt, not a runtime error. On the first
         interrupt still report any failure of cleanup. *)
      let status =
        if !interrupts > 1 || (!interrupts = 1 && status = 0) then 130
        else status
      in
      (status, result))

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
let error_file = "midnite-errors.txt"

let with_node ?(listens = false) ~defer_errors ~argv
    (program : Backend.Codegen.runnable) launch =
  match
    let directory = Filename.temp_dir "midnite-" "" in
    let files =
      (launcher_file, program.launcher)
      :: (runner_file, program.worker)
      :: program.files
    in
    let files = if defer_errors then (error_file, "") :: files else files in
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
        let start (fd, output) =
          let command =
            Array.of_list
              ("node" :: path launcher_file :: path runner_file
             :: string_of_int fd :: argv)
          in
          let spawn errors =
            Unix.create_process "node" command Unix.stdin output errors
          in
          if defer_errors then
            Out_channel.with_open_bin (path error_file) (fun channel ->
                spawn (Unix.descr_of_out_channel channel))
          else spawn Unix.stderr
        in
        let result =
          run_child ~listens start (fun run ->
              with_standard_streams (fun () -> launch directory run))
        in
        (* A failure initialising the next suite must not interrupt the
           diagnostics the command is printing for a completed suite. *)
        if defer_errors then
          prerr_string
            (In_channel.with_open_bin (path error_file) In_channel.input_all);
        result)
  with
  | exception Sys_error message -> Error message
  | exception Unix.Unix_error (ENOENT, _, "node") -> Error missing_node
  | exception Unix.Unix_error (error, operation, _) ->
      Error (operation ^ ": " ^ Unix.error_message error)
  | ran -> Ok ran

let run_node ?(allow_read = []) ?(allow_write = []) ?(allow_env = [])
    ?allow_listen ?(argv = []) ~runner files =
  let listens = Option.is_some allow_listen in
  let launcher =
    if listens then Backend.Codegen.server_launcher
    else Backend.Codegen.launcher
  in
  let program : Backend.Codegen.runnable =
    { launcher; worker = runner; files }
  in
  Result.map fst
  @@ with_node ~listens ~defer_errors:false ~argv program
  @@ fun directory run ->
  let start fd = run (fd, Unix.stdout) in
  let pid =
    if
      allow_read = [] && allow_write = [] && allow_env = []
      && allow_listen = None
    then start (-1)
    else
      Host.Files.with_grants ~workspace:directory ~read:allow_read
        ~write:allow_write (fun grants ->
          Request_host.serve grants ~env:allow_env
            ~listen:(Option.value ~default:[] allow_listen)
            start)
  in
  (pid, ())

(* Drain reports while the worker is running so that a completed suite can
   be reported before a long-running one finishes. No host channel here. *)
let run_checks batches read =
  let program = Backend.Codegen.sequence batches in
  (* If a reader of verbose progress closes its pipe, let the write fail
     and unwind first. Reap the child and remove the files before SIGPIPE. *)
  let closed = ref false in
  let previous =
    Sys.signal Sys.sigpipe (Sys.Signal_handle (fun _ -> closed := true))
  in
  Fun.protect ~finally:(fun () ->
      Sys.set_signal Sys.sigpipe previous;
      if !closed then Unix.kill (Unix.getpid ()) Sys.sigpipe)
  @@ fun () ->
  with_node ~defer_errors:true ~argv:[] program @@ fun _ run ->
  let parent, child = Unix.pipe ~cloexec:true () in
  let input = Unix.in_channel_of_descr parent in
  Fun.protect ~finally:(fun () -> close_in_noerr input) @@ fun () ->
  let pid =
    Fun.protect
      ~finally:(fun () -> Unix.close child)
      (fun () -> run (-1, child))
  in
  (pid, read input)
