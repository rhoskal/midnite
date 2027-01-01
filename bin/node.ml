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
    (program : Javascript.Codegen.runnable) launch =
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
    let directories =
      List.map path (Cli.module_directories (List.map fst files))
    in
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
        List.iter
          (fun (name, text) -> Cli.write_module ~directory name text)
          files;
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

let run ?(allow_read = []) ?(allow_write = []) ?(allow_env = []) ?allow_listen
    ?(argv = []) ~runner files =
  let listens = Option.is_some allow_listen in
  let launcher =
    if listens then Javascript.Codegen.server_launcher
    else Javascript.Codegen.launcher
  in
  let program : Javascript.Codegen.runnable =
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
  let program = Javascript.Codegen.sequence batches in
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
