module Files = Host.Files

(* The [File.Error] constructor to apply to the requested path in the runner. *)
let reason = function
  | Files.Denied -> "Denied"
  | Missing -> "Missing"
  | NotDirectory -> "NotDirectory"
  | IsDirectory -> "IsDirectory"
  | InvalidUtf8 -> "InvalidUtf8"
  | ReadFailed -> "ReadFailed"
  | WriteFailed -> "WriteFailed"

let kind = function Files.Regular -> "Regular" | Directory -> "Directory"

type change = Write | Create | Publish

type operation =
  | Kind of string
  | List of string
  | Read of string
  | Change of change * string * string
  | Getenv of string
  | Listen of string

type request = { id : int; operation : operation }

(* One reader owns the connection. An identifier and two big-endian byte
   counts surround the operation letter. Only file changes carry contents. *)
let request input =
  let id = input_binary_int input in
  let code = input_char input in
  let name_length = input_binary_int input in
  let length = input_binary_int input in
  if id < 0 || name_length < 0 || length < 0 then raise End_of_file;
  let name () = really_input_string input name_length in
  let change kind =
    let path = name () in
    Change (kind, path, really_input_string input length)
  in
  let operation =
    match (code, length) with
    | 'K', 0 -> Kind (name ())
    | 'L', 0 -> List (name ())
    | 'R', 0 -> Read (name ())
    | 'W', _ -> change Write
    | 'C', _ -> change Create
    | 'P', _ -> change Publish
    | 'E', 0 -> Getenv (name ())
    | 'B', 0 -> Listen (name ())
    | _ -> raise End_of_file
  in
  { id; operation }

(* Check the exact name before asking whether it is set. Read the original
   bytes here, before Node can replace malformed UTF-8, and never put the
   value in generated code or on the launcher's command line. *)
let environment env name =
  if not (List.mem name env) then Error "Denied"
  else
    match Sys.getenv_opt name with
    | None -> Error "Missing"
    | Some text when String.is_valid_utf_8 text -> Ok text
    | Some _ -> Error "InvalidUtf8"

let answer files ~env ~listen operation =
  let file = Result.map_error reason in
  let creation = function
    | Ok () -> Ok ""
    | Error Files.AlreadyExists -> Error "AlreadyExists"
    | Error (Files.CannotCreate error) -> Error (reason error)
  in
  match operation with
  | Getenv name -> environment env name
  | Listen endpoint -> (
      (* Grant only the bind. Neither connections nor their bytes occupy
         a request slot or wait behind a file change. *)
      match Host.Endpoint.authorize listen endpoint with
      | Ok authorized -> Ok (Host.Endpoint.to_string authorized)
      | Error Invalid -> Error "InvalidSettings"
      | Error Denied -> Error "Denied")
  | Kind path -> file (Result.map kind (Files.kind files path))
  | List path ->
      (* A listing can separate names with NUL, never part of a name. *)
      file (Result.map (String.concat "\000") (Files.list files path))
  | Read path -> file (Files.read files path)
  | Change (Write, path, contents) ->
      file (Result.map (fun () -> "") (Files.write files path ~contents))
  | Change (Create, path, contents) ->
      creation (Files.create files path ~contents)
  | Change (Publish, path, contents) ->
      creation (Files.publish files path ~contents)

(* A reply identifies the request, not its place in the queue. A negative
   length means an error name instead of the result. The runner never
   receives the path of a grant or a system error message. *)
let reply output id result =
  let failure name = (-String.length name, name) in
  let size, bytes =
    match result with
    | Ok text when String.length text > 0x7fff_ffff -> failure "ReadFailed"
    | Ok text -> (String.length text, text)
    | Error problem -> failure problem
  in
  output_binary_int output id;
  output_binary_int output size;
  output_string output bytes;
  flush output

(* Bound the number of outstanding reads independently of the program's
   traversal limit. A file change is a barrier: finish earlier reads,
   run it on the receiving domain, then admit later work. No worker can be
   using a pinned descriptor when [with_grants] closes it. *)
let dispatch files ~env ~listen input output =
  let width = 4 in
  let jobs = Queue.create () and workers = ref [] in
  let pending = ref 0 and closing = ref false in
  let lock = Mutex.create () and writer = Mutex.create () in
  let changed = Condition.create () in
  let wait_while condition =
    while condition () do
      Condition.wait changed lock
    done
  in
  let send job =
    let result = answer files ~env ~listen job.operation in
    Mutex.protect writer (fun () -> reply output job.id result)
  in
  let rec worker () =
    let job =
      Mutex.protect lock (fun () ->
          wait_while (fun () -> Queue.is_empty jobs && not !closing);
          Queue.take_opt jobs)
    in
    match job with
    | None -> ()
    | Some job ->
        (try send job with Sys_error _ -> ());
        Mutex.protect lock (fun () ->
            decr pending;
            Condition.broadcast changed);
        worker ()
  in
  let stop () =
    Mutex.protect lock (fun () ->
        closing := true;
        Condition.broadcast changed);
    List.iter Domain.join !workers
  in
  Fun.protect ~finally:stop (fun () ->
      while true do
        let job = request input in
        match job.operation with
        | Listen _ -> send job
        | Change _ ->
            Mutex.protect lock (fun () -> wait_while (fun () -> !pending > 0));
            send job
        | Kind _ | List _ | Read _ | Getenv _ ->
            Mutex.protect lock (fun () ->
                wait_while (fun () -> !pending = width);
                if !pending = List.length !workers then
                  workers := Domain.spawn worker :: !workers;
                incr pending;
                Queue.add job jobs;
                Condition.broadcast changed)
      done)

(* On the POSIX hosts of [Files], a file descriptor is its number. *)
external number : Unix.file_descr -> int = "%identity"

let serve files ~env ~listen start =
  let host, child =
    Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let input = Unix.in_channel_of_descr host in
  Fun.protect ~finally:(fun () -> close_in_noerr input) @@ fun () ->
  let pid =
    Fun.protect
      ~finally:(fun () -> Unix.close child)
      (fun () ->
        Unix.clear_close_on_exec child;
        start (number child))
  in
  let output = Unix.out_channel_of_descr (Unix.dup ~cloexec:true host) in
  (* If the child stops while a reply is on its way, let the command report
     its exit as usual rather than killing the command with a broken pipe. *)
  let previous = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  Fun.protect
    ~finally:(fun () ->
      close_out_noerr output;
      Sys.set_signal Sys.sigpipe previous)
    (fun () ->
      try dispatch files ~env ~listen input output
      with End_of_file | Sys_error _ -> ());
  pid
