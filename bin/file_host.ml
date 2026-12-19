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

(* One synchronous request at a time, from [Runtime.File_request]. A letter
   and two big-endian byte counts, then the path and the contents. Only a
   write has contents. A listing can separate names with NUL: unlike a
   newline it cannot occur in a name. *)
let request files input =
  let operation = input_char input in
  let path_length = input_binary_int input in
  let length = input_binary_int input in
  if path_length < 0 || length < 0 then raise End_of_file;
  let path = really_input_string input path_length in
  let contents = really_input_string input length in
  match operation with
  | 'L' -> Result.map (String.concat "\000") (Files.list files path)
  | 'R' -> Files.read files path
  | 'W' -> Result.map (fun () -> "") (Files.write files path ~contents)
  | _ -> raise End_of_file

(* A negative length means an error name instead of the result. The runner
   never receives the path of a grant or a system error message. *)
let reply output result =
  let failure problem =
    let name = reason problem in
    (-String.length name, name)
  in
  let size, bytes =
    match result with
    | Ok text when String.length text > 0x7fff_ffff -> failure Files.ReadFailed
    | Ok text -> (String.length text, text)
    | Error problem -> failure problem
  in
  output_binary_int output size;
  output_string output bytes;
  flush output

(* On the POSIX hosts of [Files], a file descriptor is its number. *)
external number : Unix.file_descr -> int = "%identity"

let serve files start =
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
      try
        while true do
          reply output (request files input)
        done
      with End_of_file | Sys_error _ -> ());
  pid
