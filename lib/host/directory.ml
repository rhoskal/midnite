type mode = Read | Write | Create

external is_directory_at : Unix.file_descr -> string -> bool
  = "midnite_is_directory_at"

external directory_at : Unix.file_descr -> string -> Unix.file_descr
  = "midnite_directory_at"

external file_at : Unix.file_descr -> string -> mode -> Unix.file_descr
  = "midnite_file_at"

external entries : Unix.file_descr -> Unix.dir_handle = "midnite_entries"

external parent : Unix.file_descr -> Unix.file_descr
  = "midnite_parent_directory"

external mkdir_at : Unix.file_descr -> string -> Unix.file_descr
  = "midnite_mkdir_at"

external discard_at : Unix.file_descr -> string -> Unix.file_descr -> unit
  = "midnite_discard_at"

let using fd f =
  match f fd with
  | result ->
      Unix.close fd;
      result
  | exception problem ->
      Unix.close fd;
      raise problem

let names directory =
  let handle = entries directory in
  let rec read found =
    match Unix.readdir handle with
    | exception End_of_file -> List.rev found
    | "." | ".." -> read found
    | name -> read (name :: found)
  in
  Fun.protect ~finally:(fun () -> Unix.closedir handle) (fun () -> read [])

let read_all fd =
  let buffer = Bytes.create 8192 and text = Buffer.create 8192 in
  let rec loop () =
    match Unix.read fd buffer 0 (Bytes.length buffer) with
    | 0 -> Buffer.contents text
    | count ->
        Buffer.add_subbytes text buffer 0 count;
        loop ()
  in
  loop ()

let write_all fd contents =
  let rec loop offset =
    let left = String.length contents - offset in
    if left > 0 then
      match Unix.write_substring fd contents offset left with
      | 0 -> raise (Unix.Unix_error (EIO, "write", ""))
      | count -> loop (offset + count)
  in
  loop 0

(* Keep each new entry open until the rest have succeeded. On failure unwind
   from files to directories, never recursively deleting a tree by name. *)
let created parent name fd run =
  using fd @@ fun fd ->
  try run fd
  with problem ->
    discard_at parent name fd;
    raise problem

let with_new_directory parent name run =
  created parent name (mkdir_at parent name) run

let with_new_file parent name contents run =
  created parent name (file_at parent name Create) @@ fun fd ->
  write_all fd contents;
  run ()

let with_path ~create path run =
  let start = if Filename.is_relative path then "." else "/" in
  let parts =
    String.split_on_char '/' path
    |> List.filter (fun name -> name <> "" && name <> ".")
  in
  let rec walk directory = function
    | [] -> using directory run
    | [ name ] when create && name <> ".." -> (
        using directory @@ fun dir ->
        match directory_at dir name with
        | child -> using child run
        | exception Unix.Unix_error (ENOENT, _, _) ->
            with_new_directory dir name run)
    | name :: rest ->
        let step dir =
          if name = ".." then parent dir else directory_at dir name
        in
        walk (using directory step) rest
  in
  walk (Unix.openfile start [ O_RDONLY; O_CLOEXEC ] 0) parts

let with_destination path run = with_path ~create:true path run
let with_existing path run = with_path ~create:false path run
