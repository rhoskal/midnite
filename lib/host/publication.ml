type workspace = Unix.file_descr option

external pin : string -> workspace = "midnite_workspace"
external vacant : Unix.file_descr -> string -> bool = "midnite_vacant"

external stage : workspace -> Unix.file_descr -> Unix.file_descr
  = "midnite_stage"

external commit : Unix.file_descr -> Unix.file_descr -> string -> unit
  = "midnite_publish"

let close fd = try Unix.close fd with Unix.Unix_error _ -> ()

let with_workspace directory run =
  let workspace = Option.bind directory pin in
  Fun.protect
    ~finally:(fun () -> Option.iter close workspace)
    (fun () -> run workspace)

exception Occupied
exception Unavailable

let write_and_commit workspace parent name write =
  let fd = stage workspace parent in
  Fun.protect ~finally:(fun () -> close fd) @@ fun () ->
  match write fd with
  | Error _ as error -> error
  | Ok () ->
      (* Surface delayed write errors while the file is still private. After
         commit, closing the descriptor cannot undo or fail publication. *)
      Unix.fsync fd;
      (try commit fd parent name
       with Unix.Unix_error (EEXIST, _, _) -> raise Occupied);
      Ok ()

let at workspace ~parent ~name write =
  (* Reject an existing file before a large or impossible write. Only the
     exclusive commit can establish that we have taken the name. *)
  if not (vacant parent name) then raise Occupied;
  try write_and_commit workspace parent name write
  with
  (* These are no longer lookups of the requested path. In particular, Linux
     can report EISDIR for O_TMPFILE and ENOENT for a disallowed descriptor link. *)
  | Unix.Unix_error ((EISDIR | ENOENT | ENOTDIR | EEXIST), _, _) ->
    raise Unavailable
