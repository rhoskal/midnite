open Directory

type error =
  | Denied
  | Missing
  | NotDirectory
  | IsDirectory
  | InvalidUtf8
  | ReadFailed
  | WriteFailed

type create_error = AlreadyExists | CannotCreate of error
type kind = Regular | Directory

type grant = {
  prefix : string list;
  directory : Unix.file_descr;
  only : string option; (* One file in this directory, or the whole tree. *)
}

type t = {
  cwd : string list;
  workspace : Publication.workspace;
  mutable readable : grant list;
  mutable writable : grant list;
}

(* Reduce the path once, before matching it against grants. Use exactly the
   remaining components for lookup, never the original string. *)
let components ~cwd path =
  let step parts = function
    | "" | "." -> parts
    | ".." -> ( match parts with [] -> [] | _ :: rest -> rest)
    | name -> name :: parts
  in
  let start = if Filename.is_relative path then List.rev cwd else [] in
  List.rev (List.fold_left step start (String.split_on_char '/' path))

let names_directory path =
  String.ends_with ~suffix:"/" path
  || match Filename.basename path with "." | ".." -> true | _ -> false

let valid path =
  path <> ""
  && (not (String.contains path '\000'))
  && String.is_valid_utf_8 path

(* Only the directory reached is left open, regardless of depth. *)
let descend directory parts =
  List.fold_left
    (fun parent name -> using parent (fun fd -> directory_at fd name))
    (Unix.dup ~cloexec:true directory)
    parts

(* Pin a directory, or the parent and leaf name for an exact grant. A file
   replaced by a directory later must not grow into a grant for its tree. *)
let pin root ~cwd path =
  let parts = components ~cwd path in
  match List.rev parts with
  | [] -> { prefix = []; directory = Unix.dup ~cloexec:true root; only = None }
  | name :: parents ->
      let prefix = List.rev parents in
      using (descend root prefix) (fun parent ->
          match directory_at parent name with
          | directory -> { prefix = parts; directory; only = None }
          | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _)
            when not (names_directory path) ->
              {
                prefix;
                directory = Unix.dup ~cloexec:true parent;
                only = Some name;
              })

let with_grants ?workspace ~read ~write run =
  Publication.with_workspace (if write = [] then None else workspace)
  @@ fun workspace ->
  (* A connection just for the environment needs no filesystem access. *)
  if read = [] && write = [] then
    run { cwd = []; workspace; readable = []; writable = [] }
  else
    let cwd = components ~cwd:[] (Sys.getcwd ()) in
    let files = { cwd; workspace; readable = []; writable = [] } in
    let release () =
      let all = files.readable @ files.writable in
      files.readable <- [];
      files.writable <- [];
      List.iter (fun grant -> Unix.close grant.directory) all
    in
    Fun.protect ~finally:release (fun () ->
        using
          (Unix.openfile "/" [ O_RDONLY; O_CLOEXEC ] 0)
          (fun root ->
            let grants paths =
              List.filter_map
                (fun path ->
                  if not (valid path) then None
                  else
                    try Some (pin root ~cwd path)
                    with Unix.Unix_error _ -> None)
                paths
            in
            files.readable <- grants read;
            files.writable <- grants write);
        run files)

(* Compare whole components. No part of the requested path has been looked
   up at this point, not even to tell a missing file from an existing one. *)
let below ~listing path grant =
  let rec drop prefix rest =
    match (prefix, rest) with
    | first :: more, name :: names when first = name -> drop more names
    | [], _ when grant.only = None -> Some (grant.directory, rest)
    | [], [ name ] when (not listing) && grant.only = Some name ->
        Some (grant.directory, rest)
    | _ -> None
  in
  drop grant.prefix path

let access files grants path ~listing ~failure f =
  if not (valid path) then Error Denied
  else
    let parts = components ~cwd:files.cwd path in
    match List.find_map (below ~listing parts) grants with
    | None -> Error Denied
    | Some (directory, rest) -> (
        try f directory rest with
        | Unix.Unix_error ((EACCES | EPERM | EROFS | ELOOP), _, _) ->
            Error Denied
        | Unix.Unix_error (ENOENT, _, _) -> Error Missing
        | Unix.Unix_error (ENOTDIR, _, _) -> Error NotDirectory
        | Unix.Unix_error (EISDIR, _, _) -> Error IsDirectory
        | Unix.Unix_error _ | Sys_error _ -> Error failure)

let kind files path =
  access files files.readable path ~listing:false ~failure:ReadFailed
    (fun directory rest ->
      match List.rev rest with
      | [] -> Ok Directory (* The pinned directory itself. *)
      | name :: parents ->
          using
            (descend directory (List.rev parents))
            (fun parent ->
              if is_directory_at parent name then Ok Directory
              else if names_directory path then Error NotDirectory
              else Ok Regular))

let list files path =
  access files files.readable path ~listing:true ~failure:ReadFailed
    (fun directory rest ->
      let entries = using (descend directory rest) names in
      if List.for_all String.is_valid_utf_8 entries then Ok entries
      else Error InvalidUtf8)

let target files grants path ~failure f =
  access files grants path ~listing:false ~failure (fun directory rest ->
      match List.rev rest with
      | [] -> Error IsDirectory
      | _ when names_directory path ->
          using (descend directory rest) (fun _ -> Error IsDirectory)
      | name :: parents ->
          let parent = descend directory (List.rev parents) in
          Fun.protect
            ~finally:(fun () ->
              try Unix.close parent with Unix.Unix_error _ -> ())
            (fun () -> f parent name))

let file files path mode f =
  let grants, failure =
    match mode with
    | Read -> (files.readable, ReadFailed)
    | Write | Create -> (files.writable, WriteFailed)
  in
  target files grants path ~failure (fun parent name ->
      let opened =
        try file_at parent name mode
        with Unix.Unix_error (EEXIST, _, _) when mode = Create ->
          raise Publication.Occupied
      in
      using opened (fun fd ->
          (* Check the opened file before even truncating it. A hard link
             could otherwise change a file outside the granted tree. *)
          let stat = Unix.fstat fd in
          if stat.st_kind <> S_REG || stat.st_nlink <> 1 then Error Denied
          else f fd))

let read files path =
  file files path Read (fun fd ->
      let buffer = Bytes.create 8192 and text = Buffer.create 8192 in
      let rec loop () =
        match Unix.read fd buffer 0 (Bytes.length buffer) with
        | 0 ->
            let contents = Buffer.contents text in
            if String.is_valid_utf_8 contents then Ok contents
            else Error InvalidUtf8
        | count ->
            Buffer.add_subbytes text buffer 0 count;
            loop ()
      in
      loop ())

let write_contents contents fd =
  write_all fd contents;
  Ok ()

let write files path ~contents =
  file files path Write (fun fd ->
      Unix.ftruncate fd 0;
      write_contents contents fd)

let exclusive save =
  match save () with
  | Ok () -> Ok ()
  | Error error -> Error (CannotCreate error)
  | exception Publication.Occupied -> Error AlreadyExists
  | exception Publication.Unavailable -> Error (CannotCreate WriteFailed)

let create files path ~contents =
  exclusive (fun () -> file files path Create (write_contents contents))

let publish files path ~contents =
  exclusive @@ fun () ->
  target files files.writable path ~failure:WriteFailed (fun parent name ->
      Publication.at files.workspace ~parent ~name (write_contents contents))
