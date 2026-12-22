open Cmdliner
module Directory = Host.Directory
module Replacement = Host.Replacement

exception Problem of string

let problem path reason = raise (Problem (path ^ ": " ^ reason))

let at path run =
  try run () with
  | Unix.Unix_error (error, _, _) ->
      let reason =
        match error with
        | ELOOP -> "symbolic link; name the physical source instead"
        | EACCES | EPERM ->
            "permission denied or not a singly linked regular file"
        | _ -> Unix.error_message error
      in
      problem path reason
  | Replacement.Changed ->
      problem path "file changed; retry with the current source"
  | Replacement.Protected reason -> problem path reason

let validate path =
  if
    path = ""
    || (not (String.is_valid_utf_8 path))
    || String.exists (fun c -> c < ' ' || c = '\127') path
  then
    raise (Problem "expected a non-empty UTF-8 path without control characters")

let under path name = if path = "." then name else Filename.concat path name
let source path = Filename.check_suffix path Cli.extension

let directory path =
  let name = Filename.basename path in
  name = "." || name = ".." || name = "/"
  || String.ends_with ~suffix:"/" path
  || Directory.with_existing (Filename.dirname path) (fun dir ->
      Directory.is_directory_at dir name)

(* Select source trees, not the transitive closure of imports. Never open a
   subtree through a link. Command-line selection also checks the root. *)
let rec entries ~strict path dir =
  Directory.names dir |> List.sort String.compare
  |> List.concat_map (fun name ->
      let file = source name in
      let descend =
        name.[0] >= 'A'
        && name.[0] <= 'Z'
        && not (Filename.check_suffix name ".t")
      in
      if name.[0] = '.' || not (file || descend) then []
      else
        let child = under path name in
        validate child;
        at child @@ fun () ->
        match Directory.is_directory_at dir name with
        | true when descend ->
            Directory.using
              (Directory.directory_at dir name)
              (entries ~strict child)
        | false when file -> [ child ]
        | _ -> []
        | exception Unix.Unix_error ((ELOOP | EACCES), _, _) when not strict ->
            (* Never traverse such an entry. Pass a source name on to the
               ordinary file check so a link doesn't hide sibling errors. *)
            if file then [ child ] else [])

let trees ~strict path dir =
  let entries = entries ~strict in
  let names = Directory.names dir in
  let subtree name fallback =
    let child = under path name in
    if List.mem name names then
      at child (fun () ->
          Directory.using (Directory.directory_at dir name) (entries child))
    else fallback ()
  in
  let application = subtree "src" (fun () -> entries path dir) in
  let tests = subtree "test" (fun () -> []) in
  application @ tests

let project path =
  (* The client can open a worktree through a link. Within that worktree we
     must not silently skip an unreadable source or a linked subtree. *)
  try
    validate path;
    at path @@ fun () ->
    let dir = Unix.openfile path [ O_RDONLY; O_NONBLOCK; O_CLOEXEC ] 0 in
    Ok (Directory.using dir (trees ~strict:true path))
  with Problem message -> Error message

let select ?directory_error path =
  validate path;
  at path @@ fun () ->
  if not (directory path) then
    if source path then [ path ]
    else problem path "expected a .nite source file"
  else begin
    Option.iter (problem path) directory_error;
    match Directory.with_existing path (trees ~strict:false path) with
    | [] -> problem path "no .nite source files found"
    | files -> files
  end

let collect ?directory_error paths process =
  let problems = ref [] and seen = Hashtbl.create 32 in
  let attempt f xs =
    List.concat_map
      (fun path ->
        try f path
        with Problem msg ->
          problems := msg :: !problems;
          [])
      xs
  in
  let paths =
    if paths = [] then [ "." ] else List.sort_uniq String.compare paths
  in
  let files =
    attempt (select ?directory_error) paths |> List.sort_uniq String.compare
  in
  let read path =
    let original = at path (fun () -> Replacement.read path) in
    let id = Replacement.identity original in
    if Hashtbl.mem seen id then []
    else begin
      Hashtbl.add seen id ();
      process path original
    end
  in
  let results = attempt read files in
  (results, List.rev !problems)

let description =
  "With no paths, use the current directory. A project selects src/ (or the \
   project directory if absent) and test/. Include visible .nite files and \
   descend into directories beginning with an ASCII capital letter, not .t \
   fixtures. Name other directories or individual files explicitly."

let paths =
  Arg.(
    value & pos_all string []
    & info [] ~docv:"PATH" ~doc:"A .nite file, project or source directory.")
