open Cmdliner
module Directory = Host.Directory
module Replacement = Host.Replacement

type mode = Write | Check | Preview | Stdin

exception Problem of string
exception Interrupted of int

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
      problem path
        "file changed during formatting; retry with the current source"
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

(* A formatter selects source trees, not the transitive closure of imports.
   Never open a subtree through a link, including an explicit root. *)
let rec entries path dir =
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
            Directory.using (Directory.directory_at dir name) (entries child)
        | false when file -> [ child ]
        | _ -> []
        | exception Unix.Unix_error ((ELOOP | EACCES), _, _) ->
            (* Never traverse such an entry. Pass a source name on to the
               ordinary file check so a link doesn't hide sibling errors. *)
            if file then [ child ] else [])

let select mode path =
  validate path;
  at path @@ fun () ->
  if not (directory path) then
    if source path then [ path ]
    else problem path "expected a .nite source file"
  else if mode = Preview then
    problem path "--stdout needs one .nite file, not a directory"
  else
    Directory.with_existing path @@ fun dir ->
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
    match application @ tests with
    | [] -> problem path "no .nite source files found"
    | files -> files

let format filename source =
  match Formatter.format ~filename source with
  | Ok text -> text
  | Error (Input d) -> raise (Problem (Common.Diagnostics.render ~source d))
  | Error (Internal why) ->
      Printf.eprintf "midnite: %s: internal formatter error: %s\n%!" filename
        why;
      exit Cmd.Exit.internal_error

let preflight mode paths =
  let failed = ref false and seen = Hashtbl.create 32 in
  let collect f xs =
    List.concat_map
      (fun path ->
        try f path
        with Problem msg ->
          failed := true;
          prerr_endline msg;
          [])
      xs
  in
  let paths = List.sort_uniq String.compare paths in
  let files = collect (select mode) paths |> List.sort_uniq String.compare in
  let read path =
    let original = at path (fun () -> Replacement.read path) in
    let id = Replacement.identity original in
    if Hashtbl.mem seen id then []
    else begin
      Hashtbl.add seen id ();
      let text = Replacement.contents original in
      let result = format path text in
      if mode = Preview || text <> result then [ (path, original, result) ]
      else []
    end
  in
  let changes = collect read files in
  if !failed then Error "formatting failed; no files changed" else Ok changes

(* Defer interrupts to boundaries at which all temporary names are protected
   by cleanup handlers. Do not report a change until the rename succeeded. *)
let write changes =
  let interrupted = ref None and published = ref [] in
  let stop () =
    match !interrupted with
    | None -> ()
    | Some status -> raise (Interrupted status)
  in
  let trap signal code =
    Sys.signal signal (Signal_handle (fun _ -> interrupted := Some code))
  in
  let int = trap Sys.sigint 130 in
  let term = trap Sys.sigterm 143 in
  Fun.protect ~finally:(fun () ->
      Sys.set_signal Sys.sigint int;
      Sys.set_signal Sys.sigterm term;
      List.rev !published |> List.iter (Printf.printf "Formatted %s\n"))
  @@ fun () ->
  let each f (path, edit) =
    stop ();
    at path (fun () -> f edit)
  in
  let rec stage staged changes =
    stop ();
    match changes with
    | [] ->
        let all = List.rev staged in
        List.iter (each Replacement.check) all;
        List.iter
          (fun ((path, _) as change) ->
            each Replacement.publish change;
            published := path :: !published)
          all
    | (path, original, text) :: rest ->
        at path @@ fun () ->
        Replacement.with_staged original text (fun edit ->
            stage ((path, edit) :: staged) rest)
  in
  stage [] changes

let execute mode paths =
  try
    if mode = Stdin then
      Ok (print_string (format "<stdin>" (In_channel.input_all stdin)))
    else
      let paths = if paths = [] then [ "." ] else paths in
      let ( let* ) = Result.bind in
      let* changes = preflight mode paths in
      match (mode, changes) with
      | Preview, [ (_, _, text) ] -> Ok (print_string text)
      | Check, [] -> Ok ()
      | Check, files ->
          List.iter (fun (path, _, _) -> print_endline path) files;
          exit 1
      | Write, files -> Ok (write files)
      | Preview, _ | Stdin, _ -> assert false
  with
  | Problem msg | Sys_error msg -> Error msg
  | Interrupted status -> exit status

let run mode paths =
  match (mode, paths) with
  | Stdin, _ :: _ -> `Error (true, "--stdin takes no paths")
  | Preview, [ _ ] -> `Ok (execute mode paths)
  | Preview, _ -> `Error (true, "--stdout takes exactly one .nite file")
  | _ -> `Ok (execute mode paths)

let cmd =
  let doc = "Format Midnite sources or check their layout" in
  let exits =
    Cmd.Exit.(
      info 1 ~doc:"At least one source needs formatting (--check)."
      :: info 130 ~doc:"Interrupted while formatting files."
      :: info 143 ~doc:"Terminated while formatting files."
      :: defaults)
  in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Without options, format files in place. Check every input before \
         replacing any. No module loading, type checking or code execution.";
      `P
        "Module headers list capitalised names first, then values, each in \
         alphabetical order. Reference pages and tests follow header order. \
         Imports and declarations keep their order.";
      `P
        "With no paths, use the current directory. A project selects src/ (or \
         the project directory if absent) and test/. Include visible .nite \
         files and descend into directories beginning with an ASCII capital \
         letter, not .t fixtures. Name other directories or individual files \
         explicitly.";
      `P
        "No symbolic links are followed. Files must be regular and singly \
         linked. Each changed file is replaced atomically, not the whole batch \
         at once.";
    ]
  in
  let info = Cmd.info "fmt" ~doc ~exits ~man in
  let mode =
    Arg.(
      value
      & vflag Write
          [
            ( Check,
              info [ "check" ]
                ~doc:
                  "List unformatted paths without writing. Exit 1 for \
                   differences." );
            ( Preview,
              info [ "stdout" ]
                ~doc:
                  "Write the formatted source of one file to standard output."
            );
            ( Stdin,
              info [ "stdin" ]
                ~doc:
                  "Format one source from standard input to standard output. \
                   Takes no paths." );
          ])
  in
  let paths =
    Arg.(
      value & pos_all string []
      & info [] ~docv:"PATH" ~doc:"A .nite file, project or source directory.")
  in
  Cmd.make info Term.(ret (const run $ mode $ paths))
