open Cmdliner
open Source_files
module Replacement = Host.Replacement

type mode = Write | Check | Preview | Stdin

exception Interrupted of int

let format filename source =
  match Formatter.format ~filename source with
  | Ok text -> text
  | Error (Input d) -> raise (Problem (Common.Diagnostics.render ~source d))
  | Error (Internal why) ->
      Printf.eprintf "midnite: %s: internal formatter error: %s\n%!" filename
        why;
      exit Cmd.Exit.internal_error

let preflight mode paths =
  let directory_error =
    if mode = Preview then Some "--stdout needs one .nite file, not a directory"
    else None
  in
  let check path original =
    let text = Replacement.contents original in
    let result = format path text in
    if mode = Preview || text <> result then [ (path, original, result) ]
    else []
  in
  let changes, problems = Source_files.collect ?directory_error paths check in
  List.iter prerr_endline problems;
  if problems <> [] then Error "formatting failed; no files changed"
  else Ok changes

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
      `P Source_files.description;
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
  Cmd.make info Term.(ret (const run $ mode $ Source_files.paths))
