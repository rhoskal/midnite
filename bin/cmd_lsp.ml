open Cmdliner

(* The editor can be waiting for a reply while the protocol domain waits for
   input. Don't wait for shutdown or flush a potentially blocked stdout. *)
let on_worker_error exn =
  Fun.protect ~finally:(fun () -> Unix._exit Cmd.Exit.internal_error)
  @@ fun () ->
  Printf.eprintf "midnite lsp: checker failed: %s\n%s%!"
    (Printexc.to_string exn)
    (Printexc.get_backtrace ())

let run () =
  In_channel.set_binary_mode stdin true;
  Out_channel.set_binary_mode stdout true;
  match
    Language_server.Session.run ~library:Standard_library.modules
      ~files:Cli.files ~project:Source_files.project ~on_worker_error
      ~input:stdin ~output:stdout
  with
  | Ok Normal -> Ok ()
  | Ok Exit_without_shutdown -> exit 1
  | Error message -> Error message

let cmd =
  let doc = "Run the Midnite language server over standard input and output" in
  let man =
    [
      `S Manpage.s_description;
      `P
        "For use by a Language Server Protocol client. Check affected open \
         .nite files after a pause in typing and on open, save or close. Use \
         unsaved text for imports and respond to file changes reported by the \
         editor. Report compiler errors and lint warnings without running the \
         program or writing any files.";
      `P
        "Complete names in scope, public module members and named arguments, \
         even in unfinished expressions. Signature help accounts for the first \
         argument supplied by a pipe.";
      `P
        "Hover over a name to see its type and doc comment. Go to its \
         definition in this file or an imported module. These requests use the \
         current successful check. Document symbols only need the file to \
         parse.";
      `P
        "Find references and check renames and lint fixes. Open the project \
         root to search source and test files for callers. Edits require \
         versioned document changes and every file to be edited must be open.";
      `P
        "Format the current document on request, as with $(b,midnite fmt \
         --stdin). Formatting does not require the program to type check.";
      `P
        "For compiler development, set \
         $(b,initializationOptions.standardLibrarySources) to the matching \
         standard library directory, absolute or relative to the workspace \
         root. This checks the library and its doc examples separately. \
         Applications still use the embedded library.";
    ]
  in
  let exits =
    Cmd.Exit.(info 1 ~doc:"The client sent exit without shutdown." :: defaults)
  in
  Cmd.make (Cmd.info "lsp" ~doc ~exits ~man) Term.(const run $ const ())
