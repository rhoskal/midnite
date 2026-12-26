open Cmdliner

let version = "0.1.0"

let info =
  let doc = "Midnite programming language toolchain" in
  Cmd.info "midnite" ~version ~doc ~exits:[]
    ~man:
      [
        `S Manpage.s_bugs;
        `P "Report bugs at https://codeberg.org/rhoskal/midnite/issues";
      ]

let cmds =
  [
    Cmd_build.cmd;
    Cmd_check.cmd;
    Cmd_docs.cmd;
    Cmd_format.cmd;
    Cmd_init.cmd;
    Cmd_lint.cmd;
    Cmd_lsp.cmd;
    Cmd_package.cmd;
    Cmd_repl.cmd;
    Cmd_run.cmd;
    Cmd_test.cmd;
  ]

let main_cmd =
  let default = Term.(ret (const (`Help (`Auto, None)))) in
  Cmd.group info ~default cmds

let main () = Cmd.eval_result main_cmd
let () = if !Sys.interactive then () else exit (main ())
