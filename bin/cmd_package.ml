open Cmdliner
open Semantics.Contract

let ( let* ) = Result.bind

let check directory =
  let* package = Cli.check_package directory in
  let exposed =
    match modules package with
    | [] -> "no exposed modules"
    | names -> String.concat ", " names
  in
  Printf.printf "Checked %s: %s\n" (name package) exposed;
  Ok ()

let diff before after =
  let* previous = Cli.check_package before in
  let* current = Cli.check_package after in
  let* changes = changes ~previous ~current in
  let has impact = List.exists (fun change -> change.impact = impact) changes in
  let summary =
    if has Breaking then "major change"
    else if has Review then "review required"
    else if has Addition then "additions only (minor candidate)"
    else "no checked API changes (patch candidate)"
  in
  Printf.printf "%s: %s\n" (name current) summary;
  List.iter
    (fun { impact; message } ->
      let kind =
        match impact with
        | Breaking -> "breaking"
        | Review -> "review"
        | Addition -> "addition"
      in
      Printf.printf "  %s: %s\n" kind message)
    changes;
  Ok ()

let cmd =
  let directory =
    Arg.(
      value & pos 0 dir "."
      & info [] ~docv:"DIR"
          ~doc:"Local package directory containing midnite.toml.")
  in
  let package i docv =
    Arg.(
      required
      & pos i (some dir) None
      & info [] ~docv ~doc:"Local package directory containing midnite.toml.")
  in
  let check =
    Cmd.make
      (Cmd.info "check" ~doc:"Check every exposed module of a local package")
      Term.(const check $ directory)
  in
  let diff =
    Cmd.make
      (Cmd.info "diff"
         ~doc:
           "Compare the checked APIs of two local versions of the same package"
         ~man:
           [
             `S Manpage.s_description;
             `P
               "Checks both trees with this compiler. Reports source \
                compatibility findings, not behavioural guarantees. Version \
                suggestions assume a stable API. A successful comparison exits \
                successfully even if there are breaking changes.";
           ])
      Term.(const diff $ package 0 "OLD" $ package 1 "NEW")
  in
  Cmd.group
    (Cmd.info "package"
       ~doc:
         "Check local packages without fetching or executing code \
          (experimental)")
    [ check; diff ]
