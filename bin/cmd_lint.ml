open Cmdliner
open Common
module Lint = Semantics.Lint

type report = { location : Location.t; rule : Lint.rule option; text : string }

let report ?rule ~source (diagnostic : Diagnostics.t) =
  let label = Option.map (fun rule -> "lint[" ^ Lint.id rule ^ "]") rule in
  let text = Diagnostics.render ?label ~source diagnostic in
  { location = diagnostic.location; rule; text }

let check path original =
  let source = Host.Replacement.contents original in
  match Cli.check_source ~source path with
  | Error (Input message) -> raise (Source_files.Problem message)
  | Error (Diagnostic { source; diagnostic }) -> [ report ~source diagnostic ]
  | Ok file ->
      Lint.check file
      |> List.map (fun (f : Lint.finding) ->
          report ~rule:f.rule ~source f.diagnostic)

let run paths =
  let reports, problems = Source_files.collect paths check in
  List.iter prerr_endline problems;
  (* Several entries can fail at the same place in a shared dependency. *)
  let key r =
    ( r.location.filename,
      r.location.span.start,
      Option.map Lint.id r.rule,
      r.text )
  in
  let reports = List.sort_uniq (fun a b -> compare (key a) (key b)) reports in
  List.iter (fun r -> prerr_endline r.text) reports;
  if problems <> [] || List.exists (fun r -> Option.is_none r.rule) reports then
    Error "could not lint all selected sources"
  else if reports <> [] then exit 1
  else Ok ()

let cmd =
  let doc =
    "Check Midnite sources for missing predicate suffixes and unused parameters"
  in
  let exits =
    Cmd.Exit.(info 1 ~doc:"Lint found at least one issue." :: defaults)
  in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Type check every selected file and its imports. Report lint findings \
         only in the selected files. No code is run and no files are changed.";
      `P Source_files.description;
      `P
        "Report findings on standard error in source order. Exit silently with \
         0 when clean, with 1 for findings, or with 123 if any file could not \
         be checked.";
    ]
  in
  let info = Cmd.info "lint" ~doc ~exits ~man in
  Cmd.make info Term.(const run $ Source_files.paths)
