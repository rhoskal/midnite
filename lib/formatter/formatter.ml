open Common

type error = Input of Diagnostics.t | Internal of string

let check ~filename original text =
  match Source.parse ~filename `Candidate text with
  | Error d ->
      Error
        (Internal
           ("cannot parse formatted source: "
           ^ Diagnostics.render ~source:text d))
  | Ok candidate ->
      if not (Structure.equal original.Source.program candidate.program) then
        Error (Internal "formatting changed the syntax tree")
      else if not (Source.same_spelling original candidate) then
        Error (Internal "formatting changed tokens, comments or documentation")
      else if Layout.print candidate <> text then
        Error (Internal "formatting the result again would change it")
      else Ok ()

let with_source ~filename source f =
  try
    match Source.parse ~filename `Original source with
    | Error problem -> Error (Input problem)
    | Ok original -> f original
  with
  | Stack_overflow -> Error (Internal "source is too deeply nested")
  | (Invalid_argument _ | Failure _) as exn ->
      Error (Internal (Printexc.to_string exn))

let verify ~filename ~source candidate =
  with_source ~filename source (fun original ->
      check ~filename original candidate)

let format ~filename source =
  with_source ~filename source (fun original ->
      let text = Layout.print original in
      if text = source then Ok source
      else Result.map (fun () -> text) (check ~filename original text))
