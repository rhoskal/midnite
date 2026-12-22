open Lsp.Types
module Refactor = Analysis.Refactor

let versioned (client : ClientCapabilities.t) =
  match client.workspace with
  | Some { workspaceEdit = Some { documentChanges = Some true; _ }; _ } -> true
  | _ -> false

let quick_fixes (client : ClientCapabilities.t) =
  versioned client
  &&
  match client.textDocument with
  | Some
      {
        codeAction =
          Some { codeActionLiteralSupport = Some { codeActionKind; _ }; _ };
        _;
      } ->
      List.mem CodeActionKind.QuickFix codeActionKind.valueSet
  | _ -> false

let references ~include_declaration ~offset t =
  let locate = Documents.location ~source:(Refactor.source t) in
  Option.map (List.filter_map locate)
    (Refactor.references t ~include_declaration ~offset)

let prepare ~offset t =
  let ( let* ) = Option.bind in
  let* site = Refactor.prepare t ~offset in
  let* loc = Documents.location ~source:(Refactor.source t) site in
  Some (`Range loc.range)

let ( let* ) = Result.bind

(* A null version would allow the client to apply edits to a different file
   than the one we checked. Require a version for every single replacement. *)
let workspace_edit documents locate edits =
  let module Files = Map.Make (String) in
  let add by_file (edit : Refactor.edit) =
    let* by_file = by_file in
    let* (loc : Location.t) =
      Option.to_result ~none:"Can't locate the original name." (locate edit.at)
    in
    let change =
      `TextEdit (TextEdit.create ~range:loc.range ~newText:edit.text)
    in
    let* doc, changes =
      match Files.find_opt edit.at.filename by_file with
      | Some existing -> Ok existing
      | None -> (
          match Documents.find documents loc.uri with
          | Some { path = Some path; contents; _ } when path = edit.at.filename
            ->
              let version = Lsp.Text_document.version contents in
              Ok
                ( OptionalVersionedTextDocumentIdentifier.create ~uri:loc.uri
                    ~version (),
                  [] )
          | _ ->
              Error
                (Printf.sprintf "Open `%s` to include its edits in the rename."
                   edit.at.filename))
    in
    Ok (Files.add edit.at.filename (doc, change :: changes) by_file)
  in
  let* files = List.fold_left add (Ok Files.empty) edits in
  let documentChanges =
    Files.bindings files
    |> List.map (fun (_, (textDocument, edits)) ->
        `TextDocumentEdit
          (TextDocumentEdit.create ~textDocument ~edits:(List.rev edits)))
  in
  Ok (WorkspaceEdit.create ~documentChanges ())

let rename ~documents ~name ~offset t =
  let locate = Documents.location ~source:(Refactor.source t) in
  Option.map
    (fun result -> Result.bind result (workspace_edit documents locate))
    (Refactor.rename t ~offset ~name)

let actions ~documents ~selection t =
  let ( let* ) = Option.bind in
  let locate = Documents.location ~source:(Refactor.source t) in
  let action ({ finding; title; edits } : Refactor.fix) =
    let* edit = Result.to_option (workspace_edit documents locate edits) in
    let* location = locate finding.diagnostic.location in
    let diagnostics = [ Diagnostics.warning location.range finding ] in
    Some
      (`CodeAction
         (CodeAction.create ~kind:QuickFix ~title ~edit ~diagnostics ()))
  in
  Some (List.filter_map action (Refactor.fixes t selection))
