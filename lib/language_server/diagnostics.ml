open Lsp.Types
open Editor
module Lint = Semantics.Lint
module Targets = Map.Make (Lsp.Uri)

type findings = (Lsp.Uri.t * Diagnostic.t) list
type publication = { spelling : string; message : Jsonrpc.Notification.t }
type t = publication Targets.t

let empty = Targets.empty

let diagnostic ?code ?relatedInformation severity range
    (d : Common.Diagnostics.t) =
  let message =
    match d.hint with
    | None -> d.message
    | Some hint -> d.message ^ "\n\nhint: " ^ hint
  in
  Diagnostic.create ~source:"midnite" ~range ~severity ?code
    ~message:(`String message) ?relatedInformation ()

let warning range ({ rule; diagnostic = d } : Lint.finding) =
  diagnostic ~code:(`String (Lint.id rule)) Warning range d

let findings ~client (snapshot : Analysis.t) =
  let related =
    Lsp.Capabilities.publish_diagnostics_related_information_support client
  in
  let ( let* ) = Option.bind in
  let physical = Analysis.location snapshot in
  let locate = Documents.location ~source:snapshot.source in
  let information (item : Common.Diagnostics.related) =
    let* location = locate (physical item.location) in
    Some (DiagnosticRelatedInformation.create ~location ~message:item.message)
  in
  let convert (d : Common.Diagnostics.t) =
    let* { Location.uri; range } = locate (physical d.location) in
    let relatedInformation =
      if not related then None
      else
        match List.filter_map information d.related with
        | [] -> None
        | items -> Some items
    in
    Some (uri, diagnostic ?relatedInformation Error range d)
  in
  match Analysis.lint snapshot with
  | Error (Input { path; _ }) when Filename.is_relative path -> []
  | Error (Input { path; message }) ->
      (* A source can disappear from the library while another one is open.
         There are no source bytes from which to select a range. *)
      let range =
        Range.create ~start:Lsp.Position.zero ~end_:Lsp.Position.zero
      in
      let diagnostic =
        Diagnostic.create ~source:"midnite" ~range ~severity:Error
          ~message:(`String message) ()
      in
      [ (Lsp.Uri.of_path path, diagnostic) ]
  | Error (Diagnostic d) -> Option.to_list (convert d)
  | Ok warnings ->
      List.filter_map
        (fun (finding : Lint.finding) ->
          let* { Location.uri; range } =
            locate (physical finding.diagnostic.location)
          in
          Some (uri, warning range finding))
        warnings

let has_warning findings ~path ~range =
  let uri = Lsp.Uri.of_path path in
  List.exists
    (fun (target, (d : Diagnostic.t)) ->
      Lsp.Uri.compare uri target = 0
      && d.severity = Some Warning
      && Lsp.Range.overlaps range d.range ~touching:true)
    findings

let compare_diagnostics (a : Diagnostic.t) (b : Diagnostic.t) =
  match Lsp.Range.compare a.range b.range with
  | 0 -> compare a b
  | order -> order

(* Two entries may fail in the same import. Merge their contributions before
   deciding what to clear, including when just one caller closes. *)
let collect entries =
  let add targets (uri, diagnostic) =
    Targets.update uri
      (fun ds -> Some (diagnostic :: Option.value ds ~default:[]))
      targets
  in
  List.fold_left (List.fold_left add) Targets.empty entries
  |> Targets.map (List.sort_uniq compare_diagnostics)

(* The typed encoder normalizes URIs. Restore the client's spelling in the
   publication and its related locations, without changing the URI keys. *)
let notification ~spelling params =
  let message =
    Lsp.Server_notification.to_jsonrpc (PublishDiagnostics params)
  in
  let encode fields =
    let spelling value = spelling (Lsp.Uri.of_string value) in
    Documents.restore_uris ~spelling (fields :> Yojson.Safe.t)
    |> Jsonrpc.Structured.t_of_yojson
  in
  { message with params = Option.map encode message.params }

let publish ~client ~documents entries previous =
  let versions =
    match Lsp.Capabilities.publish_diagnostics client with
    | Some { versionSupport = Some true; _ } -> true
    | _ -> false
  in
  let spelling uri =
    match Documents.find documents uri with
    | Some document -> document.uri
    | None -> (
        (* A close can be what clears a diagnostic. *)
        match Targets.find_opt uri previous with
        | Some last -> last.spelling
        | None -> Lsp.Uri.to_string uri)
  in
  let publish uri diagnostics =
    let version =
      match Documents.find documents uri with
      | Some d when versions -> Some (Lsp.Text_document.version d.contents)
      | _ -> None
    in
    let params =
      PublishDiagnosticsParams.create ~uri ?version ~diagnostics ()
    in
    notification ~spelling params
  in
  let current =
    collect entries
    |> Targets.mapi (fun uri ds ->
        { spelling = spelling uri; message = publish uri ds })
  in
  let changed uri old next =
    if old = next then None
    else
      match next with Some p -> Some p.message | None -> Some (publish uri [])
  in
  let changes = Targets.merge changed previous current in
  (current, List.map snd (Targets.bindings changes))
