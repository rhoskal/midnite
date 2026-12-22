open Lsp.Types
module Lint = Semantics.Lint
module Targets = Map.Make (Lsp.Uri)

type publication = { spelling : string; message : Jsonrpc.Notification.t }
type t = publication Targets.t

let empty = Targets.empty

let findings ~related (snapshot : Analysis.t) =
  let ( let* ) = Option.bind in
  let locate = Documents.location ~source:snapshot.source in
  let information (item : Common.Diagnostics.related) =
    let* location = locate item.location in
    Some (DiagnosticRelatedInformation.create ~location ~message:item.message)
  in
  let convert ?code severity (d : Common.Diagnostics.t) =
    let* { Location.uri; range } = locate d.location in
    let message =
      match d.hint with
      | None -> d.message
      | Some hint -> d.message ^ "\n\nhint: " ^ hint
    in
    let relatedInformation =
      if not related then None
      else
        match List.filter_map information d.related with
        | [] -> None
        | items -> Some items
    in
    let diagnostic =
      Diagnostic.create ~source:"midnite" ~range ~severity ?code
        ~message:(`String message) ?relatedInformation ()
    in
    Some (uri, diagnostic)
  in
  match Analysis.lint snapshot with
  | Error (Input _) -> [] (* Every entry comes from an open buffer. *)
  | Error (Diagnostic d) -> Option.to_list (convert Error d)
  | Ok warnings ->
      List.filter_map
        (fun ({ rule; diagnostic } : Lint.finding) ->
          convert ~code:(`String (Lint.id rule)) Warning diagnostic)
        warnings

let compare_diagnostics (a : Diagnostic.t) (b : Diagnostic.t) =
  match Lsp.Range.compare a.range b.range with
  | 0 -> compare a b
  | order -> order

(* Rebuild the contributions as one batch. Two entries may fail in the same
   import: don't clear it between checks or when just one caller closes. *)
let collect ~library ~files ~related documents =
  let unsaved =
    Documents.unsaved documents
    |> List.filter (fun (path, _) ->
        Filename.check_suffix path Frontend.Loader.extension)
  in
  let check (entry, _) =
    Analysis.check ~library ~files ~unsaved ~entry |> findings ~related
  in
  let add targets (uri, diagnostic) =
    Targets.update uri
      (fun ds -> Some (diagnostic :: Option.value ds ~default:[]))
      targets
  in
  List.concat_map check unsaved
  |> List.fold_left add Targets.empty
  |> Targets.map (List.sort_uniq compare_diagnostics)

(* The typed encoder normalizes URIs. Restore the client's spelling in the
   publication and its related locations, without changing the URI keys. *)
let notification ~spelling params =
  let message =
    Lsp.Server_notification.to_jsonrpc (PublishDiagnostics params)
  in
  let rec restore = function
    | `Assoc fields -> `Assoc (List.map field fields)
    | `List values -> `List (List.map restore values)
    | other -> other
  and field = function
    | "uri", `String value ->
        ("uri", `String (spelling (Lsp.Uri.of_string value)))
    | key, value -> (key, restore value)
  in
  let encode fields =
    Jsonrpc.Structured.t_of_yojson (restore (fields :> Yojson.Safe.t))
  in
  { message with params = Option.map encode message.params }

let refresh ~library ~files ~client ~documents previous =
  let related =
    Lsp.Capabilities.publish_diagnostics_related_information_support client
  in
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
    collect ~library ~files ~related documents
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
