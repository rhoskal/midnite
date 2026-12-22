module Text = Lsp.Text_document
module By_uri = Map.Make (Lsp.Uri)

type document = { uri : string; path : string option; contents : Text.t }
type t = document By_uri.t

let empty = By_uri.empty
let find documents uri = By_uri.find_opt uri documents

let range document (span : Common.Location.span) =
  let text = Text.text document.contents in
  let splits_crlf i =
    i > 0 && i < String.length text && text.[i - 1] = '\r' && text.[i] = '\n'
  in
  if splits_crlf span.start || splits_crlf span.stop then None
  else
    try
      Some
        (Text.range_of_utf8_offsets document.contents ~start_offset:span.start
           ~end_offset:span.stop)
    with Invalid_argument _ | Text.Invalid_utf _ -> None

let offset document (position : Lsp.Position.t) =
  if position.line < 0 || position.character < 0 then None
  else
    try
      let byte = Text.absolute_position document.contents position in
      (* A column past the line can clamp back to its end. A column inside a
         surrogate pair can jump forward to the end instead: never edit there. *)
      match range document { start = 0; stop = byte } with
      | Some r when Lsp.Position.compare r.end_ position <= 0 -> Some byte
      | _ -> None
    with Text.Invalid_utf _ -> None

(* Uri.to_path also returns paths for non-file schemes, and of_string treats
   a missing scheme as file. Only admit explicit, local, absolute file URIs. *)
let local_path original uri =
  if not (String.starts_with ~prefix:"file:/" original) then None
  else
    let path = Lsp.Uri.to_path uri in
    if
      Filename.is_relative path
      || String.starts_with ~prefix:"//" path
      || String.contains path '\000'
    then None
    else Some path

(* The typed decoder has checked this field, but Uri.to_string would change
   the client's escaping. Keep the original beside the parsed URI. *)
let original_uri message =
  let open Yojson.Safe.Util in
  Jsonrpc.Notification.yojson_of_t message
  |> member "params" |> member "textDocument" |> member "uri" |> to_string

let valid document (change : Lsp.Types.TextDocumentContentChangeEvent.t) =
  match change with
  | `TextDocumentContentChangeWholeDocument _ -> true
  | `TextDocumentContentChangePartial { range; _ } ->
      let order = Lsp.Position.compare range.start range.end_ in
      order <= 0
      && Option.is_some (offset document range.start)
      && (order = 0 || Option.is_some (offset document range.end_))

(* Each range refers to the result of the preceding edit. Only install the
   new version if the entire notification applies. *)
let update ?version documents uri changes =
  let rec apply document = function
    | [] -> By_uri.add uri document documents
    | change :: rest when valid document change ->
        let contents =
          Text.apply_content_changes document.contents [ change ]
        in
        apply { document with contents } rest
    | _ -> documents
  in
  match (find documents uri, version) with
  | None, _ -> documents
  | Some document, None -> apply document changes
  | Some document, Some version ->
      if version <= Text.version document.contents then documents
      else
        let contents = Text.set_version document.contents ~version in
        apply { document with contents } changes

let notify documents message =
  match Lsp.Client_notification.of_jsonrpc message with
  | Ok (TextDocumentDidOpen params)
    when not (By_uri.mem params.textDocument.uri documents) ->
      let uri = original_uri message in
      let path = local_path uri params.textDocument.uri in
      let contents = Text.make ~position_encoding:`UTF16 params in
      By_uri.add params.textDocument.uri { uri; path; contents } documents
  | Ok (TextDocumentDidChange { textDocument; contentChanges }) ->
      update documents textDocument.uri ~version:textDocument.version
        contentChanges
  | Ok (DidSaveTextDocument { textDocument; text = Some text }) ->
      update documents textDocument.uri
        [ `TextDocumentContentChangeWholeDocument { text } ]
  | Ok (TextDocumentDidClose { textDocument }) ->
      By_uri.remove textDocument.uri documents
  | Ok _ | Error _ -> documents
