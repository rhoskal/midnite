module Text = Lsp.Text_document
module By_uri = Map.Make (Lsp.Uri)

type document = { uri : string; path : string option; contents : Text.t }
type t = document By_uri.t
type event = Opened | Changed | Saved | Closed

let empty = By_uri.empty
let find documents uri = By_uri.find_opt uri documents
let make_text = Text.make ~position_encoding:`UTF16

let unsaved documents =
  By_uri.fold
    (fun _ document files ->
      match document.path with
      | None -> files
      | Some path -> (path, Text.text document.contents) :: files)
    documents []

let range_of_contents contents (span : Common.Location.span) =
  let text = Text.text contents in
  let splits_crlf i =
    i > 0 && i < String.length text && text.[i - 1] = '\r' && text.[i] = '\n'
  in
  if splits_crlf span.start || splits_crlf span.stop then None
  else
    try
      Some
        (Text.range_of_utf8_offsets contents ~start_offset:span.start
           ~end_offset:span.stop)
    with Invalid_argument _ | Text.Invalid_utf _ -> None

let range document = range_of_contents document.contents

let location ~source (at : Common.Location.t) =
  let open Lsp.Types in
  let ( let* ) = Option.bind in
  (* Embedded modules have synthetic, relative paths, not file URIs. *)
  if Filename.is_relative at.filename then None
  else
    let* text = source at.filename in
    let uri = Lsp.Uri.of_path at.filename in
    let textDocument =
      TextDocumentItem.create ~uri ~text ~languageId:(Other "midnite")
        ~version:0
    in
    let contents = make_text { textDocument } in
    let* range = range_of_contents contents at.span in
    Some (Location.create ~uri ~range)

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

(* Uri.to_path accepts non-file schemes and ignores queries and fragments.
   A virtual document must not shadow a local file with the same path. *)
let local_path ?original uri =
  let spelling =
    match original with Some s -> s | None -> Lsp.Uri.to_string uri
  in
  if not (String.starts_with ~prefix:"file:/" spelling) then None
  else
    let path = Lsp.Uri.to_path uri in
    if
      Filename.is_relative path
      || String.starts_with ~prefix:"//" path
      || String.contains path '\000'
      || Option.is_some (Lsp.Uri.query uri)
      || Option.is_some (Lsp.Uri.fragment uri)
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
let rec apply document = function
  | [] -> Some document
  | change :: rest when valid document change ->
      let contents = Text.apply_content_changes document.contents [ change ] in
      apply { document with contents } rest
  | _ -> None

let event documents message =
  let ( let* ) = Option.bind in
  match Lsp.Client_notification.of_jsonrpc message with
  | Ok (TextDocumentDidOpen params)
    when not (By_uri.mem params.textDocument.uri documents) ->
      let uri = original_uri message in
      let path = local_path ~original:uri params.textDocument.uri in
      Some (Opened, { uri; path; contents = make_text params })
  | Ok (TextDocumentDidChange { textDocument; contentChanges }) ->
      let* document = find documents textDocument.uri in
      let version = textDocument.version in
      if version <= Text.version document.contents then None
      else
        let contents = Text.set_version document.contents ~version in
        let* changed = apply { document with contents } contentChanges in
        Some (Changed, changed)
  | Ok (DidSaveTextDocument { textDocument; text }) ->
      let* document = find documents textDocument.uri in
      let* saved =
        match text with
        | None -> Some document
        | Some text ->
            apply document [ `TextDocumentContentChangeWholeDocument { text } ]
      in
      Some (Saved, saved)
  | Ok (TextDocumentDidClose { textDocument }) ->
      let* document = find documents textDocument.uri in
      Some (Closed, document)
  | Ok _ | Error _ -> None

let notify documents message =
  match event documents message with
  | None -> (documents, None)
  | Some (kind, document) as event ->
      let uri = Text.documentUri document.contents in
      let documents =
        match kind with
        | Closed -> By_uri.remove uri documents
        | Opened | Changed | Saved -> By_uri.add uri document documents
      in
      (documents, event)
