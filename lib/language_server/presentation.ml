open Lsp.Types
open Editor

let ( let* ) = Option.bind

let range position (at : Common.Location.t) =
  let* start = position at.span.start in
  let* end_ = position at.span.stop in
  Some (Range.create ~start ~end_)

(* A signature or a block of examples isn't a source file. Clients that
   use only the first word of the Markdown info string still see Midnite. *)
let snippet = "midnite doc"

let doc_text ~markdown doc =
  if markdown then Docs.Comment.markdown ~example_language:snippet doc
  else Docs.Comment.plain_text doc

let hover ~client document =
  (* Capture the bytes on the protocol domain. The callback can run on the
     worker without touching the mutable text zipper. *)
  let position = Documents.positions document in
  let markdown =
    Lsp.Capabilities.supports_markdown
      (Lsp.Capabilities.hover_content_format client)
  in
  fun ({ occurrence = item; _ } : Checks.resolution) ->
    let* range = range position item.location in
    let kind, signature =
      if markdown then
        ( MarkupKind.Markdown,
          "```" ^ snippet ^ "\n" ^ item.declaration ^ "\n```" )
      else (PlainText, item.declaration)
    in
    let value =
      match item.doc with
      | None -> signature
      | Some doc -> signature ^ "\n\n" ^ doc_text ~markdown doc
    in
    let contents = `MarkupContent (MarkupContent.create ~kind ~value) in
    Some (Hover.create ~range ~contents ())

let documentation formats doc =
  let markdown = Lsp.Capabilities.supports_markdown formats in
  let value = doc_text ~markdown doc in
  if markdown then `MarkupContent (MarkupContent.create ~kind:Markdown ~value)
  else `String value

let completion ~client document =
  let position = Documents.positions document in
  let doc =
    documentation (Lsp.Capabilities.completion_documentation_format client)
  in
  let deprecation =
    match Lsp.Capabilities.completion_tag_support client with
    | Some tags when List.mem CompletionItemTag.Deprecated tags ->
        (Some [ CompletionItemTag.Deprecated ], None)
    | _ when Lsp.Capabilities.completion_deprecated_support client ->
        (None, Some true)
    | _ -> (None, None)
  in
  let kind : Assist.kind -> CompletionItemKind.t = function
    | Module -> Module
    | Type -> Class
    | Constructor -> Constructor
    | Function -> Function
    | Value -> Variable
    | Parameter | Field -> Field
  in
  fun (result : Assist.t) ->
    let* { replace; items } = result.completion in
    let* start = position replace.start in
    let* end_ = position replace.stop in
    let range = Range.create ~start ~end_ in
    let item (i : Assist.item) =
      let textEdit = `TextEdit (TextEdit.create ~range ~newText:i.insert) in
      let tags, deprecated =
        match Option.bind i.doc Docs.Comment.source with
        | Some { deprecated = Some _; _ } -> deprecation
        | _ -> (None, None)
      in
      CompletionItem.create ~label:i.name ~kind:(kind i.kind) ?detail:i.detail
        ?documentation:(Option.map doc i.doc) ?tags ?deprecated ~textEdit ()
    in
    Some (`List (List.map item items))

let signature ~client _ (result : Assist.t) =
  let* { label; parameters; active; doc } = result.signature in
  let formats = Lsp.Capabilities.signature_documentation_format client in
  let offsets = Lsp.Capabilities.signature_label_offset_support client in
  (* Signatures consist of ASCII names and punctuation. Give clients that
     support offsets unambiguous ranges even for repeated parameter types. *)
  let parameter start text =
    let stop = start + String.length text in
    let label = if offsets then `Offset (start, stop) else `String text in
    (stop + 2, ParameterInformation.create ~label ())
  in
  let _, parameters =
    List.fold_left_map parameter (String.index label '(' + 1) parameters
  in
  let options =
    let* document = client.textDocument in
    let* help = document.signatureHelp in
    help.signatureInformation
  in
  (* Before 3.18 an absent active parameter could only be omitted. A client
     can also support an active parameter on each individual signature. *)
  let activeParameter =
    match (active, options) with
    | None, Some { noActiveParameterSupport = Some true; _ } -> Some None
    | _ -> Option.map Option.some active
  in
  let individual =
    match options with
    | Some { activeParameterSupport = Some true; _ } -> activeParameter
    | _ -> None
  in
  let info =
    SignatureInformation.create ~label ~parameters ?activeParameter:individual
      ?documentation:(Option.map (documentation formats) doc)
      ()
  in
  Some
    (SignatureHelp.create ~activeSignature:0 ?activeParameter
       ~signatures:[ info ] ())

let kind : Outline.kind -> SymbolKind.t = function
  | Module -> Module
  | Type -> Enum
  | Constructor -> Constructor
  | Field -> Field
  | Effect | Constraint -> Interface
  | Operation -> Method
  | Implementation -> Class
  | Function -> Function
  | Value -> Constant

let symbols ~client (document : Documents.document) =
  let filename = Option.value document.path ~default:document.uri in
  let* symbols =
    Outline.parse ~filename (Lsp.Text_document.text document.contents)
  in
  let position = Documents.positions document in
  let selection (s : Outline.symbol) = range position s.name.location in
  if Lsp.Capabilities.document_symbol_hierarchical_support client then
    let rec nested (s : Outline.symbol) =
      let* start = position s.location.span.start in
      let* selectionRange = selection s in
      let children =
        match s.children with
        | [] -> None
        | cs -> Some (List.filter_map nested cs)
      in
      let* end_ = position s.location.span.stop in
      let range = Range.create ~start ~end_ in
      Some
        (DocumentSymbol.create ~kind:(kind s.kind) ~name:s.name.node ~range
           ~selectionRange ?children ())
    in
    Some (`DocumentSymbol (List.filter_map nested symbols))
  else
    (* A flat client has just one range. Jump to the name, not the keyword. *)
    let uri = Lsp.Text_document.documentUri document.contents in
    let rec flat ?containerName (s : Outline.symbol) =
      let name = s.name.node in
      let range = selection s in
      let children = List.concat_map (flat ~containerName:name) s.children in
      match range with
      | None -> children
      | Some range ->
          let location = Location.create ~uri ~range in
          SymbolInformation.create ~kind:(kind s.kind) ~name ~location
            ?containerName ()
          :: children
    in
    Some (`SymbolInformation (List.concat_map (fun s -> flat s) symbols))
