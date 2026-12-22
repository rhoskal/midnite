open Lsp.Types
module Outline = Analysis.Outline

let ( let* ) = Option.bind

let range position (at : Common.Location.t) =
  let* start = position at.span.start in
  let* end_ = position at.span.stop in
  Some (Range.create ~start ~end_)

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
        (MarkupKind.Markdown, "```midnite\n" ^ item.declaration ^ "\n```")
      else (PlainText, item.declaration)
    in
    let value =
      match item.doc with
      | None -> signature
      | Some doc -> signature ^ "\n\n" ^ doc
    in
    let contents = `MarkupContent (MarkupContent.create ~kind ~value) in
    Some (Hover.create ~range ~contents ())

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
