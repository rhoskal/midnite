(** Present compiler declarations in the formats advertised by one client. *)

open Lsp.Types

val hover :
  client:ClientCapabilities.t ->
  Documents.document ->
  Checks.resolution ->
  Hover.t option
(** Capture this document's text on the protocol domain. The returned function
    can present the checked signature and docs on either domain. *)

val completion :
  client:ClientCapabilities.t ->
  Documents.document ->
  Editor.Assist.t ->
  [ `List of CompletionItem.t list | `CompletionList of CompletionList.t ]
  option
(** Capture positions on the protocol domain. Replace only the name or argument
    label at the cursor. Mark deprecated items in the form the client supports.
*)

val signature :
  client:ClientCapabilities.t ->
  Documents.document ->
  Editor.Assist.t ->
  SignatureHelp.t option
(** The active call, with either label offsets or parameter text. *)

val symbols :
  client:ClientCapabilities.t ->
  Documents.document ->
  [ `DocumentSymbol of DocumentSymbol.t list
  | `SymbolInformation of SymbolInformation.t list ]
  option
(** Parse the current document independently of background checking. Flat
    clients receive name locations with the enclosing symbol's name. *)
