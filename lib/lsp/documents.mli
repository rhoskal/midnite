(** Text synchronized with one client. No file access or checking. *)

type document = private {
  uri : string;  (** The client's exact spelling at open, for replies. *)
  path : string option;  (** The decoded path for local file URIs only. *)
  contents : Lsp.Text_document.t;  (** Text and version at this point in time. *)
}

type t
(** The open documents, keyed by parsed URI, not filesystem path. *)

val empty : t
val find : t -> Lsp.Uri.t -> document option

val local_path : ?original:string -> Lsp.Uri.t -> string option
(** A path for a local file URI. Supply the client's [original] spelling to rule
    out implicit schemes when opening a document. *)

val restore_uris : spelling:(string -> string) -> Yojson.Safe.t -> Yojson.Safe.t
(** Restore original client spellings in the URI fields of an encoded reply or
    notification. *)

val unsaved : t -> (string * string) list
(** Local paths and current text for the compiler, including empty buffers. *)

type event = Opened | Changed | Saved | Closed

val notify : t -> Jsonrpc.Notification.t -> t * (event * document) option
(** Return the updated set and the affected document (before removal for a
    close). Ignored notifications return no event. Changes must advance the
    version and every edit must have a valid range in the result of the
    preceding edit. A save can supply the text but not a new version. Earlier
    versions remain valid for anyone still holding them. *)

val range : document -> Common.Location.span -> Lsp.Types.Range.t option
(** Convert a half-open byte span in this document to a UTF-16 range. [None] for
    invalid offsets, including the middle of a CRLF, or malformed text. *)

val positions : document -> int -> Lsp.Position.t option
(** Convert many UTF-8 byte offsets to UTF-16 positions in a single pass when
    called in source order. The returned cursor belongs to this version. *)

val location :
  source:(string -> string option) ->
  Common.Location.t ->
  Lsp.Types.Location.t option
(** Locate a compiler span in the exact source captured during checking, even
    for unopened imports. Only absolute file paths have locations. Use the
    returned function in source order to convert a whole file in one pass. *)

val offset : document -> Lsp.Types.Position.t -> int option
(** Convert a UTF-16 position in the same version back to a UTF-8 byte offset.
    Columns past the end of a line select its end. A negative position or a
    split surrogate pair has no offset. *)
