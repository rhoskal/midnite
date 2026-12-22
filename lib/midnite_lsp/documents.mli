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

val notify : t -> Jsonrpc.Notification.t -> t
(** Apply open, change, save and close notifications in order. Changes must
    advance the version and every edit must have a valid range in the result of
    the preceding edit. A save can supply the text but not a new version.
    Earlier versions remain valid for anyone still holding them. *)

val range : document -> Common.Location.span -> Lsp.Types.Range.t option
(** Convert a half-open byte span in this document to a UTF-16 range. [None] for
    invalid offsets, including the middle of a CRLF, or malformed text. *)

val offset : document -> Lsp.Types.Position.t -> int option
(** Convert a UTF-16 position in the same version back to a UTF-8 byte offset.
    Columns past the end of a line select its end. A negative position or a
    split surrogate pair has no offset. *)
