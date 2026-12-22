(** Operations relative to open directories, shared by the compiler and the file
    host. Names are single components, never paths. No lookup follows a symbolic
    link. Failures raise [Unix.Unix_error]. *)

(** [Write] can open an existing file. [Create] requires a fresh name. *)
type mode = Read | Write | Create

val is_directory_at : Unix.file_descr -> string -> bool
(** Distinguish a directory from a regular file with a single link. Other kinds
    of entry are refused. *)

val directory_at : Unix.file_descr -> string -> Unix.file_descr
(** Open a child directory. *)

val file_at : Unix.file_descr -> string -> mode -> Unix.file_descr
(** Open a file without truncating it. *)

val using : Unix.file_descr -> (Unix.file_descr -> 'a) -> 'a
(** Close the descriptor when the callback returns or raises. *)

val names : Unix.file_descr -> string list
(** All entries except [.] and [..], as spelled on disk. *)

val read_all : Unix.file_descr -> string
(** Read from the current offset through EOF without translating line endings.
*)

val write_all : Unix.file_descr -> string -> unit
(** Write the entire string at the current offset. *)

val discard_at : Unix.file_descr -> string -> Unix.file_descr -> unit
(** Best-effort cleanup of a freshly created entry. Don't remove a different
    entry that has taken the name. *)

val with_existing : string -> (Unix.file_descr -> 'a) -> 'a
(** Walk a compiler input path without creating directories. Lend the open
    directory to the callback. *)

val with_destination : string -> (Unix.file_descr -> 'a) -> 'a
(** Walk the compiler's destination path, creating only the last directory if
    missing. The callback borrows the open directory. A newly created directory
    has the cleanup behaviour of {!with_new_directory}. *)

val with_new_directory :
  Unix.file_descr -> string -> (Unix.file_descr -> 'a) -> 'a
(** Create a fresh child directory for the callback. If it raises, try to remove
    the directory, but only if still in place and empty. *)

val with_new_file : Unix.file_descr -> string -> string -> (unit -> 'a) -> 'a
(** Create and fill a fresh file. If writing or the callback raises, try to
    remove just this file. *)
