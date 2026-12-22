(** Editing existing compiler inputs. This is not a runtime file grant. No
    lookup follows a link and no operation truncates the original. In addition
    to [Unix.Unix_error], operations can raise [Changed] or [Protected]. *)

type source
type staged

exception Changed
(** A directory, file, staged entry or its contents changed since inspection. *)

exception Protected of string
(** A replacement could lose metadata or bypass write protection. *)

val read : string -> source
(** Read a snapshot of a singly linked regular file. Does not require write
    permission or create any files. *)

val contents : source -> string

val identity : source -> int * int
(** Device and inode, to deduplicate overlapping paths. *)

val with_staged : source -> string -> (staged -> 'a) -> 'a
(** Write and close a fresh sibling before calling the callback. An unpublished
    sibling is removed on return or exception if still in place. The staged edit
    is only valid during the callback. *)

val check : staged -> unit
(** Recheck both entries. A batch can check every edit before publishing any. *)

val publish : staged -> unit
(** Recheck both entries and replace the source with a single rename. Not a
    transaction across files or a compare-and-swap with a concurrent writer. *)
