(** The host's file operations. Only a grant from the caller can give a program
    access. The compiler's own reads and writes do not use this interface. *)

type t
(** The grants of one invocation. *)

(** Reasons for a file operation to fail. The caller knows the path it
    requested, not the paths of the grants. *)
type error =
  | Denied
  | Missing
  | NotDirectory
  | IsDirectory
  | InvalidUtf8
  | ReadFailed
  | WriteFailed

(** Exclusive creation reports an occupied name separately. *)
type create_error = AlreadyExists | CannotCreate of error

(** The kinds of path the host admits. *)
type kind = Regular | Directory

val with_grants :
  ?workspace:string -> read:string list -> write:string list -> (t -> 'a) -> 'a
(** [with_grants ~read ~write run] supplies [run] with separate grants. [read]
    permits inspection, listing and reading. [write] permits saving files. An
    existing directory grants its tree. A file name, even of a file yet to be
    made, grants only that name in its directory. Relative paths are from the
    working directory at invocation. Both grants and requests use absolute
    components after reducing [.] and [..]. An inaccessible grant gives no
    access. No lookup follows symbolic links. The host holds the directories
    open until [run] finishes. [workspace] is the command's private directory
    for this invocation, not a program grant. Hosts that need it cannot publish
    without it. *)

val kind : t -> string -> (kind, error) result
(** [kind files path] inspects a path under a read grant without opening the
    file or listing the directory. A regular file must have a single hard link,
    but its contents need not be readable or UTF-8. *)

val list : t -> string -> (string list, error) result
(** [list files directory] gives the immediate names in [directory], without [.]
    and [..]. Requires a read grant for the directory. *)

val read : t -> string -> (string, error) result
(** [read files path] reads a regular file as UTF-8, with no translation. Files
    with multiple hard links are refused, as they are for {!write}. *)

val write : t -> string -> contents:string -> (unit, error) result
(** [write files path ~contents] replaces the contents of a regular file or
    creates it in an existing directory. This does not grant a read. A failed
    write may have changed the file. *)

val create : t -> string -> contents:string -> (unit, create_error) result
(** [create files path ~contents] needs a write grant but no read grant. It
    creates a new file in an existing directory, never replacing a file. The
    name is claimed before writing, so a failure may leave a partial file. *)

val publish : t -> string -> contents:string -> (unit, create_error) result
(** [publish files path ~contents] needs the same grant as {!create} but makes
    the complete file visible in one step, never replacing a file. Unsupported
    publication gives [CannotCreate WriteFailed]. The name is not guaranteed to
    survive a system crash. *)
