(** Atomic publication relative to a directory already authorized by [Files]. *)

type workspace
(** Private storage of one invocation. Not a program grant. *)

val with_workspace : string option -> (workspace -> 'a) -> 'a
(** Pin the command's private directory before starting the program on hosts
    that need one. Its absence cannot prevent other operations from running. *)

exception Occupied
(** A regular file already had the name or another writer took it. *)

exception Unavailable
(** The host could not stage or publish the file. *)

val at :
  workspace ->
  parent:Unix.file_descr ->
  name:string ->
  (Unix.file_descr -> (unit, 'e) result) ->
  (unit, 'e) result
(** [at workspace ~parent ~name write] calls [write] with an unnamed file. Only
    [Ok ()] lets the complete file take [name], a single component in [parent],
    without replacement. The descriptor belongs to [at]. Raises [Occupied],
    [Unavailable] or [Unix.Unix_error] on host failure. *)
