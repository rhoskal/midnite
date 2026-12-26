(** Review copy for the selection experiment, not a Midnite file format. *)

val encode : Selection.lock -> string
(** Include both sets of root requirements, authorities, exact releases, edges
    and file digests. There are no paths, endpoints, credentials or publisher
    permissions. *)

val decode : string -> (Selection.lock, string) result
(** Read untrusted data. A successful parse grants no access: the result must
    still pass {!Selection.replay} with the current project and policy. *)
