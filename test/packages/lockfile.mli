(** Review copy for the selection experiment, not a Midnite file format. *)

val pin : string -> (Scope.id * Selection.version) option
(** Read [authority:scope/name@major.minor.patch] with exactly the identity and
    version rules used in a release record. *)

val encode_releases : Selection.release list -> string
(** Test publisher inputs, without a lock or any project requirements. *)

val decode_releases : string -> (Selection.release list, string) result
(** Read release records with unique package/version pairs and nonempty
    requirement intervals. This is a codec, not authentication. The trust trial
    verifies the records before supplying them to the selector, separately from
    the proposed lock. *)

val json : Selection.lock -> Yojson.Basic.t
(** Embed the same lock in a local acceptance record. *)

val of_json : Yojson.Basic.t -> Selection.lock option
(** Read an embedded lock with the same checks as {!decode}. *)

val encode : Selection.lock -> string
(** Include both sets of root requirements, authorities, exact releases, edges
    and file digests. There are no paths, endpoints, credentials or publisher
    permissions. *)

val decode : string -> (Selection.lock, string) result
(** Read untrusted data. A successful parse grants no access: the result must
    still pass {!Selection.replay} with the current project and policy. *)
