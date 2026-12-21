(** The [midnite init] command. *)

val cmd : (unit, string) result Cmdliner.Cmd.t
(** Start an application and a test in the current or named directory. *)
