(** The [midnite test] command. *)

val cmd : (unit, string) result Cmdliner.Cmd.t
(** Select, check and run application tests and executable documentation. *)
