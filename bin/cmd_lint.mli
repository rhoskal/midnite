(** Lint a selection of Midnite sources without running or modifying them. *)

val cmd : (unit, string) result Cmdliner.Cmd.t
