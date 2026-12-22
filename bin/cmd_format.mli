(** Format a selection of source files, check it without writing or format a
    single editor buffer. *)

val cmd : (unit, string) result Cmdliner.Cmd.t
