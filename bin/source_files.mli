(** Selecting project sources for [fmt] and [lint]. *)

val paths : string list Cmdliner.Term.t
(** Positional files, directories or project roots. *)

val description : string
(** The selection rules for the command's manual. *)

exception Problem of string
(** A problem with one input, ready to report. *)

val at : string -> (unit -> 'a) -> 'a
(** Convert file access or replacement failures to a {!Problem} naming the path.
*)

val collect :
  ?directory_error:string ->
  string list ->
  (string -> Host.Replacement.source -> 'a list) ->
  'a list * string list
(** [collect paths process] calls [process] once per selected file in path
    order, collecting its results and any {!Problem}s separately. No paths
    selects the current project. Supply [directory_error] to accept only files.
*)
