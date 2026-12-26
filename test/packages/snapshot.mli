(** Compiler input for both the replay and acceptance experiments. *)

type input = Frontend.Workspace.source * Selection.files
(** A bound manifest and the absolute source names and bytes to serve. *)

val bind :
  directory:string -> Selection.release * Selection.files -> input option
(** Mount a verified release inventory under [directory]. [None] means the
    manifest is missing. Invalid declarations or requests raise
    [Common.Diagnostics.Error] as for [Frontend.Workspace.bind]. *)

val load :
  library:(string * string) list ->
  root:input ->
  dependencies:input list ->
  (Frontend.Loader.package, Common.Diagnostics.t) result
(** Check imports using only the supplied bytes. No filesystem reads, workspace
    catalogue or fallback. The root can be the mutable client or an accepted
    release. *)
