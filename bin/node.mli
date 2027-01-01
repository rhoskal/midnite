(** Node.js process management for [midnite run] and [midnite test]. *)

val run :
  ?allow_read:string list ->
  ?allow_write:string list ->
  ?allow_env:string list ->
  ?allow_listen:Host.Endpoint.t list ->
  ?argv:string list ->
  runner:string ->
  (string * string) list ->
  (int, string) result
(** [run ~runner files] writes [files] as {!Cli.write_module} does, alongside
    the generated [runner] and the Node.js launcher. It runs the launcher and
    removes the directory again, whatever happened. [argv] holds only the
    program's arguments. The four grants are independent and empty by default.
    Supply [allow_listen] for a listening action even without grants: it asks
    the host to distinguish an invalid endpoint from a denial. The result is the
    exit code of [node]. An interrupt is forwarded to the child, which can
    finish cleanup before exiting. An [Error] is a file that could not be
    written, or [node] itself not being there. *)

val run_checks :
  Javascript.Codegen.checks list ->
  (In_channel.t -> 'a) ->
  (int * 'a, string) result
(** [run_checks batches read] runs [batches] in one Node.js process without
    arguments or grants. [read] consumes the reports of
    {!Javascript.Codegen.sequence} on a pipe through end of file. Returns the
    exit code and the result of [read]. *)
