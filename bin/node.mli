(** Node.js process management for [midnite run] and [midnite test]. *)

val run :
  ?allow_read:string list ->
  ?allow_write:string list ->
  ?allow_env:string list ->
  ?allow_listen:Host.Endpoint.t list ->
  ?argv:string list ->
  Javascript.Runner.runnable ->
  (int, string) result
(** [run program] writes the ES modules of [program] to a temporary directory,
    runs the launcher and removes the directory again, whatever happened. [argv]
    holds only the program's arguments. The four grants are independent and
    empty by default. A listening action always asks the host to distinguish an
    invalid endpoint from a denial, even without grants. The result is the exit
    code of [node]. An interrupt is forwarded to the child, which can finish
    cleanup before exiting. An [Error] is a file that could not be written, or
    [node] itself not being there. *)

val run_checks :
  Javascript.Runner.checks list ->
  (In_channel.t -> 'a) ->
  (int * 'a, string) result
(** [run_checks batches read] runs [batches] in one Node.js process without
    arguments or grants. [read] consumes the reports of
    {!Javascript.Runner.sequence} on a pipe through end of file. Returns the
    exit code and the result of [read]. *)
