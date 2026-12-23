(** The connection between a runner and the command holding its grants. *)

val serve :
  Host.Files.t ->
  env:string list ->
  listen:Host.Endpoint.t list ->
  (int -> int) ->
  int
(** [serve files ~env ~listen start] calls [start] with the number of a
    descriptor to pass to Node.js. It answers file requests under [files],
    environment reads for the exact names in [env] and authorization requests
    for the exact endpoints in [listen]. When the runner closes the connection
    it returns the child process ID given by [start]. Inspections and reads may
    overlap. File changes run alone. Every worker is joined before [serve]
    returns. Standard input, output and error remain those of the command. *)
