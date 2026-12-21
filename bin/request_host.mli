(** The connection between a runner and the command holding its grants. *)

val serve : Host.Files.t -> env:string list -> (int -> int) -> int
(** [serve files ~env start] calls [start] with the number of a descriptor to
    pass to Node.js. It answers file requests under [files] and environment
    reads for the exact names in [env] until the runner closes the connection,
    then returns the child process ID given by [start]. Inspections and reads
    may overlap. File changes run alone. Every worker is joined before [serve]
    returns. Standard input, output and error remain those of the command. *)
