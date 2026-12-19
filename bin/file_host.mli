(** The connection between a runner and its file host. *)

val serve : Host.Files.t -> (int -> int) -> int
(** [serve files start] calls [start] with the number of a descriptor to pass to
    Node.js. It answers file requests on that connection under [files] until the
    runner closes it and returns the child process ID given by [start]. Reads
    may overlap. A write runs alone, and every worker is joined before [serve]
    returns. Standard input, output and error remain those of the command. *)
