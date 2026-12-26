(** Test driver for the jobs fixture. [select] writes a proposed lock to stdout.
    [replay] checks the app using only the mutable project and the exact
    dependency bytes verified against a lock on stdin. *)
