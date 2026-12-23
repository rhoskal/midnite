(** Inspect the call sites in a checked Midnite definition before code
    generation. Run with a source file and a top-level function or value name.
    With [--ordered], show the computations, closure captures and live inputs to
    each possible resumption. Both views include calls inside closures; neither
    is a trace of execution. *)
