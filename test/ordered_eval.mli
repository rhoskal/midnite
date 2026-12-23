(** Execute the evaluation tests directly from Ordered, discarding locals at
    every possible wait. This is a test oracle, not a backend or a scheduler. *)

val run : Semantics.Type_checker.program -> unit
(** Run all the registered tests of a checked suite. Fail on a non-passing check
    or an operation outside the subset used by the fixtures. *)
