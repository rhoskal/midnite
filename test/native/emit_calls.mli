(** C emission for the native callback and control-flow experiments. *)

val integer : Z.t -> string
(** A C constant for the test drivers. Reject literals outside their fixed
    [int64_t] representation rather than truncating them. *)

val emit : out_channel -> Semantics.Ordered.definition -> unit
(** Write [entry_NAME] and the local functions for one test fixture. Each
    function shares its code between entry and resumption. The drivers provide
    the storage and the responses to callbacks. *)
