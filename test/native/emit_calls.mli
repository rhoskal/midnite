(** C emission for the native callback and control-flow experiments. *)

val emit : out_channel -> Semantics.Ordered.definition -> unit
(** Write [entry_NAME] and the local functions for one test fixture. Each
    function shares its code between entry and resumption. The drivers provide
    the storage and the responses to callbacks. *)
