(** Logical values needed by closures and unfinished callers in an ordered
    definition. These are neither GC roots at arbitrary allocation points nor an
    ownership or frame layout analysis. *)

(** A local binding, intermediate result or implicit parameter. Globals and
    literals are always available. This excludes runtime state such as dynamic
    handlers, and inputs needed only by the callee. *)
type item = Local of Ordered.name | Evidence of int

module Values : Set.S with type elt = item

type wait =
  | Immediate  (** The call cannot park its caller. It can still fail. *)
  | Forward  (** A possible wait with no work left in this invocation. *)
  | Resume of Values.t
      (** Work remains. Even [Resume empty] needs a place to continue, e.g. the
          addition in [job() + 1]. The answer arrives on resumption. *)

type t

val analyze : Ordered.definition -> t
(** Work backwards from the destinations, including the next turn of a loop.
    Query the result only with sites in this definition. *)

val at_call : t -> Ordered.call -> wait
(** Whether the call can park this invocation, and what remains if it does.
    [Immediate] in a plain caller doesn't change a general callee's convention.
    The handlers in effect at the call are separate from the caller's locals. *)

val captures : t -> Ordered.func -> Values.t
(** Lexical inputs to a function, not its arguments, its own evidence parameters
    or the state supplied on admission to a handler answer. *)
