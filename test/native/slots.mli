(** Storage experiment for one native callback. Only values that cross a
    possible wait get homes. A home must also work while running, between the
    waits. Resumable loops can have one direct back edge. *)

type t

val plan : Semantics.Liveness.t -> Semantics.Ordered.func -> t
(** Plan one invocation, not the functions it creates. Supports the callback
    emitter's subset of Ordered. *)

val width : t -> int
(** Number of reusable slots, including homes for parameters that cross waits.
    Excludes outgoing arguments, handlers and ordinary locals. *)

val home : t -> Semantics.Ordered.name -> int option
(** [None] for an ordinary local. *)

type point = { index : int; capacity : int }
(** Local number of a [Resume] site and the prefix of slots sufficient to run
    the rest of the invocation. Not necessarily in emission order. *)

val point : t -> Semantics.Ordered.call -> point
(** Look up a [Resume] site in this function. *)

type range = { slot : int; first : int; last : int }
(** A slot contains a live input at points [first] through [last] inclusive. A
    slot can have several ranges, even for the same name. *)

val ranges : t -> range list
(** All ranges, ordered by [first], not a list of inputs per point. *)
