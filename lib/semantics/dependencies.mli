(** Two orders for the functions and values of one file. Imported names are
    already checked and initialized. *)

open Frontend

type t

val analyze : unresolved:(string -> bool) -> Ast.decl list -> t
(** Analyze the declarations in source order after checking for duplicate names.
    Reject value cycles, including those through annotated functions, before
    inference. [unresolved] says which names still need inference. *)

val groups : t -> Ast.decl list list
(** Inference order. Each group is a single value or mutually dependent
    functions in source order. Later evidence resolution cannot change it. *)

val provider : t -> string -> uses:string option -> unit
(** Register an implementation binding before resolving evidence. It calls the
    named function, or has no explicit callee for structural equality. *)

val mention : t -> string -> string -> unit
(** [mention t owner provider] records an implicit use of a local provider by a
    declaration or by another provider. *)

val initializers : t -> Ast.decl list
(** Values in dependency order after resolving evidence. Report any cycles
    introduced by implicit calls. *)
