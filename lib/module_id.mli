(** A module belongs to its defining package even when that package is the entry
    project. Prefixes and aliases belong to an import, not to this key. Standard
    modules and manifest-free projects have no package; the loader reserves
    standard module names in every project. *)

type t = private { package : Package_id.t option; name : string }

val make : ?package:Package_id.t -> string -> t
(** Use the name in the checked module header, never the consumer's spelling. *)

val name : t -> string
(** The dotted module name as declared. *)

val key : t -> string
(** Canonical spelling for the checker's qualified type and effect names. Not an
    import, file path or source of ownership information. *)

val member : t -> string -> string
(** Qualify a declaration by its defining module. *)

val dependency : root:Package_id.t option -> t -> bool
(** A module's role in one graph, independent of its identity. *)
