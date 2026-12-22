(** The source of a standard module, shared by embedding and live checks. *)

val table : string -> string
(** The optional file of generated declarations beside a [.nite] file. *)

val compose : string -> string option -> string
(** Join the module and any generated declarations as one compiler input. *)

val location :
  path:string -> source:string -> Common.Location.t -> Common.Location.t
(** Translate a location in the combined input back to the file where it starts.
    [path] and [source] are the name and bytes of the [.nite] file alone,
    without its table. *)
