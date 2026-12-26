(** Local package experiment. Only the workspace catalogue binds an authority
    and scoped name to a directory. An edge selects a finite set of modules,
    optionally under a prefix chosen by the importer. *)

val manifest : string
(** The file next to [src/] and [test/] that opts a project in. *)

type t
(** A selected package, with the imports available to its own files. *)

val load :
  at:Common.Location.t ->
  read:(string -> (string, string) result) ->
  directory:string ->
  reserved:string list ->
  tests:bool ->
  t
(** Read the package in [directory] and just its declared dependency graph. Only
    the entry package can select test dependencies. Raises [Diagnostics.Error]
    for an invalid or unavailable input; [at] points to the entry for an
    unreadable manifest. *)

val directory : t -> string
(** The project directory of this package. *)

val id : t -> Common.Package_id.t
(** The identity assigned by the catalogue, not by a package claiming an
    authority in its own declaration. *)

val name : t -> string
(** The full package name for diagnostics. *)

val exports : t -> (string * Common.Location.t) list
(** The package's own public modules and their selections in the manifest, in
    declaration order. *)

val exposes : t -> string -> bool
(** Whether a client can select the given module. *)

val resolve : t -> test:bool -> string -> (t * string) option
(** Look up a dependency module by its local import spelling. The result gives
    the owner and the name in that owner's source tree. *)

val identity : t option -> string -> Common.Module_id.t
(** The same module key whether this package is the entry or a dependency. *)
