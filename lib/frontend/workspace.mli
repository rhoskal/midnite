(** Local package experiment. A workspace is one source: only its catalogue can
    bind a scoped package name to a directory. An edge selects a finite set of
    modules, optionally under a prefix chosen by the importer. *)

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

val name : t -> string
(** The scoped name within the workspace, for diagnostics. *)

val exports : t -> (string * Common.Location.t) list
(** The package's own public modules and their selections in the manifest, in
    declaration order. *)

val exposes : t -> string -> bool
(** Whether a client can select the given module. *)

val resolve : t -> test:bool -> string -> (t * string) option
(** Look up a dependency module by its local import spelling. The result gives
    the owner and the name in that owner's source tree. *)

val identity : t option -> string -> string
(** Program-wide key of a module. Standard and root modules keep their names; a
    dependency module's key includes its defining package, never an alias. *)

val dependency : string -> bool
(** Whether a module key denotes a dependency rather than the entry project or
    standard library. *)

val supplier : string -> (string * string) option
(** For a dependency module key, the scoped package name and the module name in
    its own source, without the consumer's prefix or alias. *)

val components : string -> string list
(** Path components for emitting a module key. Dependencies have a lowercase
    directory of their own, separate from user and standard modules. *)
