(** Package experiment. A local catalogue or a preselected graph binds an
    authority and scoped name to a directory. An edge selects a finite set of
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

type source
(** A manifest bound to its externally supplied owner and direct dependencies.
*)

val bind :
  ?test_dependencies:Common.Package_id.t list ->
  owner:Common.Package_id.t ->
  directory:string ->
  requires:Common.Package_id.t list ->
  string ->
  source
(** Check the manifest bytes against the supplied owner and production
    requirements. The caller supplies the canonical directory and all
    authorities. An unqualified name must identify exactly one permitted edge.
    Pass [test_dependencies] for the root to check those requirements too,
    without granting test imports. Reads no files. Raises [Diagnostics.Error] on
    disagreement. Does not authenticate or select versions. *)

val selected :
  reserved:string list -> root:source -> dependencies:source list -> t
(** Check a preselected production graph without consulting a checkout's
    catalogue. As for [load], invalid inputs raise [Diagnostics.Error]. *)

val directory : t -> string
(** The project directory of this package. *)

val id : t -> Common.Package_id.t
(** The identity assigned by the graph, not by a package claiming an authority
    in its own declaration. *)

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
