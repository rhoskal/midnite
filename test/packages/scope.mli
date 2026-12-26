(** Experiment: which module does an import in an independently authored package
    name? The inputs are already selected local sources, not URLs or version
    requests. See [docs/packages.md]. *)

type id = { source : string; scope : string; name : string }
(** A source can host several publishers. Equal scoped names at different
    authorities still identify different packages. *)

type kind = Exposed | Internal | Suite

type package = {
  modules : (string * kind) list;
  dependencies : id list;
  test_dependencies : id list;
}
(** The fixtures give the full module inventory, with unique names within a
    package. Only the exposed modules are available across a dependency edge. *)

type t

type plan_error =
  | Unavailable of id
  | Cycle of id
  | Denied of { from : id; dependency : id }

val plan :
  allow:(from:id -> id -> bool) ->
  lookup:(id -> package option) ->
  root:id ->
  tests:bool ->
  (t, plan_error) result
(** Check each dependency against caller policy before lookup, even if another
    package already selected it. Look up each selected package once. Only the
    root being tested needs its test dependencies. Never try a second source on
    a miss. *)

type file = private { owner : id; name : string; kind : kind }

val entries : t -> file list
(** Start with the root's modules and, if selected, its own suites. *)

type import_error = Not_visible | Ambiguous of id list

val resolve : t -> from:file -> string -> (file, import_error) result
(** Resolve a non-standard import in a file of this plan. The importing file,
    not the entry that reached it, determines which dependencies are visible. *)
