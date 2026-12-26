(** Finds the files of a program.

    A program is the file that the command names, its entry, and every module
    that the entry reaches through imports. The loader starts at the entry and
    follows the imports in the order they are written, depth first, parsing each
    file as it reaches it. So a module that is not found, a header that differs
    from the name of its file, a cycle and a syntax error are all reported
    before any type is checked, and a file that nothing imports is never read.

    A module is the file with its name: [Shape] is [Shape.nite], in the
    directory of the entry. A dot in the name is a directory, so
    [Geometry.Shape] is [Geometry/Shape.nite] from there, whichever file imports
    it. Each part of the name is compared with what its directory lists, so its
    case counts on every system, also where the file system would open
    [shape.nite] under either spelling.

    A file with a header is a module, and the header has to name it as its file
    does. A file without one is a script: it can be the entry, and nothing can
    import it. An entry whose header has dots is that many directories below the
    directory that the modules are looked for from, and its path has to end the
    way its name says.

    An entry under [test/] starts a test client. That tree has its own module
    paths and can import the application's modules from [src/] (from the project
    directory itself if there is no [src/]). The two roots cannot supply the
    same import. Application modules still resolve imports in the application
    alone, even when reached from a test.

    A project with a [midnite.toml] can also select dependency modules from its
    local {!Workspace}. Each module keeps the import scope of its own package.
    Only files under the entry project's [test/] tree see its test dependencies.
    A package with [src/] keeps its production modules there. A directory called
    [src] or [test] with no enclosing project manifest can have a manifest of
    its own; its modules have the same owner as when imported. Module keys
    include the owner even for private modules of dependencies; the parsed names
    and locations still describe the source.

    An import can give its module another name with [as]. The loader checks what
    a name has to be without knowing any type: not the name the module has, not
    one that an earlier import of the file gave, and not the name of a module of
    the same package or of the standard library.

    A module with one of the {!reserved} names is a module of the standard
    library, which is given as text and not looked for in any directory. A name
    that starts with one of them and a dot is kept for the library too. Every
    file of a program imports some of them without saying so: the loader puts
    those imports in front of the ones the file writes, each marked
    {!Ast.import.by_default}. A file can write such an import itself to list
    more names of the module. That adds to what every file has, so the import
    has to list something, and nothing that is there already, and it cannot give
    the module another name.

    The files of the library are a program of their own. They import each other
    and nothing else, they get no imports by default, and they are the only
    files that can declare a foreign function or a foreign effect. *)

open Common

type files = {
  read : string -> (string, string) result;
      (** The text of the file at a path, or why it cannot be read. *)
  list : string -> string list;
      (** The names of the files in a directory, spelled as the file system has
          them. A directory that cannot be read has none. *)
  workspace : workspace option;
      (** Without workspace access only ordinary imports are available. *)
}

and workspace = {
  locate : string -> string option;
      (** Given the exact path to a possible manifest, return its absolute
          project directory if present. Do not search parent directories. *)
  files : files;
      (** Physical file operations for manifest-directed lookups, distinct from
          the ordinary source tree's link policy. *)
}

val empty : files
(** No files, directories or workspace. *)

val map_files :
  ?locate:((string -> string option) -> string -> string option) ->
  (files -> files) ->
  files ->
  files
(** Apply an overlay or input recorder to both ordinary and workspace files. *)

type origin =
  | Standard
  | Application
  | Test
      (** Which tree a file belongs to. This determines where its imports can
          come from, independently of the origin of the entry. *)

type file = {
  path : string;
      (** Where the file is, as diagnostics name it: from the directory that
          holds the program, and written the way the entry's own path was given.
          A file of the standard library is at {!standard_path}. *)
  name : Module_id.t option;
      (** The defining module, including its package even for the entry. [None]
          for a script, which can still have a [package] for imports. *)
  origin : origin;  (** The tree that supplied this file. *)
  package : Workspace.t option;  (** The declaring package, if any. *)
  program : Ast.program;
      (** What the file says, with its default imports in front of the ones it
          writes. *)
}
(** A file of the program, parsed. *)

val import_name : file -> string -> Module_id.t
(** [import_name file spelling] gives the program-wide key of an import in
    [file], before any [as] alias. *)

val extension : string
(** The extension of a Midnite source file, with its dot. *)

val suite_suffix : string
(** [Test.nite], the end of the filename of a test suite. *)

val is_suite : file -> bool
(** Whether the file is a suite: it comes from the test tree and has the
    {!suite_suffix}. Helpers in that tree are ordinary modules. *)

val tree : string -> (origin * string) option
(** [tree directory] identifies a [src/] or [test/] directory at or above
    [directory], through capitalised module directories. *)

val directory_names :
  list:(string -> string list) -> root:string -> string -> string list
(** [directory_names ~list ~root directory] is the sequence of names from [root]
    down to [directory], using the spelling in each parent directory as {!load}
    does. [root] must be [directory] or one of its ancestors. *)

val reserved : string list
(** The names of the standard modules, the ones that do not exist yet included.
    A program cannot have a module with one of these names, or with a name that
    starts with one of them and a dot, and cannot give one of them to a module
    with [as]. *)

val parts : string -> string list
(** [parts name] is the names between the dots of the module name [name]:
    [["Geometry"; "Shape"]] for ["Geometry.Shape"]. *)

val module_path : string -> string
(** [module_path name] is where the file of the module [name] is, from the
    directory that holds its program: ["Geometry/Shape.nite"] for
    ["Geometry.Shape"]. *)

val defaults : (string * string list) list
(** What every file of a program imports without saying so: the name of each
    module, and the types it lists, which come with their constructors. One that
    the library does not have is left out. *)

val default_imports :
  library:(string * string) list -> string -> Ast.import list
(** [default_imports ~library path] is the imports of {!defaults} as a file at
    [path] has them, which {!load} puts in front of the ones it writes: those of
    the modules that [library] has, each marked as one that nobody wrote. *)

val standard_directory : string
(** The directory that stands for the standard library, in the paths of its
    files and where its modules are written. It is in lowercase, so it is never
    the name of a module or of a directory of one. *)

val standard_path : string -> string
(** [standard_path name] is the path that diagnostics give the file of the
    standard module [name]. There is no file there: the library is inside the
    compiler. *)

val standard_source : library:(string * string) list -> string -> string option
(** [standard_source ~library path] is the text of the module of [library] whose
    file is at [path], as {!standard_path} names it. *)

type package = private { root : Workspace.t; files : file list }
(** A single graph rooted at every module listed in [exposes]. The last file is
    an in-memory client with just those imports, not a source to publish. *)

val load_package :
  library:(string * string) list ->
  workspace:workspace ->
  directory:string ->
  (package, Diagnostics.t) result
(** Load all the exports of the package in the given project directory,
    including those no other export imports. Only read from [workspace.files],
    never load test dependencies and never run package code. *)

val load_selected :
  library:(string * string) list ->
  files:files ->
  root:Workspace.source ->
  dependencies:Workspace.source list ->
  (package, Diagnostics.t) result
(** As [load_package], with the caller's graph from {!Workspace.bind}. [files]
    must serve only the selected snapshot. No manifest is opened or workspace
    catalogue consulted. *)

val load_parsed :
  library:(string * string) list ->
  entry:[ `File of files | `Standard ] ->
  Ast.program ->
  (file list, Diagnostics.t) result
(** Load the imports of an already parsed entry, returning the entry last. Pass
    the syntax as parsed, before adding any default imports. Its filename is the
    entry path. [`File files] follows the same rules as {!load}; for a module of
    [library] parsed at its {!standard_path}, [`Standard] only follows that
    module's explicit imports in [library]. *)

val load :
  library:(string * string) list ->
  files:files ->
  path:string ->
  source:string ->
  (file list, Diagnostics.t) result
(** [load ~library ~files ~path ~source] is every file of the program whose
    entry is at [path] and has the text [source]. [library] is the standard
    library: the name of each of its modules, and its text. A file comes after
    all the modules it imports, so the entry is last. The location of a
    diagnostic names the file it is about, which is not always the entry. *)
