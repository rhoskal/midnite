(** Finds the files of a program.

    A program is the file that the command names, its entry, and every module
    that the entry reaches through imports. The loader starts at the entry and
    follows the imports in the order they are written, depth first, parsing each
    file as it reaches it. So a module that is not found, a header that differs
    from the name of its file, a cycle and a syntax error are all reported
    before any type is checked, and a file that nothing imports is never read.

    A module is the file with its name: [Shape] is [Shape.mn], in the directory
    of the entry. The name is compared with what the directory lists, so its
    case counts on every system, also where the file system would open
    [shape.mn] under either spelling.

    A file with a header is a module, and the header has to name it as its file
    does. A file without one is a script: it can be the entry, and nothing can
    import it.

    A module with one of the {!reserved} names is a module of the standard
    library, which is given as text and not looked for in any directory. Every
    file of a program imports some of them without saying so: the loader puts
    those imports in front of the ones the file writes, each marked
    {!Ast.import.by_default}. A file can write such an import itself to list
    more names of the module. That adds to what every file has, so the import
    has to list something, and nothing that is there already.

    The files of the library are a program of their own. They import each other
    and nothing else, they get no imports by default, and they are the only
    files that can declare a foreign function.

    Two parts of the design are parsed and not built, and are reported here: a
    module name with dots in it, which would be a path, and [as]. *)

open Common

type files = {
  read : string -> (string, string) result;
      (** The text of the file at a path, or why it cannot be read. *)
  list : string -> string list;
      (** The names of the files in a directory, spelled as the file system has
          them. A directory that cannot be read has none. *)
}
(** How the loader reaches the file system. Tests pass functions over a table
    held in memory. *)

type file = {
  path : string;
      (** Where the file is, as diagnostics name it: beside the entry, and
          written the way the entry's own path was given. A file of the standard
          library is at {!standard_path}. *)
  name : string option;  (** The module's name, or [None] for a script. *)
  standard : bool;  (** Whether it is a file of the standard library. *)
  program : Ast.program;
      (** What the file says, with its default imports in front of the ones it
          writes. *)
}
(** A file of the program, parsed. *)

val extension : string
(** The extension of a Midnite source file, with its dot. *)

val reserved : string list
(** The names of the standard modules, the ones that do not exist yet included.
    A program cannot have a module with one of these names. *)

val defaults : (string * string list) list
(** What every file of a program imports without saying so: the name of each
    module, and the types it lists, which come with their constructors. One that
    the library does not have is left out. *)

val standard_directory : string
(** The directory that stands for the standard library, in the paths of its
    files and where its modules are written. It is in lowercase, so it is never
    the name of a module. *)

val standard_path : string -> string
(** [standard_path name] is the path that diagnostics give the file of the
    standard module [name]. There is no file there: the library is inside the
    compiler. *)

val standard_source : library:(string * string) list -> string -> string option
(** [standard_source ~library path] is the text of the module of [library] whose
    file is at [path], as {!standard_path} names it. *)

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
