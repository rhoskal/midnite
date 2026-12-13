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
          written the way the entry's own path was given. *)
  name : string option;  (** The module's name, or [None] for a script. *)
  program : Ast.program;
}
(** A file of the program, parsed. *)

val extension : string
(** The extension of a Midnite source file, with its dot. *)

val reserved : string list
(** The names of the standard modules, the ones that do not exist yet included.
    A program cannot have a module with one of these names. *)

val load :
  files:files ->
  path:string ->
  source:string ->
  (file list, Diagnostics.t) result
(** [load ~files ~path ~source] is every file of the program whose entry is at
    [path] and has the text [source]. A file comes after all the modules it
    imports, so the entry is last. The location of a diagnostic names the file
    it is about, which is not always the entry. *)
