(** Command line definition commonalities such as argument converters or common
    options *)

val extension : string
(** The file extension of Midnite source files, including the dot. *)

val source_file : string Cmdliner.Term.t
(** A required positional argument naming an existing Midnite source file. *)

val write : string -> string -> unit
(** [write path text] makes [text] the contents of the file at [path]. The
    directories on the way are made if they are not there. It raises [Sys_error]
    if something cannot be written. *)

val write_module : directory:string -> string -> string -> unit
(** [write_module ~directory name text] writes a module of a compiled program to
    where [name] says it goes under [directory]: ["Shape.mjs"],
    ["Geometry/Shape.mjs"] for a module with a dotted name, or
    ["midnite/Option.mjs"] for a module of the standard library. The directories
    on the way are made as {!write} makes them. It raises [Sys_error] if
    something cannot be written. *)

val module_directories : string list -> string list
(** [module_directories names] is every directory that {!write_module} makes for
    the modules called [names], each once, and one inside another before the
    other: [["Geometry/Solid"; "Geometry"]] for ["Geometry/Solid/Cube.mjs"]. *)

val one_file : (string * 'a) list -> string option
(** [one_file modules] is a message for the user if two of [modules], each given
    with where its file goes, would be written to one file where the file system
    ignores case. That is the module [Midnite.Option] of a program and the
    [Option] of the standard library, which goes to ["midnite/Option.mjs"]. *)

val compile :
  ?runs:bool ->
  ?refuses:(Frontend.Loader.file -> string option) ->
  emit:(Semantics.Type_checker.program -> ('a, Common.Diagnostics.t) result) ->
  string ->
  ('a, string) result
(** [compile ~emit path] reads the source file at [path] and every module it
    reaches through its imports, in its directory and in the standard library,
    parses and type checks them, and hands the program to [emit] to produce the
    output. [runs] says that the program is going to be run, which asks more of
    its entry; see {!Semantics.Type_checker.check_program}. [refuses] is asked
    about the file at [path] once it is read: a message from it is the [Error],
    and the program is not checked.

    If the program has a problem, the diagnostic is printed to standard error,
    with the line it is about from the file it is about, and the result is a
    short [Error] saying that compilation failed. *)

val compile_tests :
  emit:(Semantics.Type_checker.program -> ('a, Common.Diagnostics.t) result) ->
  string ->
  ('a * (Common.Diagnostics.t -> unit), string) result
(** As {!compile}, also loading the dependencies of the tests. The second result
    reports a failure against the sources that were compiled, without reading
    any file a second time. *)

val source : string -> string option
(** [source path] is the text of the file that a diagnostic names as [path]: a
    file of the standard library, which is inside the compiler, or a file that
    can be read. *)

val report : Common.Diagnostics.t -> unit
(** [report diagnostic] prints a diagnostic to standard error, with the line it
    is about from the file it is about, and an empty line after it. *)

val run_node :
  ?capture:bool ->
  ?allow_read:string list ->
  ?allow_write:string list ->
  (string * string) list ->
  string list ->
  (int * string, string) result
(** [run_node files arguments] writes [files] into a directory of their own,
    each where its name says, as {!write_module} does, runs [node] with
    [arguments], which are names of files among them, and removes the directory
    again, whatever happened. [allow_read] and [allow_write] are independent
    grants for the file host, both empty by default. Only a run with grants gets
    a file channel. The result is the exit code of [node], and with
    [~capture:true] what it wrote to standard output, which is otherwise the
    empty text and goes where the output of the command goes. Without [capture],
    an interrupt is forwarded to the child, which can finish cleanup before
    exiting. An [Error] is a file that could not be written, or [node] itself
    not being there. *)
