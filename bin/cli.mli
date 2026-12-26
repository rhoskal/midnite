(** Command line definition commonalities such as argument converters or common
    options *)

val extension : string
(** The file extension of Midnite source files, including the dot. *)

val files : Frontend.Loader.files
(** The compiler's backing files. Read bytes without translating line endings
    and treat inaccessible directories as empty. *)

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

val tree_path : testing:bool -> string -> string
(** When running inside [test/] or a package's [src/], give the loader the path
    through that root. [testing] also keeps a manifest-free [src/] for companion
    suite discovery and uses test directories' spelling on disk to match suite
    names. *)

(** An input error or a compiler diagnostic paired with the sources checked.
    [source filename] looks up the entry, an import or a standard module. *)
type problem =
  | Input of string
  | Diagnostic of {
      source : string -> string option;
      diagnostic : Common.Diagnostics.t;
    }

val check_package : string -> (Semantics.Contract.t, string) result
(** Check every exposed module of a local package through the workspace's
    physical file operations. Report compiler diagnostics as for {!compile}. *)

val check_source :
  source:string -> string -> (Semantics.Type_checker.checked, problem) result
(** Check an already read source and its imports, returning only the entry.
    Unlike {!compile}, return problems without printing them so the caller can
    report a batch of files together. *)

val compile :
  ?source:string ->
  ?runs:bool ->
  ?refuses:(Frontend.Loader.file -> string option) ->
  emit:(Semantics.Type_checker.program -> ('a, Common.Diagnostics.t) result) ->
  string ->
  ('a, string) result
(** [compile ~emit path] reads the source file at [path] and every module it
    reaches through its imports, in its directory and in the standard library,
    parses and type checks them, and hands the program to [emit] to produce the
    output. Pass [source] if the entry's text has already been read, for example
    to look at its header. [runs] says that the program is going to be run,
    which asks more of its entry; see {!Semantics.Type_checker.check_program}.
    [refuses] is asked about the file at [path] once it is read: a message from
    it is the [Error], and the program is not checked.

    If the program has a problem, the diagnostic is printed to standard error,
    with the relevant lines of the files checked, and the result is a short
    [Error] saying that compilation failed. *)

val source : string -> string option
(** [source path] is the text of the file that a diagnostic names as [path]: a
    file of the standard library, which is inside the compiler, or a file that
    can be read. *)

val report : Common.Diagnostics.t -> unit
(** [report diagnostic] prints a diagnostic to standard error, with the source
    at each location if available, and an empty line after it. *)

val run_node :
  ?allow_read:string list ->
  ?allow_write:string list ->
  ?allow_env:string list ->
  ?allow_listen:Host.Endpoint.t list ->
  ?argv:string list ->
  runner:string ->
  (string * string) list ->
  (int, string) result
(** [run_node ~runner files] writes [files] as {!write_module} does, alongside
    the generated [runner] and the Node.js launcher. It runs the launcher and
    removes the directory again, whatever happened. [argv] holds only the
    program's arguments. The four grants are independent and empty by default.
    Supply [allow_listen] for a listening action even without grants: it asks
    the host to distinguish an invalid endpoint from a denial. The result is the
    exit code of [node]. An interrupt is forwarded to the child, which can
    finish cleanup before exiting. An [Error] is a file that could not be
    written, or [node] itself not being there. *)

val run_checks :
  Backend.Codegen.checks list ->
  (In_channel.t -> 'a) ->
  (int * 'a, string) result
(** [run_checks batches read] runs [batches] in one Node.js process without
    arguments or grants. [read] consumes the reports of
    {!Backend.Codegen.sequence} on a pipe through end of file. Returns the exit
    code and the result of [read]. *)
