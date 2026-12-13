(** Command line definition commonalities such as argument converters or common
    options *)

val extension : string
(** The file extension of Midnite source files, including the dot. *)

val source_file : string Cmdliner.Term.t
(** A required positional argument naming an existing Midnite source file. *)

val write : string -> string -> unit
(** [write path text] makes [text] the contents of the file at [path]. It raises
    [Sys_error] if the file cannot be written. *)

val write_module : directory:string -> string -> string -> unit
(** [write_module ~directory name text] writes a module of a compiled program to
    where [name] says it goes under [directory]: beside the entry, as in
    ["Shape.mjs"], or one directory down for a module of the standard library,
    as in ["midnite/Option.mjs"]. That directory is made if it is not there. It
    raises [Sys_error] if something cannot be written. *)

val compile :
  ?runs:bool ->
  emit:(Semantics.Type_checker.program -> ('a, Common.Diagnostics.t) result) ->
  string ->
  ('a, string) result
(** [compile ~emit path] reads the source file at [path] and every module it
    reaches through its imports, in its directory and in the standard library,
    parses and type checks them, and hands the program to [emit] to produce the
    output. [runs] says that the program is going to be run, which asks more of
    its entry; see {!Semantics.Type_checker.check_program}.

    If the program has a problem, the diagnostic is printed to standard error,
    with the line it is about from the file it is about, and the result is a
    short [Error] saying that compilation failed. *)
