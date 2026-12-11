(** Command line definition commonalities such as argument converters or common
    options *)

val extension : string
(** The file extension of Midnite source files, including the dot. *)

val source_file : string Cmdliner.Term.t
(** A required positional argument naming an existing Midnite source file. *)

val compile :
  emit:(Semantics.Type_checker.checked -> (string, Common.Diagnostics.t) result) ->
  string ->
  (string, string) result
(** [compile ~emit path] reads the source file at [path], parses and type checks
    it, and hands the result to [emit] to produce the output text.

    If the program has a problem, the diagnostic is printed to standard error
    and the result is a short [Error] saying that compilation failed. *)
