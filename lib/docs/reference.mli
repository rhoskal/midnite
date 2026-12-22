(** The reference of a program: what each of its modules exposes, with the doc
    comments.

    A reference is a list of pages, one for each module, and it is the same
    whatever it is written as. {!Markdown} and {!Html} each write the pages and
    an index of them. *)

open Common
open Frontend
open Semantics

type page = {
  name : string;  (** The whole name of the module. *)
  doc : Ast.doc option;  (** The doc comment above its header. *)
  exposes : Type_checker.documented list;
      (** What its header exposes, in the order of the header. *)
  keeps : (string * Ast.doc) list;
      (** The doc comment of each declaration that the module keeps to itself
          and that has one, by name and in source order. None of it is written:
          it is here for {!check_examples}. *)
}
(** The page of a module. *)

val of_program : Type_checker.program -> page list
(** [of_program program] is a page for each module of [program] that has a
    header, by name. The modules of the standard library are not among them: a
    program documents what it declares. *)

val of_library : Type_checker.program -> page list
(** [of_library program] is a page for each module of the standard library that
    [program] reaches, by name. *)

val library_files :
  library:(string * string) list ->
  (Frontend.Loader.file list, Diagnostics.t) result
(** Files of the synthetic client used by {!library_program}, in check order. *)

val library_program :
  library:(string * string) list -> (Type_checker.program, Diagnostics.t) result
(** [library_program ~library] is a program that reaches every module of the
    standard library [library], and does nothing else. [library] is the name of
    each module and its text, as {!Frontend.Loader.load} takes it. An error is a
    mistake in the library itself. *)

val examples : page -> (Example.t list, Diagnostics.t) result
(** [examples page] is the examples of a page, in the order they are on it:
    those of the doc comment of the module, and then those of each name that it
    exposes. An error is one that {!Frontend.Example.of_doc} gives. *)

val check_examples :
  ?occurrences:bool ->
  library:(string * string) list ->
  Type_checker.program ->
  page list ->
  (Type_checker.examples list, Diagnostics.t) result
(** [check_examples ~library program pages] reads and type checks the examples
    on the given pages of [program]. With [~occurrences:true] it also collects
    resolved names: see {!Semantics.Type_checker.check_examples}. The first
    mistake is the error, at its place in the doc comment. Nothing is run. What
    it gives is the examples of each page that has some, in the order of
    [pages], as [midnite test] needs them to run them.

    An example is written from outside its module, so only what a module exposes
    has one: an example in a doc comment of what the module keeps to itself is
    an error, and for each page it is looked for first. *)

val no_examples_in_a_script :
  Type_checker.program -> (unit, Diagnostics.t) result
(** [no_examples_in_a_script program] fails if the entry of [program] is a
    script that has an example in one of its doc comments. A script exposes
    nothing and has no page, so no file could write the example and nothing
    would run it. *)

type target =
  | Module of string  (** The page of a module. *)
  | Name of string * string  (** A name that a module exposes, on its page. *)

val target : page list -> on:page option -> string -> target option
(** [target pages ~on written] is what the code [written] names in the reference
    [pages], if it is exactly a name: on the page [on], a name that its module
    exposes, as in ["map"]; anywhere, a name with its module in front, as in
    ["List.map"], or the whole name of a module. Anything else is code like any
    other, and so is a name that [pages] does not document. *)

val file_name : extension:string -> string -> string
(** [file_name ~extension name] is the name of the file that the page of the
    module [name] is written to: the name of the module and [extension], as in
    ["Geometry.Shape.html"]. A dot in the name of a module is no directory here,
    so every page is beside the index. *)

val index_name : extension:string -> string
(** [index_name ~extension] is the name of the file with the list of the
    modules, ["index.html"]. *)

val clash : extension:string -> page list -> string option
(** [clash ~extension pages] says which two files would be one where a file
    system ignores case, if any two would: the pages of two modules, or the page
    of a module named [Index] and the index. *)
