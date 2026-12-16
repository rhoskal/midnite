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
}
(** The page of a module. *)

val of_program : Type_checker.program -> page list
(** [of_program program] is a page for each module of [program] that has a
    header, by name. The modules of the standard library are not among them: a
    program documents what it declares. *)

val of_library :
  library:(string * string) list -> (page list, Diagnostics.t) result
(** [of_library ~library] is a page for each module of the standard library
    [library], by name. [library] is the name of each module and its text, as
    {!Frontend.Loader.load} takes it. An error is a mistake in the library
    itself. *)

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
