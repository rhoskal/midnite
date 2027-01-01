(** Write checked signatures for the command line, editor and reference. *)

open Frontend

val typ : Checked.ty -> string
(** [typ ty] is the type as written in source, e.g. ["Int"] or ["(a) -> Int"].
*)

val parameter : Ast.param -> Checked.ty -> string
(** One parameter as written in {!value}, including a leading [~]. *)

val value : string -> Checked.value_type -> string
(** Write a name at the type of a particular use or binding. *)

val file : Checked.file -> string list
(** [file checked] is every top-level declaration as it would be written with
    all of its annotations, without its definition and in source order:
    ["fun twice(f : (a) uses e -> a, x : a) uses e : a"] for a function,
    ["main : Int"] for a value, and a type declaration whole, with the names of
    the data of a constructor that has them:
    ["type Point = Point(x : Float, y : Float)\n# derives Eq"]. A type with more
    than one constructor takes one line per constructor. Comments show invariant
    parameters and the prerequisites of automatically derived equality. An
    effect group gives the signature of each operation on its own line. A
    constraint shows its one member, and an implementation names its provider if
    given. A function that has constraints ends with them:
    ["fun max(a : t, b : t) : t where t : Comparable"]. Bounds on effect
    variables come after any constraints on types, as in
    ["where a : Eq, e fits (Time)"]. A foreign function is not among them. *)

type documented = {
  name : string;  (** The declared name. *)
  declaration : string;
      (** Its declaration as {!file} writes one, or the signature of an
          operation with its [uses] as a caller sees it. *)
  doc : Ast.doc option;  (** Its doc comment, if it has one. *)
}
(** A named declaration with its checked signature. *)

val declarations : Checked.file -> documented list
(** Named declarations as seen inside the file, including private names, foreign
    functions, operations and constraint members. Types include all
    constructors. For the public view, use {!reference} instead. *)

val public_docs : Checked.file -> Ast.doc option list
(** One comment per entry of {!reference}, including [None] for undocumented
    entries, without formatting signatures. Empty for a script. *)

val reference : Checked.file -> documented list option
(** [reference checked] is what the header of a module exposes, in the order of
    the header: what someone who uses the module can name. Every type in a
    declaration is written the way the module's own file writes it. A type that
    is exposed without its constructors is ["type UserId"], with nothing after
    its name. An effect group is followed by its operations in declaration
    order, each with its own doc comment. A constraint is followed by its
    function. Public implementations accompany a type or constraint, without
    revealing the implementing function. A foreign function is the [fun] that it
    is to whoever calls it, ["fun round(x : Float) : Int"]: where the code of a
    function comes from is not what a module exposes. [None] for a file without
    a header, which exposes nothing to another file. *)
