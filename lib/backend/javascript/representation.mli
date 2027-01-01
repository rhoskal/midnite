(** Names and value layout shared by generated ES modules and their callers. *)

val name : string -> string
(** The local JavaScript name of a binding. *)

val exported : string -> string
(** The export spelling, which need not avoid reserved words. *)

val namespace : string -> string
(** The local name of a module imported by its full Midnite name. *)

val directories : string -> int
(** Directory depth of a user module, one per dot in its name. *)

val standard_file : string -> string
(** Output path of a standard module, relative to the output root. *)

val module_file : Semantics.Checked.file -> string
(** Output path of a file with a module header. *)

val examples_file : string -> string
(** Output path of the synthetic client for a module's examples. *)

val tag : string
(** Property holding the constructor's name. *)

val field_at : int -> string
(** Property holding the constructor argument at this zero-based index. *)

val built_by : Js.expr -> string -> Js.expr
(** Test the tag of a value against a constructor name. *)
