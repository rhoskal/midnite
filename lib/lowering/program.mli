(** A program ready for execution. Visit {!files} in order. In each file, make
    all globals and functions available before evaluating its values, once each,
    even when no other definition reads them. Only after all initializers finish
    can the host use the entry's [main] or run tests.

    Ordinary references use {!Semantics.Core.id}. Evidence providers are keyed
    by defining module and internal name. [Provided] with no module means the
    current file; a named module can be an indirect import. *)

open Frontend
open Semantics

type operation = private { binding : Core.binding; params : string list }
(** A group operation or constraint member, with the parameter names as written
    (including discards). The binding carries the calling convention. *)

type provider = private {
  name : string;
  parameters : int list;
  target : Core.reference;
}
(** An implementation adapter. Bind the incoming evidence to [parameters], then
    invoke [target] with its own evidence and the ordinary arguments. The target
    can be private and need different evidence. *)

(** Names to publish when compiling units separately. A public provider doesn't
    expose the function that implements it. *)
type export =
  | Constructor of string
  | Binding of Core.binding
  | Provider of string

type globals = private {
  owner : string option;
      (** Defining module, [None] for a script or examples. *)
  constructors : Checked.constructor_declaration list;
      (** Names belong to [owner]. Fields are in declaration order. *)
  foreign : Core.binding list;  (** Implemented by the target. *)
  operations : operation list;
      (** Dispatch through the current handlers by the binding's group and slot.
      *)
  members : operation list;
      (** Invoke the first evidence argument on the ordinary arguments. *)
  providers : provider list;
  equalities : Equality.t list;
      (** Structural providers, including recursive ones. *)
  exports : export list;
}

val assemble : Checked.file -> globals * Ast.decl list
(** Resolve the file-level bindings and order the definitions for a target
    lowering bodies directly from Core. The declarations are original nodes. *)

type file = private {
  globals : globals;
  definitions : Ordered.definition list;
      (** Functions first, then values in initialization order. Analyze liveness
          separately for each definition. *)
}

val lower_file : Checked.file -> file
(** Assemble a file and lower its bodies. Also applies to a synthetic file of
    examples. Each such file has its own local identity space. *)

type main =
  | Print of Core.binding * Checked.ty  (** A value and its type for display. *)
  | Run of Core.binding * Checked.action  (** Invoke the action once. *)

type t = private {
  dependencies : file list;
  entry : file;
  main : main option;
      (** Only the entry's [main]. Check with [~runs:true] before running. *)
  tests : (Checked.test * Core.binding) list;
      (** The entry's test functions, in header order. *)
  printed : Checked.printed_type list;
      (** Type names and constructor layouts for displaying results. *)
}

val lower : Checked.program -> t
(** Lower the entire program without pruning modules or providers. *)

val files : t -> file list
(** Dependency order, ending with the entry. *)
