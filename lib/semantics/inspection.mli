(** Automatic implementations of the standard [Debug.Inspectable] constraint.
    The defining module chooses a single view, independent of the names and
    constructors in scope at a call. *)

open Frontend

type branch = {
  tag : string;
  labels : string list;  (** Empty for positional data. *)
  parts : Evidence.argument list;  (** One printer per part, in field order. *)
}

type view =
  | Opaque of string  (** Only the qualified type name. *)
  | Structural of { parameters : int list; branches : branch list }
      (** The implicit parameters of this printer and the printers its
          constructors use. A recursive field refers to a printer by name. *)

type t = { instance : Evidence.instance; view : view }
(** A generated implementation. A user-supplied view of an opaque type is an
    ordinary [implement] declaration instead. *)

type pending
(** Field requests to resolve after registering all implementations, including
    those for mutually recursive types. *)

val declare :
  Evidence.instances ->
  opaque:(string -> string option) ->
  scheme:(string -> Types.t) ->
  Ast.type_decl list ->
  Evidence.instances * pending
(** Add an implementation for each type without one. [opaque] gives the full
    name of a type exported without constructors. [scheme] looks up the type of
    a constructor in its own module. *)

val bindings : pending -> string list
(** The names to include in the module's initialization dependency graph. *)

val resolve :
  pending -> Evidence.instances -> mention:(string -> string -> unit) -> t list
(** Select the implementation for each field as at an ordinary call. This can
    introduce a dependency on a user-supplied function. *)
