(** Source identities during one check. The checker supplies the binding in
    scope or the actual module and namespace that supplied it. An import site
    used for a diagnostic is not a definition. *)

open Common
open Frontend

type sources

val sources : (string option * Ast.program) list -> sources
(** Declaration tokens of the loaded modules, including the embedded library.
    Built only if a file asks for occurrences. *)

type t

val disabled : t

val create : sources -> string option -> Ast.program -> t
(** Collect occurrences in one file, starting with its header and imports. *)

val enabled : t -> bool

val inside : t -> string -> Types.t -> t
(** Record names inside a function, in the context of its parameter and result
    types. The variables in the body need not be those of its public scheme. *)

type target =
  | Binding of Location.t
  | Module of string
  | Member of string option
  | Constructor of string option
  | Field of string option * string
  | Parameter of Location.t
      (** [None] means the current file. Members and constructors have separate
          namespaces. A field belongs to a particular constructor, a parameter
          to the function resolved at the given callee token. *)

type obligations =
  | Plain
  | At of Location.t * (Types.t * Types.need) list
      (** Requirements of an instantiation or a local function declaration. The
          instantiation site includes any qualifier and parentheses. *)
  | Recursive
      (** An unfinished function shares its definition's requirements. *)

val record :
  ?typ:Types.t ->
  ?obligations:obligations ->
  ?shorthand:bool ->
  t ->
  string Ast.located ->
  target ->
  unit
(** Associate a token with its definition. The type is still being inferred. A
    [shorthand] label shares its token with a variable; retain both identities
    without changing navigation. *)

val declare : ?typ:Types.t -> t -> string Ast.located -> unit
(** A binding at its own token. An underscore declares nothing. *)

val declared_parameters :
  t -> from:string option -> string -> Ast.param list option
(** The parameters of a top-level function from its declaring module, or the
    current file for [None]. *)

val constructor_at : t -> from:string option -> string -> Location.t option
(** The constructor token in its declaring module. Qualified and bare names lead
    to the same token. Built-in constructors have none. *)

val parameters : t -> Location.t -> Ast.param list -> unit
(** Remember the labels of a local function. *)

val number : t -> Ast.number Ast.located -> Types.t -> unit
(** A literal has a type in the enclosing signatures but is not a name. *)

val map_numbers :
  (enclosing:(string * Types.t) list -> Types.t -> 'a) ->
  t ->
  (Ast.number Ast.located * 'a) list
(** Freeze expression and pattern literals after inference. *)

type item = {
  name : string Ast.located;
  definition : Location.t;
  typ : Types.t option;
  obligations : obligations;
  params : Ast.param list option;
  enclosing : (string * Types.t) list;  (** Innermost function first. *)
}

val find : t -> Location.t -> item option
(** The item recorded at a token, for example a local helper's binding. *)

val map : (shorthand:Location.t option -> item -> 'a) -> t -> 'a list
(** Freeze each item once, after inference has finished. *)
