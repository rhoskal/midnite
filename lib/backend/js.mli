(** A small JavaScript syntax tree and its printer.

    The code generator builds this tree instead of concatenating strings, so
    that parentheses are decided in one place: the printer adds them exactly
    where JavaScript's precedence rules require them. *)

type unary_op = Negate  (** [-x] *) | Not  (** [!x] *)

type binary_op =
  | Or  (** [||] *)
  | And  (** [&&] *)
  | StrictEqual  (** [===] *)
  | StrictNotEqual  (** [!==] *)
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | Add
  | Subtract
  | Multiply
  | Divide
  | Remainder  (** [%] *)
  | Exponent  (** [**] *)

type expr =
  | Number of string  (** A non-negative numeric literal, already formatted. *)
  | Bool of bool
  | String of string
  | Ident of string
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of expr * expr * expr  (** [condition ? a : b] *)
  | Call of expr * expr list
  | New of expr * expr list  (** [new Callee(arguments)] *)
  | Iife of stmt list
      (** An arrow function that is called on the spot, used where a block of
          statements has to stand in for an expression. *)

and stmt =
  | Const of string * expr
  | Function of string * string list * stmt list
      (** [function name(params) { body }] *)
  | Return of expr
  | If of expr * stmt list * stmt list
      (** [if (condition) { … } else { … }]; an empty second list means no
          [else]. *)
  | Throw of expr
  | Export of (string * string) list  (** [export { local as exported, … }] *)
  | Comment of string

val reserved : string -> bool
(** [reserved name] is true when [name] cannot be used as a binding name in a
    JavaScript module. *)

val to_string : stmt list -> string
(** [to_string program] prints top-level statements as the source of a module,
    with a blank line between them. *)
