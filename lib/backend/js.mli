(** A small JavaScript syntax tree and its printer.

    The code generator builds this tree instead of concatenating strings, so
    that parentheses are decided in one place: the printer handles precedence
    and positions where a leading brace would start a block. *)

type unary_op = Negate  (** [-x] *) | Not  (** [!x] *) | BitNot  (** [~x] *)

type binary_op =
  | Or  (** [||] *)
  | And  (** [&&] *)
  | BitOr  (** [|] *)
  | BitXor  (** [^] *)
  | BitAnd  (** [&] *)
  | StrictEqual  (** [===] *)
  | StrictNotEqual  (** [!==] *)
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | ShiftLeft  (** [<<] *)
  | ShiftRight  (** [>>] *)
  | Add
  | Subtract
  | Multiply
  | Divide
  | Exponent  (** [**] *)

type expr =
  | Number of string  (** A non-negative [number] literal, already formatted. *)
  | BigInt of string
      (** The decimal digits of a [bigint], without sign or [n]. *)
  | Bool of bool
  | String of string
      (** A string literal, given as the text it stands for, in UTF-8. The
          printer adds the quotes and the escapes. *)
  | Ident of string
  | Array of expr list  (** [[a, b]] *)
  | Object of (string * expr) list  (** [{ key: value, … }] *)
  | Spread of expr * (string * expr) list
      (** [{ ...base, key: value, … }]: the properties of [base], with new
          values for some of them. *)
  | Member of expr * string  (** [target.property] *)
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Conditional of expr * expr * expr  (** [condition ? a : b] *)
  | Call of expr * expr list
  | Arrow of string list * arrow_body  (** [(params) => body] *)
  | Generator of stmt list  (** [(function* () { … })()], a fresh iterator. *)
  | Yield of expr  (** [(yield value)], inside a generator. *)
  | Await of expr  (** [await value], at the top level of the runner. *)

and arrow_body =
  | Expression of expr  (** [(x) => x + 1] *)
  | Block of stmt list  (** [(x) => { … }] *)

and stmt =
  | Const of string * expr
  | Function of string * string list * stmt list
      (** [function name(params) { body }] *)
  | Return of expr
  | Throw_error of string  (** [throw new Error(message);] *)
  | Evaluate of expr  (** An expression as a statement, for what it does. *)
  | If of expr * stmt list * stmt list
      (** [if (condition) { … } else { … }]; an empty second list means no
          [else]. *)
  | Loop of stmt list
      (** [while (true) { … }]: the statements over and over, until one of them
          returns. *)
  | Assign of string * expr
      (** [name = value;], for a parameter of the function around it. *)
  | Continue  (** [continue;]: on to the next turn of the innermost {!Loop}. *)
  | Export of (string * string) list  (** [export { local as exported, … }] *)
  | Import of (string * string) list
      (** [import * as name from "path";], a line for each module: the name that
          everything the module exports goes under, and where it is. *)
  | Comment of string
  | Raw of string
      (** Top-level source text that is printed as it is. It must end with a
          newline. *)

val reserved : string -> bool
(** [reserved name] is true when a JavaScript module cannot or should not bind
    [name]: JavaScript reserves it, as it does [class], or defines something
    under it everywhere, as it does [Error] and [Math], which a module that
    defined the name anew could no longer reach. *)

val to_string : stmt list -> string
(** [to_string program] prints top-level statements as the source of a module,
    with a blank line between them. *)
