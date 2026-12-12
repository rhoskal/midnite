(** Abstract syntax tree (AST) definitions.

    The AST separates structural information (the shape of the program) from
    source location metadata. Every node is annotated with a precise
    [Location.t], enabling accurate error reporting and diagnostics. *)

open Common

type 'a located = { location : Location.t; node : 'a }
(** A value paired with its source location.

    This is used to annotate AST nodes with their origin in the source code. *)

type unary_op =
  | Negate  (** [-x] on an [Int] *)
  | NegateFloat
      (** [-.x] on a [Float]; also a [-] written in front of a [Float] literal,
          as in [-1.5] *)
  | Not  (** [not x] on a [Bool] *)

type binary_op =
  | Add  (** [+] *)
  | Sub  (** [-] *)
  | Mul  (** [*] *)
  | Div  (** [div]: [Int] division, rounded down *)
  | Mod  (** [mod]: the remainder that goes with [div] *)
  | AddFloat  (** [+.] *)
  | SubFloat  (** [-.] *)
  | MulFloat  (** [*.] *)
  | DivFloat  (** [/.] *)
  | Pow  (** [^]: [Int] exponentiation *)
  | PowFloat  (** [^.]: [Float] exponentiation *)
  | Eq  (** [==] *)
  | NotEq  (** [/=] *)
  | Lt  (** [<] *)
  | LtEq  (** [<=] *)
  | Gt  (** [>] *)
  | GtEq  (** [>=] *)
  | And  (** [and] *)
  | Or  (** [or] *)
  | Xor  (** [xor] *)

(** A type as written in an annotation. *)
type type_expr_node =
  | TypeName of string  (** A named type such as [Int]. *)
  | TypeVariable of string
      (** A type variable such as [a]: a lowercase name that stands for any
          type. *)
  | TypeFunction of type_expr list * type_expr
      (** A function type: its parameter types, then its result type, as in
          [(Int, Float) -> Bool]. *)

and type_expr = type_expr_node located

(** Represents the structure of expressions before location annotation. *)
type expr_node =
  | Int of int64
  | Float of float
  | Var of string  (** A reference to a value, parameter or function. *)
  | Constructor of string  (** A constructor such as [True]. *)
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Call of expr * expr list  (** [callee(arguments)] *)
  | If of expr * expr * expr  (** [if condition then a else b] *)
  | Let of decl list * expr  (** [let declarations in body] *)
  | Lambda of param list * expr
      (** An anonymous function: [fn (params) -> body] *)

and expr = expr_node located
(** An expression annotated with its source [location]. *)

(** A declaration. The same forms appear at the top level of a file and inside a
    [let] block. *)
and decl_node =
  | Value of {
      name : string located;
      annotation : type_expr option;
      body : expr;
    }  (** [name = body] or [name : Type = body] *)
  | Function of {
      name : string located;
      params : param list;
      return_type : type_expr option;
      body : expr;
    }  (** [fun name(params) = body] or [fun name(params) : Type = body] *)

and decl = decl_node located

and param = { name : string located; annotation : type_expr option }
(** A parameter of a [fun] or of an [fn]: [name] or [name : Type]. Without an
    annotation, the type is inferred. *)

type program = {
  declarations : decl list;
  eof : Location.t;  (** Where the file ends; used to report a missing [main]. *)
}
(** A whole source file. *)

val mk : Location.t -> 'a -> 'a located
(** [mk location node] constructs a located value. *)

val unary_op_symbol : unary_op -> string
(** [unary_op_symbol op] is the operator as written in source, e.g. ["not"]. *)

val binary_op_symbol : binary_op -> string
(** [binary_op_symbol op] is the operator as written in source, e.g. ["+."]. *)

val decl_name : decl -> string located
(** [decl_name decl] is the name a declaration introduces. *)
