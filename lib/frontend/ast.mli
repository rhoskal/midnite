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
  | Concat  (** [<>]: joins two [String]s *)
  | Cons  (** [::]: puts an element in front of a list *)
  | Append  (** [++]: appends two lists *)

(** A type as written in an annotation. *)
type type_expr_node =
  | TypeName of string * type_expr list
      (** A named type with the types it is applied to: [Int] has none,
          [Option(a)] has one. *)
  | TypeVariable of string
      (** A type variable such as [a]: a lowercase name that stands for any
          type. *)
  | TypeFunction of type_expr list * type_expr
      (** A function type: its parameter types, then its result type, as in
          [(Int, Float) -> Bool]. *)

and type_expr = type_expr_node located

(** What a branch of a [match] takes apart. *)
type pattern_node =
  | PatternWildcard  (** [_]: matches anything and names nothing. *)
  | PatternName of string  (** A name: matches anything and names it. *)
  | PatternInt of int64  (** An [Int] literal, such as [0] or [-1]. *)
  | PatternString of string
      (** A [String] literal, given as the text it stands for. *)
  | PatternList of pattern list
      (** A list of exactly as many elements as there are patterns, with a
          pattern for each: [[]], [[only]], [[first, second]]. *)
  | PatternCons of pattern * pattern
      (** [first :: rest]: a list that has a first element, with a pattern for
          it and one for the list of the others. *)
  | PatternConstructor of string located * pattern list
      (** A constructor with a pattern for each of its arguments: [None],
          [Node(left, _, Leaf)]. *)

and pattern = pattern_node located
(** A pattern. Parentheses around one leave no node behind, but its location
    covers them. *)

(** Represents the structure of expressions before location annotation. *)
type expr_node =
  | Int of int64
  | Float of float
  | String of string
      (** A string literal, given as the text it stands for, in UTF-8. *)
  | List of expr list  (** A list literal: [[]], [[1, 2, 3]]. *)
  | Var of string  (** A reference to a value, parameter or function. *)
  | Constructor of string
      (** A constructor such as [True] or [Some]. One that carries data is
          applied with a [Call]. *)
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Call of expr * expr list  (** [callee(arguments)] *)
  | If of expr * expr * expr  (** [if condition then a else b] *)
  | Let of decl list * expr  (** [let declarations in body] *)
  | Lambda of param list * expr
      (** An anonymous function: [fn (params) -> body] *)
  | Match of { keyword : Location.t; subject : expr; branches : branch list }
      (** [match subject with | pattern -> body … end]. [keyword] is where the
          word [match] is: diagnostics about the match as a whole point there,
          because the location of the expression can be that of the parentheses
          around it. *)

and expr = expr_node located
(** An expression annotated with its source [location]. *)

and branch = { pattern : pattern; body : expr }
(** One branch of a [match]: [| pattern -> body]. *)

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
      constraints : constraint_decl list;
      body : expr;
    }
      (** [fun name(params) = body], with a return type and a [where] clause
          where they are written: [fun name(params) : Type where a : Eq = body]
      *)

and decl = decl_node located

and constraint_decl = {
  variable : string located;  (** The type variable it is about. *)
  constraint_name : string located;
      (** What the variable has to be, such as [Eq]. The parser takes any
          capitalised name; the type checker knows which constraints there are.
      *)
}
(** One constraint in the [where] clause of a [fun]: [a : Eq]. *)

and param = { name : string located; annotation : type_expr option }
(** A parameter of a [fun] or of an [fn]: [name] or [name : Type]. Without an
    annotation, the type is inferred. A parameter named [_] is not used: it
    names nothing, and several parameters can be written that way. *)

type constructor_decl = { name : string located; fields : type_expr list }
(** A constructor in a type declaration, with the types of the data it carries:
    [Circle(Float)], or [None] with no data. *)

type type_decl = {
  name : string located;
  params : string located list;
      (** The type variables the type takes, as in [Option(a)]. *)
  constructors : constructor_decl list;
  location : Location.t;
}
(** [type Name(params) = Constructor(fields) | …]. A type is declared at the top
    level of a file. *)

type program = {
  types : type_decl list;  (** The type declarations, in source order. *)
  declarations : decl list;  (** The functions and values, in source order. *)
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

val decl_body : decl -> expr
(** [decl_body decl] is the definition of a value or of a function. *)

val children : expr -> expr list
(** [children expr] is the expressions directly inside [expr], in source order:
    the operands of an operator, the callee and the arguments of a call, the
    definitions and the body of a [let], the body of an [fn], and the subject
    and the branch bodies of a [match]. *)

val unused : string
(** The name that marks a parameter as not used: ["_"]. *)

val type_expr_source : type_expr -> string
(** [type_expr_source ty] is the type as it is written in source, such as
    ["(Option(a)) -> Int"]. *)

val pattern_source : pattern -> string
(** [pattern_source pattern] is the pattern as it is written in source, such as
    ["Node(left, _, Leaf)"] or ["first :: rest"]. *)
