(** Abstract syntax tree (AST) definitions.

    The AST separates structural information (the shape of expressions) from
    source location metadata. Every node can be annotated with a precise
    [location], enabling accurate error reporting and diagnostics.

    Locations track both:
    - raw byte offsets ([span]) for precise slicing of the source buffer
    - human-readable positions ([position]) for user-facing messages *)

type span = { start : int; stop : int }
(** Raw byte offsets in the source buffer.

    [start] is inclusive and [stop] is exclusive. *)

type position = { line : int; column : int }
(** Human-readable source position.

    Both [line] and [column] are 1-based. *)

type location = { filename : string; span : span; position : position }
(** Full source location for a syntactic element.

    Includes:
    - [filename]: the source file
    - [span]: byte offsets within the source
    - [position]: starting line/column for display *)

type 'a located = { location : location; node : 'a }
(** A value paired with its source location.

    This is used to annotate AST nodes with their origin in the source code. *)

(** Represents the structure of expressions before location annotation. *)
type expr_node =
  | Int of int64
  | Binary of binary_op * expr * expr
  | UnaryMinus of expr

(** Binary operators with precedence levels:
    - Highest: * /
    - Lowest: + - *)
and binary_op = Add | Sub | Mul | Div

and expr = expr_node located
(** An expression annotated with its source [location]. *)

val mk : location -> 'a -> 'a located
(** [mk location node] constructs a located value. *)
