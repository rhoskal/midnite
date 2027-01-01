(** Resolved bindings, types and calls of a checked file. The original syntax
    still gives the structure of the program. Look up a source node once when
    lowering it; keep the binding, not a name or a source span, afterwards. *)

open Common
open Frontend

type id = private { owner : string option; index : int }
(** A binding in one checked entry and its imports. Aliases keep the defining
    module's identity. The index is local to the file, not a source offset.
    [owner = None] denotes the current script or synthetic file of examples;
    their local IDs cannot be compared across files or independent checks. *)

type variable
(** An ordinary type variable in a checked file. Variables can be compared by
    equality, even when two different signatures print both as [a]. *)

val requires : variable -> Types.need -> bool
(** Whether the variable's constraints guarantee this operation. In particular a
    [Fractional] base cannot be instantiated at [Int]. *)

(** The shape of a value after inference, without links to unification cells.
    Nominal types and concrete groups have their program-wide names. An arrow
    describes this use, not the entry point of a generic implementation.
    Inferred effect parameters are display names, not identities: a local
    function's own input and a capture can both be printed as [e]. Don't use
    these names for specialization or infer suspension from this display. *)
type ty =
  | Int
  | Rational
  | Float
  | String
  | Char
  | Bytes
  | Data of string * ty list
  | Variable of variable
  | Arrow of ty list * Requirements.group list * ty

type constructor = private {
  owner : string option;
  name : string;
  only : bool;  (** The only constructor of its type. *)
  typ : ty;
}
(** A constructor has the same module and name in expressions and patterns,
    regardless of aliases. Its type is instantiated at each occurrence. *)

type kind =
  | Value  (** Including a parameter or a function held in a value. *)
  | Function
  | Foreign of int  (** Arity before adding handlers. *)
  | Operation of { group : string; slot : int }
      (** Full group name and position in the declaring group. *)

type scope =
  | Top_level  (** Available from the module. *)
  | Lexical  (** Belongs to one evaluation, even a [fun] without captures. *)

type suspension = Immediate | May_suspend

type invocation = private { handlers : bool; suspension : suspension }
(** Entry contract: whether to supply handlers and whether the implementation
    can return a wait. A particular caller can rule out a wait without changing
    how it calls the implementation. Neither fact rules out failure. *)

val plain : invocation
(** No handler parameter or outward wait. Also used for initializers. *)

val general : invocation
(** Accept handlers and allow a wait. *)

type binding = private {
  id : id;
  name : string;
  location : Location.t;
  kind : kind;
  scope : scope;
  typ : ty;  (** At the definition, sharing variables with its body. *)
  has_plain_entry : bool;
      (** Defines a function that needs no handler parameter. A [Value] never
          defines an entry point, even when it holds such a function. Use
          {!callee} for the contract of a call. *)
  parameters : int list;
      (** Implicit runtime evidence in {!Evidence.runtime} order. *)
}

type reference = private {
  binding : binding;
  typ : ty;  (** At this use, after instantiation. *)
  evidence : Evidence.argument list;
}
(** A use can select fresh evidence even when referring to the enclosing
    function. *)

type target = Named of reference | Constructor of constructor | Computed
type t

val binding : t -> string Ast.located -> binding
(** A declaration, parameter or pattern variable by its original name token. A
    discarded argument [_] doesn't bind a name. *)

val bindings : t -> binding Seq.t
(** All bindings defined in the file, including locals, in no particular order.
*)

val is_predicate : binding -> bool
(** A named function, operation or foreign function whose immediate result is
    [Bool], whether or not the name ends in [?]. *)

val reference : t -> Ast.expr -> reference
(** A [Var] or [QualifiedVar], including the operation named by a handler. *)

val constructor : t -> string Ast.located -> constructor
(** A use of a constructor by its name token, without the qualifier. *)

type 'a operator =
  | Direct  (** A fixed instruction, including a scalar comparison. *)
  | Compare of 'a  (** The selected equality or order. *)
  | Preserve of 'a
      (** One representation for the operands and result, except that an
          exponent is always an [Int]. *)
  | Divide of 'a * 'a  (** Independent representations, in operand order. *)

val operator : t -> Ast.expr -> Evidence.argument operator
(** The implicit inputs of an operator. A representation is either a known
    choice or a parameter. A minus on a literal uses the literal itself. *)

val comparison : t -> Ast.expr -> Evidence.argument option
(** The equality or order selected for this operator. [None] for a scalar
    instruction. A missing use raises [Not_found]. *)

val number : t -> Ast.number Ast.located -> Literal.t
(** The value of a numeric token, or its alternatives in generic code. *)

val pattern_number :
  t -> Ast.number Ast.located -> Literal.t * Evidence.argument option
(** A numeric pattern and the equality selected for it, as in {!comparison}. *)

val provider : t -> string Ast.located -> int list * reference
(** At [f] in [implement ... = f], the evidence parameters of the implementation
    and the use of [f]. They need not take the same evidence. *)

val field_index : t -> string Ast.located -> int
(** The zero-based position of a field read or changed, by its label. In
    [Box(..box, value)] the token [value] is both the label and a variable. *)

val type_of : t -> Ast.expr -> ty
(** The result of evaluating an expression. In particular, the type of a
    function returned by a call is not the type of its callee. *)

val divisor_payload : t -> Ast.binary_op -> Ast.expr -> ty option
(** [divisor_payload file op right] gives the type of the single field to
    extract when the right operand of [/], [div] or [mod] is the standard
    library's opaque [NonZero]. No other operator unwraps it. *)

val invocation : binding -> invocation
(** The entry for calling through a binding. For a [Value] this is always
    [general], not the contract for evaluating its initializer. *)

val callee : t -> Ast.expr -> target * invocation
(** Pass the callee, not the entire call. A call through a value, even a
    top-level one with a pure arrow, uses the general convention. For a named
    [fun], use the contract of the definition, never just the requirements of
    one instantiation. *)

(** {1 During checking} *)

(** An import already has a checked definition. For names within this file,
    recursion and forward references can precede the final definition. *)
type source = Local of string Ast.located | Imported of binding

type pending

val create : unit -> pending
(** Start recording a file or an individual documentation example. *)

val define :
  scope:scope ->
  ?parameters:int list ->
  pending ->
  string Ast.located ->
  kind ->
  Types.t ->
  unit
(** Record a binding once, not the temporary assumptions made for recursion. *)

val refer : pending -> Ast.expr -> source -> Types.t -> Evidence.use -> unit
(** Keep the resolution from the checker's lexical environment. *)

val implement :
  pending ->
  string Ast.located ->
  parameters:int list ->
  source ->
  Types.t ->
  Evidence.use ->
  unit
(** Record the provider at the type required by the implementation. *)

val construct :
  pending ->
  string Ast.located ->
  owner:string option ->
  only:bool ->
  Types.t ->
  unit
(** Record a constructor use, including the head of a pattern or update. *)

val operate : pending -> Ast.expr -> Evidence.use operator -> unit
(** Remember the requests for an arithmetic or comparison operator. *)

val record_number :
  pending ->
  Ast.number Ast.located ->
  Types.t ->
  representation:Evidence.use ->
  equal:Evidence.use ->
  unit
(** Remember a numeric literal and, in patterns, the equality it needs. *)

val pattern_key : pending -> Ast.number Ast.located -> Q.t
(** The key for a numeric pattern when checking coverage after inference. *)

val field : pending -> string Ast.located -> int -> unit
(** Record the position once the constructor is known. *)

val record : pending -> Ast.expr -> Types.t -> unit
(** Remember the type until the enclosing declarations have settled. *)

val inferred_type : pending -> Ast.expr -> Types.t option
(** Recover a type already recorded during inference, for diagnostics only. This
    may scan the file. The type need not be settled yet. *)

val binary_parent :
  pending -> Ast.expr -> (Ast.binary_op * Ast.expr * Ast.expr) option
(** Find an already recorded binary operator with this operand, if any. For
    diagnostics after delayed field resolution. May scan the file. *)

val finish :
  owner:string option ->
  known_as:(string -> string) ->
  pure:string Ast.located list ->
  (pending * Evidence.t * (Requirements.variable -> Requirements.group list))
  list ->
  t
(** Consume the pending entries once the requirements of captured values and all
    evidence have settled. The examples of one module form one synthetic file.
*)
