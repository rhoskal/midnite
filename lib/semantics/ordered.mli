(** Ordered computations for one checked declaration. Operands are already
    available. A block produces one value for the computation following it; it
    is not a function or a new invocation. No lookup in the source tree is
    needed after {!lower}. *)

open Common
open Frontend

(** Compare source bindings by {!Core.id}. Temporary indices and site numbers
    are local to one lowering, including all its nested functions. *)
type name =
  | Source of Core.binding
  | Temporary of { index : int; typ : Core.ty }

val compare_name : name -> name -> int
(** Compare identities within a definition, without traversing types. *)

val name_type : name -> Core.ty
(** The type of the stored value, at its definition. *)

type 'a typed = private { node : 'a; typ : Core.ty; location : Location.t }
(** The type at this use, not necessarily the type at the definition. *)

type literal = Literal.t
(** A resolved literal, possibly reading a representation parameter. *)

type operand =
  | Literal of literal
  | Read of name
  | Constructor of Core.constructor

type atom = operand typed

type target =
  | Named of Core.reference
      (** Includes calls through values. Naming a value doesn't identify its
          implementation. The reference carries this use's evidence. *)
  | Construct of Core.constructor
  | Computed of atom

type call = private {
  site : int;
  target : target;
  arguments : atom list;
  invocation : Core.invocation;
      (** The callee's entry, even when the caller cannot park. *)
}

val target_type : target -> Core.ty
(** The instantiated arrow of the callee, before applying it. *)

type pattern =
  | Wildcard
  | Name of Core.binding
  | Constant of literal * Evidence.argument option
      (** The same equality as for an expression comparison. *)
  | Prefix of string * pattern
  | List_pattern of pattern list
  | Cons of pattern * pattern
  | Constructed of Core.constructor * pattern list

val fold_bindings :
  ?constant:('a -> literal -> Evidence.argument option -> 'a) ->
  ('a -> Core.binding -> 'a) ->
  'a ->
  pattern ->
  'a
(** Visit the names introduced on matching a pattern, in order. [constant]
    visits the inputs needed to test a literal. *)

type body = private
  | Bind of name * operation typed * body
      (** Run the operation before the body, even for an unused result. *)
  | Block of name * body typed * body
      (** Every exit of the first body supplies the named result to the second.
          The second body occurs once, regardless of the exit count. *)
  | Define of Core.binding * func * body
      (** Bind a local function, in scope in its own body and the rest of this
          one. Its body doesn't run here. *)
  | Unpack of pattern * atom * body  (** An irrefutable pattern. *)
  | Assert of { condition : atom; message : string; next : body }
      (** The [Bool] is ready, with the location of its source expression.
          Continue on [True], otherwise fail at run time with [message]. *)
  | On_success of {
      value : atom;
      success : Core.constructor;
      payload : pattern;
      next : body;
    }
      (** On failure finish the current destination with [None] or the same
          [Err] payload at the destination's type. Only success enters [next].
      *)
  | If of atom * body * body
  | Match of atom * (pattern * body) list
  | Finish of operation typed
      (** Finish this destination. Even a call here can have work left in the
          enclosing invocation, e.g. when finishing a [Block]. *)
  | Recur of {
      location : Location.t;
      callee : Core.reference;
      arguments : atom list;
    }
      (** Transfer the arguments and evidence together to the next turn. Not a
          call or a suspension point. *)

and operation = private
  | Atom of operand
  | Call of call
  | Bind_evidence of Core.reference
      (** Take a function as a value with the evidence selected here. *)
  | Not of atom
  | Negate of atom * Evidence.argument
      (** The operand and its numeric representation. *)
  | Binary of Ast.binary_op * atom * atom * Evidence.argument Core.operator
      (** The operator's implicit inputs are ready too. Short-circuiting
          operators are control flow, never binary operations here. *)
  | List of atom list
  | Field of atom * int
  | Update of Core.constructor * atom * (int * atom) list
      (** Changes in evaluation order, with their resolved field positions. *)
  | Lambda of func
  | Handle of {
      initial : (Core.binding * atom) option;
      target : body typed;
      answers : (Core.reference * func) list;
    }
      (** The initial state is ready before entering the target. Each answer
          names its resolved operation and runs under the frame's parent. *)

and func = private {
  index : int;
  entry : Core.invocation;
      (** Each function has its own contract. Lambdas and handler answers use
          the general entry, even if made in a plain invocation. *)
  params : Core.binding option list;  (** [None] for a discarded parameter. *)
  result : body typed;
  loop : bool;  (** At least one [Recur] in this function. *)
}

type definition = private
  | Function of Core.binding * func
  | Value of Core.binding * body typed

val entry : definition -> Core.invocation
(** The function's entry or the plain initialization of a top-level value. Calls
    through the resulting value are a separate question. *)

val lower : Core.t -> Ast.decl -> definition
(** Lower a top-level declaration using its original nodes in {!Core} and the
    destinations and self-calls identified by {!Control}. *)
