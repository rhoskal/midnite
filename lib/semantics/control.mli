(** Where the answer of a checked expression goes.

    Every path in one [t] has the same destination. For a function body that's
    the caller. For the first argument of [Pair(a, b)] it's the point where [a]
    is ready and evaluation of [b] starts.

    A branch that shares the destination is itself a [t]. An operand like a
    condition or argument has its own destination. Keep it as the original
    [Ast.expr] for diagnostics and lookup in {!Core}, and inspect it separately
    with {!expression} when needed. *)

open Common
open Frontend

type call = {
  location : Location.t;
  callee : Ast.expr;
  arguments : Ast.expr list;
}
(** Evaluate the callee first, then each argument in order, including any
    supplied by a pipe. These are the source arguments only. For a named callee,
    {!Core.reference} gives its implicit arguments at [callee], not at the whole
    call. *)

type t = private
  | Return of Ast.expr
      (** Give the value of this expression. In particular a handler stays in
          place until its target has answered. *)
  | Call of call  (** Give the answer of a call directly. *)
  | Recur of call
      (** A direct self-call in tail position. Compute both ordinary arguments
          and evidence using this turn's bindings. The next turn can change
          either, even swapping two implementations. It keeps the handlers. *)
  | Define of Ast.decl * t  (** A local [fun] doesn't run its body here. *)
  | Unpack of Ast.pattern * Ast.expr * t  (** An irrefutable binding. *)
  | Assert of { condition : Ast.expr; message : string; next : t }
      (** Evaluate [condition] once. Only [True] enters [next]. [False] is a
          runtime failure with [message], not an answer to this destination. *)
  | On_success of {
      value : Ast.expr;
      success : string Ast.located;
      payload : Ast.pattern;
      next : t;
    }
      (** Evaluate [value] once. If built with [success] ([Some] or [Ok]), bind
          [payload] and follow [next]. Otherwise give [None] or the same [Err]
          as the answer now, skipping all of [next]. *)
  | If of Ast.expr * t * t
  | Short_circuit of { left : Ast.expr; stop_on : bool; otherwise : t }
      (** Give [left] if it equals [stop_on], otherwise take the right side. *)
  | Match of Ast.expr * (Ast.pattern * t) list
      (** Evaluate the subject once, then follow the first matching branch. *)

val expression : Ast.expr -> t
(** [expression expr] starts a fresh destination. It contains no [Recur]. *)

val function_body : Core.t -> self:Core.id -> Ast.expr -> t * call list
(** [function_body core ~self body] also identifies the [Recur] sites, returning
    them in branch order. Compare the binding, not the instantiated type or
    evidence, which can change on the next turn. *)
