(** Advice for programs that used the former standard module [Float]. *)

val rounding_mode : string -> string option
(** The explicit rule for [Float64.to_int] that preserves the behaviour of
    [round], [floor] or [ceiling], whether imported or written qualified. *)

val import_hint : imports:Ast.import list -> Ast.import -> string
(** Suggest a replacement for an unresolved [import Float], using the names that
    this file gives [Float64] and [Rounding] if it imports them. *)
