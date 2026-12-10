(** Token definitions produced by the lexer.

    A token represents a classified chunk of source input, paired with its
    source [location] for error reporting and diagnostics. *)

(** The kind / shape of a token produced by the lexer. *)
type token_kind =
  | Int64 of int64
  | Plus
  | Minus
  | Times
  | Div
  | LParen
  | RParen
  | EOF  (** End-of-input marker. *)
  | Error of char  (** An unexpected or invalid character. *)

type token = { kind : token_kind; lexeme : string; location : Ast.location }
(** A token paired with its source [location]. *)

val to_string : token -> string
(** [to_string token] returns a human-readable representation of the token.

    Intended primarily for debugging and testing. *)
