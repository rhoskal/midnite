(** Parser for the language.

    This is a recursive-descent parser with a single token of lookahead. It
    consumes tokens from the lexer on demand (streaming style).

    Design principles:
    - Simple and explicit state (only the current token is cached)
    - Clear separation between "peeking" and "consuming"
    - Good error messages through precise locations *)

(** Parser errors.

    Parse errors are raised as exceptions so they can be caught by the caller.
    This gives control over error reporting and recovery. *)

type error =
  | Unexpected_token of { expected : Token.token_kind; actual : Token.token }
      (** The parser encountered a token that didn't match what was expected. *)

exception Error of error
(** The exception raised on parse errors. *)

type t
(** The parser state.

    Holds the underlying lexer and the currently peeked token (lookahead of 1).
*)

val create : Lexer.t -> t
(** [create lexer] creates a new parser that will pull tokens from [lexer]. *)

val peek : t -> Token.token
(** [peek parser] returns the next token without consuming it.

    This is the core of the "lookahead of 1" design. Calling [peek] multiple
    times without consuming returns the same token. *)

val consume : t -> unit
(** [consume parser] advances the parser by consuming the current peeked token.

    After [consume], the next call to [peek] will return the subsequent token.
*)

val expect : t -> Token.token_kind -> Token.token
(** [expect parser expected_kind] checks that the next token has the given kind.

    - If it matches, the token is consumed and returned.
    - If it doesn't match, a parse error is raised (with location information).
*)

val parse_expr : t -> Ast.expr
(** [parse_expr parser] parses one complete expression, respecting operator
    precedence and and left-associativity.*)
