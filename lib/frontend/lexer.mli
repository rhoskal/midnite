(** A lexer for tokenizing source code into a stream of tokens.

    The lexer is a hand-written scanner that processes the input string
    character-by-character and produces tokens incrementally.

    The design supports both:
    - batch tokenization (via repeated calls to [next_token])
    - streaming parsing, where a parser pulls tokens on demand

    The lexer never fails. Input it cannot make sense of becomes a [Token.Error]
    token carrying a message, and lexing continues after it.

    The lexer maintains position information (byte offset, line, column) to
    support accurate error reporting. *)

type t
(** The lexer state.

    This is a mutable cursor over the source input, tracking the current
    position, line, and column. *)

val create : string -> string -> t
(** [create source filename] initializes a new lexer over [source].

    The [filename] is used for location tracking in generated tokens. *)

val copy : t -> t
(** [copy lexer] is a second lexer at the same place in the same source.
    Advancing one does not move the other, so a parser can read ahead on the
    copy without consuming anything. *)

val next_token : t -> Token.token
(** [next_token lexer] returns the next token and advances the lexer.

    This function:
    - skips leading whitespace and [#] line comments
    - consumes the next token from the input
    - returns [Token.EOF] when the end of input is reached

    The lexer is advanced as a side effect.

    This function is suitable for streaming use, where tokens are consumed
    incrementally by a parser. *)
