(** A lexer for tokenizing source code into a stream of tokens.

    This lexer is implemented as a simple deterministic finite automaton (DFA),
    processing the input string character-by-character and producing tokens
    incrementally.

    The design supports both:
    - batch tokenization (via repeated calls to [next_token])
    - streaming parsing, where a parser pulls tokens on demand

    The lexer maintains position information (byte offset, line, column) to
    support accurate error reporting. *)

type t
(** The lexer state.

    This is a mutable cursor over the source input, tracking the current
    position, line, and column. *)

val create : string -> string -> t
(** [create source filename] initializes a new lexer over [source].

    The [filename] is used for location tracking in generated tokens. *)

val next_token : t -> Token.token
(** [next_token lexer] returns the next token and advances the lexer.

    This function:
    - skips leading whitespace
    - consumes the next token from the input
    - returns [Token.EOF] when the end of input is reached

    The lexer is advanced as a side effect.

    This function is suitable for streaming use, where tokens are consumed
    incrementally by a parser. *)

val skip_whitespace : t -> unit
(** [skip_whitespace lexer] advances the lexer past any whitespace characters.

    This updates line and column information appropriately. *)
