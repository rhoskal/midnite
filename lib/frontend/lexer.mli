(** A lexer for tokenizing source code into a stream of tokens.

    The lexer is a hand-written scanner that processes the input string
    character-by-character and produces tokens incrementally.

    The design supports both:
    - batch tokenization (via repeated calls to [next_token])
    - streaming parsing, where a parser pulls tokens on demand

    The lexer never fails. Input it cannot make sense of becomes a [Token.Error]
    token carrying a message, and lexing continues after it.

    A number is an [Int] token or a [Float] token that holds its value. [0x1F]
    is an [Int] written in hexadecimal, and [1.5e-3] a [Float] with an exponent.
    A number with a mistake in it is one error token: letters right after it, an
    underscore that is not between two digits, an [Int] that is too large, and a
    [Float] that is beyond the largest one or too small to tell from zero. So is
    what other languages write for a number in another base, [0X1F], [0b101],
    [0o17] and [0x1.8], and an exponent as the language does not write it,
    [1e3], [1.0E3], [1.0e+3] and [1.0e], each with what to write instead.

    A string literal is one token that holds the text its escapes stand for. A
    literal with a mistake in it is one error token, located at the mistake: at
    the escape that is not one, at the [$\{] that tries to put a value into the
    text, or at the opening quote when the line ends before the string does.

    One character between single quotes, or one escape, is a [Char] token that
    holds the character. Anything else between single quotes is one error token:
    no character, several, which is how other languages write a string and can
    look like one character, or an escape that is not one. A quote with a name
    after it, as OCaml writes a type variable, is an error token of its own, and
    so is [?a], as Elixir writes a character.

    Operators and quotes that other languages use for strings and lists, such as
    ['ab'], [@] and [...], are error tokens with messages of their own. So is
    what they write for a pipe or beside one: [<|], a [$] with a blank or the
    end of the line after it, and a [|] with only blanks between it and a [>],
    which is one token. A [.] and a [..] are tokens wherever they stand; the
    parser knows the two places where they belong.

    One [?] can end a lowercase name, as in [empty?], and is part of that name's
    token. A [?] anywhere else is an error token: after a keyword or a
    capitalised name, in the middle of a name, or on its own.

    The lexer maintains position information (byte offset, line, column) to
    support accurate error reporting. The source is read as UTF-8, and a column
    counts characters, not bytes. *)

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
