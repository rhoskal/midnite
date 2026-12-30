(** A lexer for tokenizing source code into a stream of tokens.

    The lexer is a hand-written scanner that processes the input string
    character-by-character and produces tokens incrementally.

    The design supports both:
    - batch tokenization (via repeated calls to [next_token])
    - streaming parsing, where a parser pulls tokens on demand

    The lexer never fails. Input it cannot make sense of becomes a [Token.Error]
    token carrying a message, and lexing continues after it.

    A number is an [Int], [Decimal] or [Float64] token holding its value.
    [0b101], [0o17] and [0x1f64] are [Int]s in binary, octal and hexadecimal. A
    point selects an exact [Decimal], as in [1.5e-3], unless the number ends
    with the [f64] suffix, as in [1.5e-3f64]. The digits of 2^63 alone have
    their own token, [MinIntMagnitude], for the parser to recognise the smallest
    [Int]. A number with a mistake in it is one error token: a digit outside its
    base, letters right after it, an underscore that is not between two digits,
    an [Int] that is too large, a [Decimal] that cannot be represented exactly,
    or a [Float64] that is beyond the largest one or too small to tell from
    zero. So is a number with an uppercase prefix or a point after a prefix, as
    in [0B101], [0O17], [0X1F] and [0x1.8], and an exponent as the language does
    not write it, [1e3], [1.0E3], [1.0e+3] and [1.0e], each with what to write
    instead.

    A string literal is one token that holds the text its escapes stand for. In
    a multiline string the lexer removes the indentation of the closing triple
    quotes and joins the lines between the delimiters with [\n]. A literal with
    a mistake in it is one error token, located at the mistake: at a bad escape,
    a line that needs more indentation or the opening quotes of an unclosed
    string.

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

    A [#] starts a comment. Comments make no tokens: {!take_comments} gives the
    plain comments as written, and {!take_docs} the lines of doc comments. Each
    line of a doc comment starts with exactly two [#], followed by a space or
    the end of the line. Anything else there, as in [##text], makes an error
    token of the line. Three [#] or more start a plain comment like one [#].

    The lexer maintains position information (byte offset, line, column) to
    support accurate error reporting. The source is read as UTF-8, and a column
    counts characters, not bytes. *)

open Common

type t
(** The lexer state.

    This is a mutable cursor over the source input, tracking the current
    position, line, and column. *)

val create : ?padding:Location.span list -> string -> string -> t
(** [create source filename] initializes a new lexer over [source].

    The [filename] is used for location tracking in generated tokens. When
    reading an example, [padding] gives spans of blanks immediately after line
    breaks that preserve byte offsets but precede column one. The lexer skips
    them even inside a multiline string. *)

val copy : t -> t
(** [copy lexer] is a second lexer at the same place in the same source.
    Advancing one does not move the other, so a parser can read ahead on the
    copy without consuming anything. *)

val text : t -> Location.span -> string
(** The original spelling of a span in the lexer's source, without moving the
    cursor. *)

type comment = {
  text : string;
      (** From the first [#] up to but not including the line break, with all
          spaces and tabs as written. *)
  location : Location.t;  (** The span and starting position of [text]. *)
  after_code : bool;  (** Whether a token precedes it on the same line. *)
}
(** A plain comment, for the formatter. *)

type doc_line = {
  text : string;
      (** What follows the [##] and the space after it, without the blanks at
          its end. It is empty for a line that is [##] alone. *)
  location : Location.t;
      (** From the first [#] to the end of the text. The text starts three bytes
          and three columns after it. *)
  after_code : bool;
      (** Whether a token stands in front of it on its line, as in
          [x = 1 ## one]. *)
}
(** One line of a doc comment. *)

val next_token : t -> Token.token
(** [next_token lexer] returns the next token and advances the lexer.

    This function:
    - skips leading whitespace and comments, keeping the comments for
      {!take_comments} and {!take_docs}
    - consumes the next token from the input
    - returns [Token.EOF] when the end of input is reached

    The lexer is advanced as a side effect.

    This function is suitable for streaming use, where tokens are consumed
    incrementally by a parser. *)

val last_token_line : t -> int
(** [last_token_line lexer] is the line where the last token ended, or zero
    before the first token. A multiline string starts on an earlier line. *)

val take_comments : t -> comment list
(** [take_comments lexer] returns the plain comments skipped since the last
    call, in source order. Reading through [Token.EOF] includes any comments
    after the last token. Taking these comments leaves doc comments and any
    copies of the lexer alone. *)

val take_docs : t -> doc_line list
(** [take_docs lexer] is every line of a doc comment that [lexer] has skipped
    since the last call, in source order. After a call of {!next_token} those
    are the lines between the token before and the token that it returned. A
    copy of a lexer keeps lines of its own, so reading ahead on one takes
    nothing from the other. *)
