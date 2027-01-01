(** Token definitions produced by the lexer.

    A token represents a classified chunk of source input, paired with its
    source [location] for error reporting and diagnostics. *)

(** The kind / shape of a token produced by the lexer. *)
type token_kind =
  | Int of int64
      (** An integer literal such as [42], [1_000], [0b101], [0o17] or [0x1F].
          The payload is the number, however it is written. *)
  | MinIntMagnitude of string * string option
      (** The digits of 2^63 in any base. Only a prefix minus can make them an
          [Int]. The error and optional hint are separate so a power can suggest
          grouping the signed base instead of changing its type. *)
  | Dec of Decimal.t
      (** An exact decimal literal, such as [3.14] or [1.5e-3]. *)
  | MinDecMagnitude of string * string option
      (** Like [MinIntMagnitude], for the smallest [Dec]. *)
  | Float of float
      (** A float literal such as [3.14f64] or, with an exponent, [1.5e-3f64].
          The payload is a number, and never an infinite one. *)
  | String of string
      (** A string literal such as ["hello"]. The payload is the text it stands
          for, as UTF-8, with every escape replaced by its character. *)
  | Char of Uchar.t
      (** A character literal such as ['a'] or ['\n']. The payload is the one
          character it stands for. *)
  | LowerIdent of string
      (** A name starting with a lowercase letter or [_]: values, functions and
          parameters. A [_] on its own is lexed as a name too; the parser gives
          it its meaning, which is "not used". The name can end in one [?], as
          in [empty?], and the [?] is part of it; the parser says which names
          can have one. *)
  | UpperIdent of string
      (** A name starting with an uppercase letter: types and constructors. *)
  | Fun
  | Fn
  | Let
  | In
  | If
  | Then
  | Else
  | Type
  | Match
  | Handle
  | With
  | End  (** Closes a [match], a [handle] or an [effect]. *)
  | Where  (** The keyword [where], which starts the constraints of a [fun]. *)
  | Module  (** The keyword [module], which starts the header of a file. *)
  | Import  (** The keyword [import]. *)
  | Exposing
      (** The keyword [exposing], which starts the list of names that a header
          or an import gives. *)
  | As  (** The keyword [as], which gives an imported module another name. *)
  | And
  | Or
  | Not
  | Div  (** The keyword [div]. *)
  | Mod
  | Plus
  | Minus
  | Times
  | Slash  (** [/] *)
  | Power  (** [^] *)
  | ColonColon  (** [::], which puts an element in front of a list *)
  | PlusPlus  (** [++], which appends two lists *)
  | LessGreater  (** [<>], which joins two strings *)
  | EqualEqual  (** [==] *)
  | NotEqual  (** [/=] *)
  | Less
      (** [<], which compares two values, and after a type opens the list of
          what it is applied to: [List<Int>] *)
  | LessEqual
  | Greater  (** [>], which compares two values, and closes such a list *)
  | GreaterEqual
      (** [>=]. Where a [>] that closes such a list is written right in front of
          a [=], the lexer reads the two as this token and the parser takes them
          apart. *)
  | LParen
  | RParen
  | LBracket  (** [\[], which opens a list *)
  | RBracket  (** [\]] *)
  | Comma
  | Colon
  | Arrow
      (** [->], in function types, after the parameters of an [fn] and after the
          pattern of a branch *)
  | Equals  (** [=] *)
  | Bar
      (** [|], between the constructors of a type and in front of each branch of
          a [match] *)
  | Pipe
      (** [|>], between a value and the call that takes it as its first argument
      *)
  | Dot
      (** [.], which joins a module to a name in [Shape.area]. It has no other
          use, and the parser reports one anywhere else. *)
  | DotDot
      (** [..], which stands for every constructor in [Shape(..)]. It has no
          other use, and the parser reports one anywhere else. *)
  | Tilde
      (** [~], in front of a parameter that a call gives by name and in front of
          the argument that gives it *)
  | EOF  (** End-of-input marker. *)
  | Error of string
      (** Invalid input. The payload is a message explaining what is wrong; the
          offending text is the token's [lexeme]. *)

type token = {
  kind : token_kind;
  lexeme : string;
  location : Common.Location.t;
}
(** A token paired with its source [location]. *)

val keyword : string -> token_kind option
(** [keyword name] is the keyword token for [name], if [name] is reserved. *)

val string_literal : string -> string
(** [string_literal text] is the literal that stands for [text], quotes
    included: a quote, a backslash and every control character are written as
    escapes, and everything else as it is. *)

val char_literal : Uchar.t -> string
(** [char_literal character] is the literal that stands for [character], quotes
    included: a single quote, a backslash and a control character are written as
    escapes, and any other character as it is. *)

val kind_name : token_kind -> string
(** [kind_name kind] is the name of the constructor, without its payload, for
    example ["Plus"] or ["LowerIdent"]. Intended for debugging and testing. *)

val describe : token -> string
(** [describe token] describes a token the way a diagnostic should refer to it,
    for example ["`+`"] or ["the name `total`"]. A number is described as it is
    written, ["the number `0x1F`"], and not by its value. *)

val to_string : token -> string
(** [to_string token] returns a human-readable representation of the token.

    Intended primarily for debugging and testing. *)
