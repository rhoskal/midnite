open Common

type t = {
  source : string;
  filename : string;
  mutable position : int; (* current byte index *)
  mutable line : int; (* 1-based *)
  mutable column : int; (* 1-based *)
}

(* Where a token started, captured before its characters are consumed. *)
type mark = { offset : int; start_column : int }

let create source filename =
  { source; filename; position = 0; line = 1; column = 1 }

let copy lexer = { lexer with position = lexer.position }
let is_digit c = '0' <= c && c <= '9'
let is_letter c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
let is_ident_char c = is_letter c || is_digit c || c = '_'

(* The character [offset] bytes ahead of the cursor, if there is one. *)
let peek lexer offset =
  let index = lexer.position + offset in
  if index < String.length lexer.source then Some lexer.source.[index] else None

(* Tokens never span lines, so advancing only moves the column. *)
let advance lexer count =
  lexer.position <- lexer.position + count;
  lexer.column <- lexer.column + count

let advance_while lexer predicate =
  let rec loop () =
    match peek lexer 0 with
    | Some c when predicate c ->
        advance lexer 1;
        loop ()
    | _ -> ()
  in
  loop ()

let rec skip_trivia lexer =
  match peek lexer 0 with
  | Some (' ' | '\t' | '\r') ->
      advance lexer 1;
      skip_trivia lexer
  | Some '\n' ->
      lexer.position <- lexer.position + 1;
      lexer.line <- lexer.line + 1;
      lexer.column <- 1;
      skip_trivia lexer
  | Some '#' ->
      advance_while lexer (fun c -> c <> '\n');
      skip_trivia lexer
  | _ -> ()

let mark lexer = { offset = lexer.position; start_column = lexer.column }

(* Build the token that runs from [start] to the cursor. [kind_of] receives the
   token's text. *)
let finish lexer start kind_of =
  let lexeme =
    String.sub lexer.source start.offset (lexer.position - start.offset)
  in
  let location =
    {
      Location.filename = lexer.filename;
      span = { start = start.offset; stop = lexer.position };
      position = { line = lexer.line; column = start.start_column };
    }
  in
  { Token.kind = kind_of lexeme; lexeme; location }

(* Consume [length] characters as a token of a fixed [kind]. *)
let fixed lexer length kind =
  let start = mark lexer in
  advance lexer length;
  finish lexer start (fun _ -> kind)

(* Underscores may only sit between digits: [1_000] but not [1000_] or
   [1__000]. *)
let well_formed_digits digits =
  let length = String.length digits in
  let rec no_double_underscore index =
    index + 1 >= length
    || (not (digits.[index] = '_' && digits.[index + 1] = '_'))
       && no_double_underscore (index + 1)
  in
  length > 0
  && digits.[0] <> '_'
  && digits.[length - 1] <> '_'
  && no_double_underscore 0

let without_underscores text = String.concat "" (String.split_on_char '_' text)

let number lexer =
  let start = mark lexer in
  let is_digit_or_underscore c = is_digit c || c = '_' in
  advance_while lexer is_digit_or_underscore;
  (* A [.] only belongs to the number when a digit follows it, which keeps
     [1..5] and [x.y] free for later. *)
  let is_float =
    match (peek lexer 0, peek lexer 1) with
    | Some '.', Some c when is_digit c ->
        advance lexer 1;
        advance_while lexer is_digit_or_underscore;
        true
    | _ -> false
  in
  (* Letters glued to a number, as in [12abc] or [1e5], make one malformed
     literal rather than a number followed by a name. *)
  let has_suffix =
    match peek lexer 0 with
    | Some c when is_letter c ->
        advance_while lexer is_ident_char;
        true
    | _ -> false
  in
  finish lexer start (fun lexeme ->
      let invalid reason =
        Token.Error
          (Printf.sprintf "`%s` is not a valid number: %s" lexeme reason)
      in
      if has_suffix then
        invalid "a number cannot be followed directly by letters"
      else if
        not (List.for_all well_formed_digits (String.split_on_char '.' lexeme))
      then invalid "underscores can only go between digits"
      else
        let digits = without_underscores lexeme in
        if is_float then Token.Float (float_of_string digits)
        else
          match Int64.of_string_opt digits with
          | Some n -> Token.Int n
          | None ->
              Token.Error
                (Printf.sprintf
                   "the integer `%s` is too large; the largest Int is %Ld"
                   lexeme Int64.max_int))

let identifier lexer =
  let start = mark lexer in
  advance_while lexer is_ident_char;
  finish lexer start (fun lexeme ->
      match Token.keyword lexeme with
      | Some keyword -> keyword
      | None ->
          if 'A' <= lexeme.[0] && lexeme.[0] <= 'Z' then Token.UpperIdent lexeme
          else Token.LowerIdent lexeme)

(* Anything the language has no use for. One whole UTF-8 character is consumed
   so that a stray non-ASCII character yields a single error. *)
let unexpected lexer =
  let start = mark lexer in
  let decoded = String.get_utf_8_uchar lexer.source lexer.position in
  advance lexer (Uchar.utf_decode_length decoded);
  finish lexer start (fun lexeme ->
      Token.Error (Printf.sprintf "unexpected character `%s`" lexeme))

(* Spellings from other languages that are written differently here. [what] is
   the thing the text is in those languages, and [advice] says what to write
   instead. *)
let misspelled ?(what = "an operator") lexer length advice =
  let start = mark lexer in
  advance lexer length;
  finish lexer start (fun lexeme ->
      Token.Error
        (Printf.sprintf "`%s` is not %s in Midnite; %s" lexeme what advice))

let next_token lexer =
  skip_trivia lexer;
  match (peek lexer 0, peek lexer 1) with
  | None, _ -> finish lexer (mark lexer) (fun _ -> Token.EOF)
  | Some c, _ when is_digit c -> number lexer
  | Some c, _ when is_letter c || c = '_' -> identifier lexer
  | Some '+', Some '.' -> fixed lexer 2 Token.PlusDot
  | Some '+', _ -> fixed lexer 1 Token.Plus
  | Some '-', Some '.' -> fixed lexer 2 Token.MinusDot
  | Some '-', Some '>' -> fixed lexer 2 Token.Arrow
  | Some '-', _ -> fixed lexer 1 Token.Minus
  | Some '*', Some '.' -> fixed lexer 2 Token.TimesDot
  | Some '*', Some '*' ->
      misspelled lexer 2 "write `^` for Int powers or `^.` for Float powers"
  | Some '*', _ -> fixed lexer 1 Token.Times
  | Some '/', Some '=' -> fixed lexer 2 Token.NotEqual
  | Some '/', Some '.' -> fixed lexer 2 Token.DivDot
  | Some '/', Some '/' ->
      misspelled lexer 2 "write `div` to divide Ints, or `#` to start a comment"
  | Some '/', _ ->
      misspelled lexer 1 "write `div` to divide Ints or `/.` to divide Floats"
  | Some '^', Some '.' -> fixed lexer 2 Token.PowerDot
  | Some '^', _ -> fixed lexer 1 Token.Power
  | Some '=', Some '=' -> fixed lexer 2 Token.EqualEqual
  | Some '=', Some '>' ->
      misspelled lexer 2 ~what:"an arrow" "write `->` instead"
  | Some '=', _ -> fixed lexer 1 Token.Equals
  | Some '<', Some '=' -> fixed lexer 2 Token.LessEqual
  | Some '<', _ -> fixed lexer 1 Token.Less
  | Some '>', Some '=' -> fixed lexer 2 Token.GreaterEqual
  | Some '>', _ -> fixed lexer 1 Token.Greater
  | Some '(', _ -> fixed lexer 1 Token.LParen
  | Some ')', _ -> fixed lexer 1 Token.RParen
  | Some ',', _ -> fixed lexer 1 Token.Comma
  | Some ':', _ -> fixed lexer 1 Token.Colon
  | Some '%', _ -> misspelled lexer 1 "write `mod` instead"
  | Some '!', Some '=' -> misspelled lexer 2 "write `/=` instead"
  | Some '&', Some '&' -> misspelled lexer 2 "write `and` instead"
  | Some '|', Some '|' -> misspelled lexer 2 "write `or` instead"
  | Some '|', _ -> fixed lexer 1 Token.Bar
  | Some '\\', _ ->
      misspelled lexer 1 ~what:"the start of a function"
        "write `fn (x) -> …` instead"
  | Some _, _ -> unexpected lexer
