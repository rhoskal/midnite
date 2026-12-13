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

(* Tokens never span lines, so advancing only moves the column. [count] is a
   number of bytes, each of them a character of its own. *)
let advance lexer count =
  lexer.position <- lexer.position + count;
  lexer.column <- lexer.column + count

(* Move past one character, which can be several bytes long. A column is a
   character, so that a diagnostic lines up under text that is not ASCII. *)
let advance_character lexer =
  let decoded = String.get_utf_8_uchar lexer.source lexer.position in
  lexer.position <- lexer.position + Uchar.utf_decode_length decoded;
  lexer.column <- lexer.column + 1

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

(* Build the token that runs from [start] to the byte offset [stop], on the
   line the cursor is on. [kind_of] receives the token's text. *)
let between lexer start stop kind_of =
  let lexeme = String.sub lexer.source start.offset (stop - start.offset) in
  let location =
    {
      Location.filename = lexer.filename;
      span = { start = start.offset; stop };
      position = { line = lexer.line; column = start.start_column };
    }
  in
  { Token.kind = kind_of lexeme; lexeme; location }

(* Build the token that runs from [start] to the cursor. *)
let finish lexer start kind_of = between lexer start lexer.position kind_of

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
  (* A [.] only belongs to the number when a digit follows it, which leaves
     [1..5] and [1.max] to the parser. *)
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

(* A name or a keyword. One [?] can end a name, as in [empty?], and it is part
   of the token. What such a name can be the name of is for the parser to say:
   here it only has to start with a lowercase letter and not be a keyword. *)
let identifier lexer =
  let start = mark lexer in
  advance_while lexer is_ident_char;
  let stem =
    String.sub lexer.source start.offset (lexer.position - start.offset)
  in
  (* [_] on its own is not a name, so a [?] after it is not the end of one. *)
  let asks = stem <> "_" && peek lexer 0 = Some '?' in
  if asks then advance lexer 1;
  (* [is?empty], or [x?1:2] without its spaces: more of a name after the [?]. *)
  let goes_on =
    asks && match peek lexer 0 with Some c -> is_ident_char c | None -> false
  in
  if goes_on then advance_while lexer (fun c -> is_ident_char c || c = '?');
  finish lexer start (fun lexeme ->
      let invalid reason =
        Token.Error
          (Printf.sprintf "`%s` is not a valid name: %s" lexeme reason)
      in
      let is_upper = 'A' <= stem.[0] && stem.[0] <= 'Z' in
      match Token.keyword stem with
      | _ when goes_on ->
          invalid "a `?` can only be the last character of a name"
      | Some _ when asks ->
          invalid
            (Printf.sprintf
               "`%s` is a reserved word, and a `?` after it does not make it a \
                name"
               stem)
      | Some keyword -> keyword
      | None when asks && is_upper ->
          invalid
            (Printf.sprintf
               "a `?` can only end a name that starts with a lowercase letter; \
                a value that may be missing has the type `Option(%s)`"
               stem)
      | None ->
          if is_upper then Token.UpperIdent lexeme else Token.LowerIdent lexeme)

(* Anything the language has no use for. One whole UTF-8 character is consumed
   so that a stray non-ASCII character yields a single error. *)
let unexpected lexer =
  let start = mark lexer in
  advance_character lexer;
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

(* How far from the cursor the first character is that is not a blank, from
   [offset] on. *)
let rec past_blanks lexer offset =
  match peek lexer offset with
  | Some (' ' | '\t') -> past_blanks lexer (offset + 1)
  | _ -> offset

(* What to write for an operator that applies a function, [<|] or [$]. *)
let applies = "write the call with its parentheses, as in `f(x)`"

let is_hex_digit c =
  is_digit c || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

(* Whether the line ends at the cursor, or the file does. *)
let at_line_end lexer =
  match (peek lexer 0, peek lexer 1) with
  | None, _ | Some '\n', _ | Some '\r', (Some '\n' | None) -> true
  | _ -> false

(* The first thing wrong inside a string literal: the text it is about, from
   [from] to the byte offset [upto], and what to say about it. *)
type flaw = { from : mark; upto : int; message : string }

let escapes = "`\\n`, `\\t`, `\\r`, `\\\"`, `\\\\` and `\\u{…}`"

(* What to say about the escape [text], which is not one. [digits] is the
   hexadecimal digits that follow its first two characters. *)
let not_an_escape text digits =
  let is_not what =
    Printf.sprintf "`%s` is not an escape in a string; %s" text what
  in
  match text.[1] with
  | '\'' -> is_not "a `'` needs no `\\` in front of it"
  | '(' ->
      Printf.sprintf
        "`\\(` does not put a value into a string; join the parts with `<>`, \
         as in `\"hello, \" <> name`"
  | 'x' when digits <> "" ->
      is_not
        (Printf.sprintf "a character is written by its number as `\\u{%s}`"
           digits)
  | ('u' | 'U') when digits <> "" ->
      is_not
        (Printf.sprintf "the number of a character goes in braces, as `\\u{%s}`"
           digits)
  | _ -> is_not ("the escapes are " ^ escapes)

(* A string literal. It ends on the line it starts on. One literal is one
   token whatever is wrong inside it: the scan goes on to the closing quote,
   and the token is then an error about the first flaw, located at that flaw
   and not at the whole literal. *)
let string lexer =
  let start = mark lexer in
  advance lexer 1;
  let text = Buffer.create 16 in
  let flaw = ref None in
  let wrong from message =
    if Option.is_none !flaw then
      flaw := Some { from; upto = lexer.position; message }
  in
  (* [\u{…}], with the cursor on the backslash. *)
  let unicode_escape from =
    advance lexer 3;
    let digits_from = lexer.position in
    advance_while lexer (fun c ->
        c <> '}' && c <> '"' && c <> '\\' && c <> '\n' && c <> '\r');
    let digits =
      String.sub lexer.source digits_from (lexer.position - digits_from)
    in
    let written () =
      String.sub lexer.source from.offset (lexer.position - from.offset)
    in
    match peek lexer 0 with
    | Some '}' -> (
        advance lexer 1;
        let number =
          if
            digits <> ""
            && String.length digits <= 6
            && String.for_all is_hex_digit digits
          then Some (int_of_string ("0x" ^ digits))
          else None
        in
        match number with
        | Some number when Uchar.is_valid number ->
            Buffer.add_utf_8_uchar text (Uchar.of_int number)
        | Some number when number <= 0x10FFFF ->
            wrong from
              (Printf.sprintf
                 "`%s` is not a character; the numbers from D800 to DFFF are \
                  set aside for UTF-16 and never stand for a character of \
                  their own"
                 (written ()))
        | Some _ ->
            wrong from
              (Printf.sprintf
                 "`%s` is not a character; the largest one is `\\u{10FFFF}`"
                 (written ()))
        | None when digits <> "" && String.for_all is_hex_digit digits ->
            (* Too long to be read as a number, zeros in front included. *)
            wrong from
              (Printf.sprintf
                 "`%s` has more than six digits; the number of a character has \
                  six at most, and the largest one is `\\u{10FFFF}`"
                 (written ()))
        | None ->
            wrong from
              (Printf.sprintf
                 "`%s` is not a character; the number of one goes between the \
                  braces in hexadecimal, as in `\\u{1F600}`"
                 (written ())))
    | _ ->
        wrong from
          (Printf.sprintf "`%s` is missing its closing `}`, as in `\\u{1F600}`"
             (written ()))
  in
  (* An escape, with the cursor on the backslash. *)
  let escape () =
    let from = mark lexer in
    let plain c =
      Buffer.add_char text c;
      advance lexer 2
    in
    match peek lexer 1 with
    | Some 'n' -> plain '\n'
    | Some 't' -> plain '\t'
    | Some 'r' -> plain '\r'
    | Some '"' -> plain '"'
    | Some '\\' -> plain '\\'
    | Some 'u' when peek lexer 2 = Some '{' -> unicode_escape from
    | _ ->
        advance lexer 1;
        (* A backslash that ends the line leaves a string that is not closed,
           which is what gets reported. *)
        if not (at_line_end lexer) then begin
          let letter = peek lexer 0 in
          advance_character lexer;
          let digits_from = lexer.position in
          (match letter with
          | Some ('x' | 'u' | 'U') -> advance_while lexer is_hex_digit
          | _ -> ());
          let digits =
            String.sub lexer.source digits_from (lexer.position - digits_from)
          in
          let written =
            String.sub lexer.source from.offset (lexer.position - from.offset)
          in
          wrong from (not_an_escape written digits)
        end
  in
  let rec closes () =
    if at_line_end lexer then false
    else
      match (peek lexer 0, peek lexer 1) with
      | Some '"', _ ->
          advance lexer 1;
          true
      | Some '\\', _ ->
          escape ();
          closes ()
      | Some (('$' | '#') as sigil), Some '{' ->
          let from = mark lexer in
          advance lexer 2;
          wrong from
            (Printf.sprintf
               "`%c{` does not put a value into a string; join the parts with \
                `<>`, as in `\"hello, \" <> name`, or write `\\u{%X}{` for the \
                two characters themselves"
               sigil (Char.code sigil));
          closes ()
      | Some c, _ when Char.code c < 0x20 || c = '\x7F' ->
          let from = mark lexer in
          advance lexer 1;
          wrong from
            (if c = '\t' then "a tab in a string is written `\\t`"
             else
               Printf.sprintf
                 "the control character U+%04X in a string is written `\\u{%X}`"
                 (Char.code c) (Char.code c));
          closes ()
      | _ ->
          let from = mark lexer in
          let decoded = String.get_utf_8_uchar lexer.source lexer.position in
          let length = Uchar.utf_decode_length decoded in
          Buffer.add_string text (String.sub lexer.source lexer.position length);
          advance_character lexer;
          if not (Uchar.utf_decode_is_valid decoded) then
            wrong from "this string holds a byte that is not UTF-8 text";
          closes ()
  in
  if not (closes ()) then
    finish lexer start (fun _ ->
        Token.Error
          "this string is not closed; a string ends on the line it starts on, \
           and a line break in it is written `\\n`")
  else
    match !flaw with
    | Some { from; upto; message } ->
        between lexer from upto (fun _ -> Token.Error message)
    | None -> finish lexer start (fun _ -> Token.String (Buffer.contents text))

(* Text between single quotes or backticks, which is how other languages write
   a string, a character or a template. With no closing quote on the line,
   the opening one is all there is to report. *)
let quoted lexer quote =
  let start = mark lexer in
  advance lexer 1;
  let rec closes () =
    if at_line_end lexer then false
    else
      match peek lexer 0 with
      | Some c when c = quote ->
          advance lexer 1;
          true
      | Some '\\' ->
          advance lexer 1;
          if not (at_line_end lexer) then advance_character lexer;
          closes ()
      | _ ->
          advance_character lexer;
          closes ()
  in
  let closed = closes () in
  (* ['a -> 'b], as OCaml writes type variables: a name follows the opening
     quote, and what looked like the closing quote has a name after it too. *)
  let starts_a_name offset =
    offset < String.length lexer.source
    &&
    let c = lexer.source.[offset] in
    ('a' <= c && c <= 'z') || c = '_'
  in
  if
    closed && quote = '\''
    && starts_a_name (start.offset + 1)
    && starts_a_name lexer.position
  then begin
    lexer.position <- start.offset + 1;
    lexer.column <- start.start_column + 1;
    advance_while lexer (fun c -> is_letter c || is_digit c || c = '_');
    finish lexer start (fun lexeme ->
        Token.Error
          (Printf.sprintf
             "`%s` is not a type variable in Midnite; write `%s`, without the \
              quote"
             lexeme
             (String.sub lexeme 1 (String.length lexeme - 1))))
  end
  else if closed then
    finish lexer start (fun lexeme ->
        let inside = String.sub lexeme 1 (String.length lexeme - 2) in
        (* The same text between double quotes. *)
        let buffer = Buffer.create (String.length inside + 2) in
        let rec copy index =
          if index < String.length inside then
            match inside.[index] with
            | '"' ->
                Buffer.add_string buffer "\\\"";
                copy (index + 1)
            | '\\' when index + 1 < String.length inside ->
                if inside.[index + 1] <> quote then Buffer.add_char buffer '\\';
                Buffer.add_char buffer inside.[index + 1];
                copy (index + 2)
            | c ->
                Buffer.add_char buffer c;
                copy (index + 1)
        in
        copy 0;
        let rewritten = Printf.sprintf "\"%s\"" (Buffer.contents buffer) in
        let is_one_character =
          inside <> ""
          &&
          let first = if inside.[0] = '\\' then 1 else 0 in
          first < String.length inside
          && first
             + Uchar.utf_decode_length (String.get_utf_8_uchar inside first)
             = String.length inside
        in
        Token.Error
          (if quote = '`' then
             Printf.sprintf
               "a string takes double quotes, not backticks; write `%s`"
               rewritten
           else if is_one_character then
             Printf.sprintf
               "`%s` is not a character in Midnite, which has no type for one; \
                write the String `%s`"
               lexeme rewritten
           else
             Printf.sprintf
               "`%s` is not a string in Midnite; write `%s`, with double quotes"
               lexeme rewritten))
  else begin
    lexer.position <- start.offset + 1;
    lexer.column <- start.start_column + 1;
    finish lexer start (fun lexeme ->
        Token.Error
          (if quote = '`' then Printf.sprintf "unexpected character `%s`" lexeme
           else
             "`'` means nothing on its own in Midnite; a string takes double \
              quotes, and a type variable is a plain lowercase name such as \
              `a`"))
  end

let next_token lexer =
  skip_trivia lexer;
  match (peek lexer 0, peek lexer 1) with
  | None, _ -> finish lexer (mark lexer) (fun _ -> Token.EOF)
  | Some c, _ when is_digit c -> number lexer
  | Some c, _ when is_letter c || c = '_' -> identifier lexer
  | Some '"', Some '"' when peek lexer 2 = Some '"' ->
      let start = mark lexer in
      advance lexer 3;
      finish lexer start (fun _ ->
          Token.Error
            "a string that spans lines, written with `\"\"\"`, is not built \
             yet; a string ends on the line it starts on, and a line break in \
             it is written `\\n`")
  | Some '"', _ -> string lexer
  | Some (('\'' | '`') as quote), _ -> quoted lexer quote
  | Some '+', Some '.' -> fixed lexer 2 Token.PlusDot
  | Some '+', Some '+' -> fixed lexer 2 Token.PlusPlus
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
  | Some '<', Some '>' -> fixed lexer 2 Token.LessGreater
  | Some '<', Some '|' ->
      (* [f <| x], as Elm and F# apply a function. *)
      misspelled lexer 2 applies
  | Some '<', _ -> fixed lexer 1 Token.Less
  | Some '>', Some '=' -> fixed lexer 2 Token.GreaterEqual
  | Some '>', _ -> fixed lexer 1 Token.Greater
  | Some '(', _ -> fixed lexer 1 Token.LParen
  | Some ')', _ -> fixed lexer 1 Token.RParen
  | Some '[', _ -> fixed lexer 1 Token.LBracket
  | Some ']', _ -> fixed lexer 1 Token.RBracket
  | Some ',', _ -> fixed lexer 1 Token.Comma
  | Some ':', Some ':' -> fixed lexer 2 Token.ColonColon
  | Some ':', _ -> fixed lexer 1 Token.Colon
  | Some '@', _ -> misspelled lexer 1 "write `++` to append two lists"
  | Some '.', Some '.' when peek lexer 2 = Some '.' ->
      misspelled lexer 3
        "write `first :: rest` for a first element and the rest of a list, or \
         `++` to append two lists"
  | Some '.', Some '.' -> fixed lexer 2 Token.DotDot
  | Some '.', _ -> fixed lexer 1 Token.Dot
  | Some '%', _ -> misspelled lexer 1 "write `mod` instead"
  | Some '~', Some '=' -> misspelled lexer 2 "write `/=` instead"
  | Some '~', _ -> fixed lexer 1 Token.Tilde
  | Some '?', _ ->
      (* A [?] that ends a name is part of that name's token, so this one
         stands alone: [a ? b : c], [a ?? b]. *)
      misspelled lexer 1
        "it can only end the name of a function, as in `empty?`, and a choice \
         between two values is written `if … then … else …`"
  | Some '!', Some '=' -> misspelled lexer 2 "write `/=` instead"
  | Some '&', Some '&' -> misspelled lexer 2 "write `and` instead"
  | Some '|', Some '|' -> misspelled lexer 2 "write `or` instead"
  | Some '|', Some '>' -> fixed lexer 2 Token.Pipe
  | Some '|', Some (' ' | '\t')
    when let gap = past_blanks lexer 1 in
         peek lexer gap = Some '>' && peek lexer (gap + 1) <> Some '=' ->
      (* [x | > f()]. No pattern and no constructor starts with a [>], so this
         [|] starts neither a branch nor a constructor. *)
      misspelled lexer (past_blanks lexer 1 + 1) "write `|>`, without a space"
  | Some '|', _ -> fixed lexer 1 Token.Bar
  | Some '\\', _ ->
      misspelled lexer 1 ~what:"the start of a function"
        "write `fn (x) -> …` instead"
  | Some '$', (Some (' ' | '\t' | '\n' | '\r') | None) ->
      (* [f $ x], as Haskell applies a function. A [$] in front of a name is
         something else, and is only unexpected. *)
      misspelled lexer 1 applies
  | Some _, _ -> unexpected lexer
