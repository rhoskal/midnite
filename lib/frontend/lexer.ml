open Common
module Padding = Map.Make (Int)

type comment = { text : string; location : Location.t; after_code : bool }
type doc_line = { text : string; location : Location.t; after_code : bool }

type t = {
  source : string;
  filename : string;
  padding : int Padding.t; (* bytes before column one in examples *)
  mutable position : int; (* current byte index *)
  mutable line : int; (* 1-based *)
  mutable column : int; (* 1-based *)
  mutable token_line : int; (* where the last token ends, 0 before the first *)
  (* Comments since they were last taken, the last one first. Only the
     formatter needs the text of a plain comment, so [take_comments] copies it. *)
  mutable comments : (Location.t * bool) list;
  mutable docs : doc_line list;
}

(* Where a token started, captured before its characters are consumed. *)
type mark = { offset : int; start_line : int; start_column : int }

let create ?(padding = []) source filename =
  let padding =
    List.fold_left
      (fun map { Location.start; stop } -> Padding.add start stop map)
      Padding.empty padding
  in
  {
    source;
    filename;
    padding;
    position = 0;
    line = 1;
    column = 1;
    token_line = 0;
    comments = [];
    docs = [];
  }

let copy lexer = { lexer with position = lexer.position }
let last_token_line lexer = lexer.token_line
let is_digit c = '0' <= c && c <= '9'
let is_letter c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
let is_ident_char c = is_letter c || is_digit c || c = '_'

let is_hex_digit c =
  is_digit c || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

(* The character [offset] bytes ahead of the cursor, if there is one. *)
let peek lexer offset =
  let index = lexer.position + offset in
  if index < String.length lexer.source then Some lexer.source.[index] else None

(* Move past [count] single-byte characters on the current line. *)
let advance lexer count =
  lexer.position <- lexer.position + count;
  lexer.column <- lexer.column + count

(* Column one after the [\n] at [offset]. Reading ahead for a closing
   delimiter must skip the same padding as advancing the cursor does. *)
let after_newline lexer offset =
  let start = offset + 1 in
  Option.value (Padding.find_opt start lexer.padding) ~default:start

let newline lexer =
  lexer.position <- after_newline lexer lexer.position;
  lexer.line <- lexer.line + 1;
  lexer.column <- 1

let character_width lexer =
  Uchar.utf_decode_length (String.get_utf_8_uchar lexer.source lexer.position)

(* Move past one character, which can be several bytes long. A column is a
   character, so that a diagnostic lines up under text that is not ASCII. *)
let advance_character lexer =
  lexer.position <- lexer.position + character_width lexer;
  lexer.column <- lexer.column + 1

let advance_while lexer predicate =
  let source = lexer.source in
  let rec stop index =
    if index < String.length source && predicate source.[index] then
      stop (index + 1)
    else index
  in
  advance lexer (stop lexer.position - lexer.position)

(* Whether the line or file ends [offset] bytes ahead of the cursor. *)
let at_line_end ?(offset = 0) lexer =
  match (peek lexer offset, peek lexer (offset + 1)) with
  | None, _ | Some '\n', _ | Some '\r', (Some '\n' | None) -> true
  | _ -> false

(* A plain comment is kept as written. Only a doc comment loses the blanks
   at its end and the [##] and one space at its start. *)
let comment lexer ~doc =
  let start = lexer.position and column = lexer.column in
  let rec rest () =
    if not (at_line_end lexer) then begin
      advance_character lexer;
      rest ()
    end
  in
  rest ();
  let is_blank c = c = ' ' || c = '\t' || c = '\r' in
  let rec text_stop index =
    if index > start + 2 && is_blank lexer.source.[index - 1] then
      text_stop (index - 1)
    else index
  in
  let stop = if doc then text_stop lexer.position else lexer.position in
  let location =
    {
      Location.filename = lexer.filename;
      span = { start; stop };
      position = { line = lexer.line; column };
    }
  in
  let after_code = lexer.token_line = lexer.line in
  if doc then
    let text =
      if stop <= start + 3 then ""
      else String.sub lexer.source (start + 3) (stop - start - 3)
    in
    lexer.docs <- { text; location; after_code } :: lexer.docs
  else lexer.comments <- (location, after_code) :: lexer.comments

(* Blanks and comments. A [#] starts a comment that runs to the end of its
   line. Exactly two start a line of a doc comment, and a space or the end
   of the line follows them. Where something else does, as in [##text], the
   cursor stays on the [#], and [next_token] makes an error of the line. *)
let rec skip_trivia lexer =
  match peek lexer 0 with
  | Some (' ' | '\t' | '\r') ->
      advance lexer 1;
      skip_trivia lexer
  | Some '\n' ->
      newline lexer;
      skip_trivia lexer
  | Some '#' -> (
      match (peek lexer 1, peek lexer 2) with
      | Some '#', (None | Some (' ' | '\n' | '\r')) ->
          comment lexer ~doc:true;
          skip_trivia lexer
      | Some '#', Some c when c <> '#' -> ()
      | _ ->
          comment lexer ~doc:false;
          skip_trivia lexer)
  | _ -> ()

let text lexer { Location.start; stop } =
  String.sub lexer.source start (stop - start)

let take_comments lexer =
  let line ((location : Location.t), after_code) : comment =
    { text = text lexer location.span; location; after_code }
  in
  let comments = List.rev_map line lexer.comments in
  lexer.comments <- [];
  comments

let take_docs lexer =
  let docs = List.rev lexer.docs in
  lexer.docs <- [];
  docs

let mark lexer =
  {
    offset = lexer.position;
    start_line = lexer.line;
    start_column = lexer.column;
  }

(* Build the token that runs from [start] to the byte offset [stop]. Its
   location starts at the mark, but a comment can follow its last line. *)
let between lexer start stop kind_of =
  let lexeme = String.sub lexer.source start.offset (stop - start.offset) in
  let location =
    {
      Location.filename = lexer.filename;
      span = { start = start.offset; stop };
      position = { line = start.start_line; column = start.start_column };
    }
  in
  lexer.token_line <- lexer.line;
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

(* What stands where the exponent of a number would: the [e], in either
   case, the sign if there is one, the digits with any underscores between
   them, and whether a point with a digit follows those, as in [1.0e2.5]. *)
type exponent = {
  letter : char;
  sign : char option;
  power : string;
  has_point : bool;
}

let with_hint message = function
  | None -> message
  | Some hint -> message ^ "; " ^ hint

(* Read every base as unsigned: [0u] for decimal, the source prefix for
   the others. OCaml returns a negative [int64] when the top bit is set.
   Of those only 2^63 can be used, and only after a prefix minus. *)
let integer ~base lexeme value =
  match value with
  | Some n when n >= 0L -> Token.Int n
  | _ ->
      let largest, alternative =
        match base with
        | `Prefixed largest -> (largest, None)
        | `Decimal ->
            let mantissa = without_underscores lexeme ^ ".0" in
            let alternative =
              match Decimal.literal ~mantissa ~exponent:"" with
              | Ok _ ->
                  Some (Printf.sprintf "write `%s.0` for an exact Dec" lexeme)
              | Error _ -> None
            in
            (Int64.to_string Int64.max_int, alternative)
      in
      let message =
        Printf.sprintf "the integer `%s` is too large; the largest Int is %s"
          lexeme largest
      in
      if value = Some Int64.min_int then
        Token.MinIntMagnitude (message, alternative)
      else Token.Error (with_hint message alternative)

let largest_float = "1.7976931348623157e308f64"
let smallest_float = "5.0e-324f64"

let number lexer =
  let start = mark lexer in
  let is_digit_or_underscore c = is_digit c || c = '_' in
  advance_while lexer is_digit_or_underscore;
  (* A [.] only belongs to the number when a digit follows it, which leaves
     [1..5] and [1.max] to the parser. *)
  let has_point =
    match (peek lexer 0, peek lexer 1) with
    | Some '.', Some c when is_digit c ->
        advance lexer 1;
        advance_while lexer is_digit_or_underscore;
        true
    | _ -> false
  in
  let mantissa =
    String.sub lexer.source start.offset (lexer.position - start.offset)
  in
  (* An [e] starts an exponent unless a letter follows it, as in [1.0else].
     A sign after it belongs to the exponent whether or not a digit follows:
     [1.0e] alone is no number, so the sign was not meant as an operator. *)
  let exponent =
    match (peek lexer 0, peek lexer 1) with
    | Some ('e' | 'E'), Some c when is_letter c -> None
    | Some (('e' | 'E') as letter), next ->
        advance lexer 1;
        let sign =
          match next with
          | Some (('+' | '-') as sign) ->
              advance lexer 1;
              Some sign
          | _ -> None
        in
        let power_from = lexer.position in
        advance_while lexer is_digit_or_underscore;
        let power =
          String.sub lexer.source power_from (lexer.position - power_from)
        in
        let has_point =
          match (peek lexer 0, peek lexer 1) with
          | Some '.', Some c when power <> "" && is_digit c ->
              advance lexer 1;
              advance_while lexer is_digit_or_underscore;
              true
          | _ -> false
        in
        Some { letter; sign; power; has_point }
    | _ -> None
  in
  (* Letters glued to a number, as in [12abc] or [1.0e3x], make one malformed
     literal rather than a number followed by a name. A sign with no digit
     after it ends the literal, whatever comes next. *)
  let suffix =
    match (exponent, peek lexer 0) with
    | Some { sign = Some _; power = ""; _ }, _ -> ""
    | _, Some c when is_letter c ->
        let from = lexer.position in
        advance_while lexer is_ident_char;
        String.sub lexer.source from (lexer.position - from)
    | _ -> ""
  in
  finish lexer start (fun lexeme ->
      let invalid reason =
        Token.Error
          (Printf.sprintf "`%s` is not a valid number: %s" lexeme reason)
      in
      (* The [Float] that [digits] write, which have no underscores left. A
         literal writes a number that a [Float] holds: none that is beyond
         the largest one, and none but zero that would be read as zero. *)
      let float_of digits =
        let value = float_of_string digits in
        if value = Float.infinity then
          Token.Error
            (Printf.sprintf
               "the Float `%s` is too large; the largest Float is %s" lexeme
               largest_float)
        else if
          value = 0.0 && String.exists (fun c -> '1' <= c && c <= '9') mantissa
        then
          Token.Error
            (Printf.sprintf
               "the Float `%s` is too small to tell from zero; the smallest \
                Float above zero is %s"
               lexeme smallest_float)
        else Token.Float value
      in
      let fractional exponent =
        let mantissa = without_underscores mantissa in
        let as_float () =
          float_of
            (if exponent = "" then mantissa else mantissa ^ "e" ^ exponent)
        in
        if suffix = "f64" then as_float ()
        else
          match Decimal.literal ~mantissa ~exponent with
          | Ok n -> Token.Dec n
          | Error error -> (
              let alternative =
                match as_float () with
                | Token.Float _ -> Some "for an approximate Float, add `f64`"
                | _ -> None
              in
              match error with
              | Precision ->
                  invalid
                    (with_hint
                       "a Dec has at most 18 fractional places; round the \
                        input before writing it"
                       alternative)
              | Overflow | Min_magnitude ->
                  let message =
                    Printf.sprintf
                      "the decimal `%s` is too large; the largest Dec is %s"
                      lexeme
                      (Decimal.to_string Decimal.max_value)
                  in
                  if error = Min_magnitude then
                    Token.MinDecMagnitude (message, alternative)
                  else Token.Error (with_hint message alternative))
      in
      let well_formed =
        List.for_all well_formed_digits (String.split_on_char '.' mantissa)
      in
      if suffix <> "" && suffix <> "f64" then
        invalid "a number cannot be followed directly by letters"
      else
        match exponent with
        | None ->
            if not well_formed then
              invalid "underscores can only go between digits"
            else if has_point || suffix = "f64" then fractional ""
            else
              integer ~base:`Decimal lexeme
                (Int64.of_string_opt ("0u" ^ mantissa))
        | Some { letter; sign; power; has_point = point_in_power } ->
            let digits = without_underscores power in
            (* The number with everything put right that can be: its point,
               a lowercase [e], no [+], and no underscore after the [e]. *)
            let rewritten =
              Printf.sprintf "%s%se%s%s" mantissa
                (if has_point then "" else ".0")
                (if sign = Some '-' then "-" else "")
                digits
            in
            let write reason =
              invalid
                (Printf.sprintf "%s; write `%s%s`" reason rewritten suffix)
            in
            if digits = "" then
              invalid
                "an exponent has at least one digit after its `e`, as in \
                 `1.0e3`"
            else if point_in_power then invalid "an exponent is a whole number"
            else if not well_formed then
              invalid "underscores can only go between digits"
            else if not has_point then
              write
                "a number with an exponent needs a point, with a digit on each \
                 side of it"
            else if letter <> 'e' then
              write "the `e` of an exponent is lowercase"
            else if sign = Some '+' then
              write "an exponent takes a `-` or no sign"
            else if String.contains power '_' then
              write "an exponent takes no underscores"
            else fractional (if sign = Some '-' then "-" ^ power else power))

(* The letter after the [0], the digits it allows and how to describe the
   base in a message. [called] includes the article, as in [an octal digit]. *)
type base = {
  letter : char;
  digit : char -> bool;
  called : string;
  digit_names : string;
  example : string;
  largest : string;
}

let hexadecimal =
  {
    letter = 'x';
    digit = is_hex_digit;
    called = "a hexadecimal";
    digit_names = "`0` to `9` and `a` to `f`, in either case";
    example = "0x1F";
    largest = Printf.sprintf "0x%LX" Int64.max_int;
  }

let binary =
  {
    letter = 'b';
    digit = (fun c -> c = '0' || c = '1');
    called = "a binary";
    digit_names = "`0` and `1`";
    example = "0b101";
    largest = "0b" ^ String.make 63 '1';
  }

let octal =
  {
    letter = 'o';
    digit = (fun c -> '0' <= c && c <= '7');
    called = "an octal";
    digit_names = "`0` to `7`";
    example = "0o17";
    largest = Printf.sprintf "0o%Lo" Int64.max_int;
  }

(* An [Int] starting with [0b], [0o] or [0x], with the cursor on the [0].
   Read the whole word before checking its digits, so [0b102] and [0o78]
   are one malformed literal each. *)
let based_number lexer base =
  let start = mark lexer in
  let uppercase = peek lexer 1 <> Some base.letter in
  advance lexer 2;
  let digits_from = lexer.position in
  advance_while lexer is_ident_char;
  let digits =
    String.sub lexer.source digits_from (lexer.position - digits_from)
  in
  (* As after a number in decimal, a [.] belongs to the number only when a
     digit follows it. *)
  let has_point =
    match (peek lexer 0, peek lexer 1) with
    | Some '.', Some c when is_digit c ->
        advance lexer 1;
        advance_while lexer is_ident_char;
        true
    | _ -> false
  in
  finish lexer start (fun lexeme ->
      let invalid reason =
        Token.Error
          (Printf.sprintf "`%s` is not a valid number: %s" lexeme reason)
      in
      let bad_digit =
        Seq.find (fun c -> not (base.digit c || c = '_')) (String.to_seq digits)
      in
      let well_formed = well_formed_digits digits in
      let value =
        if has_point || Option.is_some bad_digit || not well_formed then None
        else Int64.of_string_opt lexeme
      in
      if uppercase then
        invalid
          (Printf.sprintf "%s number starts with `0%c`, in lowercase%s"
             base.called base.letter
             (match value with
             | Some n when n >= 0L ->
                 Printf.sprintf "; write `0%c%s`" base.letter digits
             | _ -> ""))
      else if has_point then
        invalid
          (Printf.sprintf
             "%s number has no point; write fractional numbers in decimal"
             base.called)
      else if digits = "" then
        invalid
          (Printf.sprintf
             "%s number has at least one digit after its `0%c`, as in `%s`"
             base.called base.letter base.example)
      else
        match bad_digit with
        | Some c ->
            invalid
              (Printf.sprintf "`%c` is not %s digit; those are %s" c base.called
                 base.digit_names)
        | None when not well_formed ->
            invalid "underscores can only go between digits"
        | None -> integer ~base:(`Prefixed base.largest) lexeme value)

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
                a value that may be missing has the type `Option<%s>`"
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

(* The first thing wrong inside a string literal: the text it is about, from
   [from] to the byte offset [upto], and what to say about it. *)
type flaw = { from : mark; upto : int; message : string }

let escapes = "`\\n`, `\\t`, `\\r`, `\\\"`, `\\\\` and `\\u{…}`"
let char_escapes = "`\\n`, `\\t`, `\\r`, `\\'`, `\\\\` and `\\u{…}`"

(* What to say about the escape [text], which is not one. [digits] is the
   hexadecimal digits that follow its first two characters, and [in_char] is
   whether the literal is a [Char] and not a string: each of the two escapes
   its own quote only. *)
let not_an_escape ?(in_char = false) text digits =
  let is_not what =
    Printf.sprintf "`%s` is not an escape in %s; %s" text
      (if in_char then "a Char" else "a string")
      what
  in
  match text.[1] with
  | '\'' when not in_char -> is_not "a `'` needs no `\\` in front of it"
  | '"' when in_char -> is_not "a `\"` needs no `\\` in front of it"
  | '(' when not in_char ->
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
  | _ -> is_not ("the escapes are " ^ if in_char then char_escapes else escapes)

(* The character that [\u{digits}] writes, or what to say about it. [written]
   is the escape as the source has it. *)
let character_of_number ~written digits =
  let number =
    if
      digits <> ""
      && String.length digits <= 6
      && String.for_all is_hex_digit digits
    then Some (int_of_string ("0x" ^ digits))
    else None
  in
  match number with
  | Some number when Uchar.is_valid number -> Ok (Uchar.of_int number)
  | Some number when number <= 0x10FFFF ->
      Error
        (Printf.sprintf
           "`%s` is not a character; the numbers from D800 to DFFF are set \
            aside for UTF-16 and never stand for a character of their own"
           written)
  | Some _ ->
      Error
        (Printf.sprintf
           "`%s` is not a character; the largest one is `\\u{10FFFF}`" written)
  | None when digits <> "" && String.for_all is_hex_digit digits ->
      (* Too long to be read as a number, zeros in front included. *)
      Error
        (Printf.sprintf
           "`%s` has more than six digits; the number of a character has six \
            at most, and the largest one is `\\u{10FFFF}`"
           written)
  | None ->
      Error
        (Printf.sprintf
           "`%s` is not a character; the number of one goes between the braces \
            in hexadecimal, as in `\\u{1F600}`"
           written)

(* What to say about [written], a [\u{] that no [}] closes. *)
let not_closed_number written =
  Printf.sprintf "`%s` is missing its closing `}`, as in `\\u{1F600}`" written

let triple_quotes lexer offset =
  peek lexer offset = Some '"'
  && peek lexer (offset + 1) = Some '"'
  && peek lexer (offset + 2) = Some '"'

(* Stop at the first unescaped triple quotes, just as the string scan does.
   Misplaced closing quotes set no indentation: looking past them could
   borrow the indentation of a later string and hide the real error. *)
let string_indentation lexer =
  let rec seek offset =
    match peek lexer offset with
    | None -> 0
    | Some '\n' ->
        let left =
          after_newline lexer (lexer.position + offset) - lexer.position
        in
        let first = past_blanks lexer left in
        if triple_quotes lexer first then first - left else seek first
    | Some '"' when triple_quotes lexer offset -> 0
    | Some '\\' when not (at_line_end ~offset:(offset + 1) lexer) ->
        seek (offset + 2)
    | _ -> seek (offset + 1)
  in
  seek 0

(* Either spelling of a string is one token. Read to the closing quotes even
   after a mistake, but point the error token at the first mistake alone. *)
let string lexer =
  let start = mark lexer in
  let multiline = triple_quotes lexer 0 in
  advance lexer (if multiline then 3 else 1);
  let text = Buffer.create 16 in
  let flaw = ref None in
  let wrong ?(upto = lexer.position) from message =
    if Option.is_none !flaw then flaw := Some { from; upto; message }
  in
  let indentation =
    if not multiline then 0
    else begin
      advance lexer (past_blanks lexer 0);
      if at_line_end lexer then string_indentation lexer
      else begin
        wrong ~upto:(start.offset + 3) start
          {|the opening `"""` ends its line; start the text on the next line|};
        0
      end
    end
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
        match character_of_number ~written:(written ()) digits with
        | Ok character -> Buffer.add_utf_8_uchar text character
        | Error message -> wrong from message)
    | _ -> wrong from (not_closed_number (written ()))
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
        if at_line_end lexer then
          wrong from
            {|a `\` cannot continue a string on the next line; write `\\` for a backslash|}
        else begin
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
    if at_line_end lexer then multiline && next_line ()
    else
      match (peek lexer 0, peek lexer 1) with
      | Some '"', _ when not multiline ->
          advance lexer 1;
          true
      | Some '"', _ when triple_quotes lexer 0 ->
          let from = mark lexer in
          advance lexer 3;
          wrong from
            {|the closing `"""` starts a line; move it below the text, or write `\"""` for three quotes|};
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
          Buffer.add_substring text lexer.source lexer.position length;
          advance_character lexer;
          if not (Uchar.utf_decode_is_valid decoded) then
            wrong from "this string holds a byte that is not UTF-8 text";
          closes ()
  and next_line () =
    if peek lexer 0 = Some '\r' then advance lexer 1;
    if peek lexer 0 <> Some '\n' then false
    else begin
      newline lexer;
      let blanks = past_blanks lexer 0 in
      if triple_quotes lexer blanks then begin
        advance lexer (blanks + 3);
        true
      end
      else begin
        (* Join the content lines, including empty ones. Neither delimiter
           contributes a line break. *)
        if lexer.line > start.start_line + 1 then Buffer.add_char text '\n';
        if at_line_end ~offset:blanks lexer then advance lexer blanks
        else if blanks >= indentation then advance lexer indentation
        else begin
          advance lexer blanks;
          wrong
            ~upto:(lexer.position + character_width lexer)
            (mark lexer)
            (Printf.sprintf
               "this line needs to start in column %d or further right; indent \
                it or move the closing `\"\"\"` to the left"
               (indentation + 1))
        end;
        closes ()
      end
    end
  in
  let closed = closes () in
  if (not closed) && not multiline then
    finish lexer start (fun _ ->
        Token.Error
          "this string is not closed; close it on this line and write line \
           breaks as `\\n`, or use `\"\"\"` for a multiline string")
  else
    match !flaw with
    | Some { from; upto; message } ->
        between lexer from upto (fun _ -> Token.Error message)
    | None when not closed ->
        between lexer start (start.offset + 3) (fun _ ->
            Token.Error
              {|this multiline string is not closed; start a line with `"""` to close it|})
    | None -> finish lexer start (fun _ -> Token.String (Buffer.contents text))

(* What stands between the quotes of a [Char] literal: a character as it is,
   an escape, or something that is neither, with what to say about it. *)
type quoted_item = Written of Uchar.t | Escaped of Uchar.t | Wrong of string

(* What is written in [inside], the text between two single quotes. *)
let quoted_items inside =
  let length = String.length inside in
  let width index =
    Uchar.utf_decode_length (String.get_utf_8_uchar inside index)
  in
  let rec from index found =
    if index >= length then List.rev found
    else if inside.[index] = '\\' && index + 1 < length then
      let escaped c = from (index + 2) (Escaped (Uchar.of_char c) :: found) in
      match inside.[index + 1] with
      | 'n' -> escaped '\n'
      | 't' -> escaped '\t'
      | 'r' -> escaped '\r'
      | '\'' -> escaped '\''
      | '\\' -> escaped '\\'
      | 'u' when index + 2 < length && inside.[index + 2] = '{' -> (
          match String.index_from_opt inside (index + 3) '}' with
          | Some close ->
              let written = String.sub inside index (close + 1 - index) in
              let digits = String.sub inside (index + 3) (close - index - 3) in
              from (close + 1)
                ((match character_of_number ~written digits with
                 | Ok character -> Escaped character
                 | Error message -> Wrong message)
                :: found)
          | None ->
              List.rev
                (Wrong
                   (not_closed_number
                      (String.sub inside index (length - index)))
                :: found))
      | letter ->
          let digits_from = index + 1 + width (index + 1) in
          let rec past_digits stop =
            if stop < length && is_hex_digit inside.[stop] then
              past_digits (stop + 1)
            else stop
          in
          let stop =
            match letter with
            | 'x' | 'u' | 'U' -> past_digits digits_from
            | _ -> digits_from
          in
          from stop
            (Wrong
               (not_an_escape ~in_char:true
                  (String.sub inside index (stop - index))
                  (String.sub inside digits_from (stop - digits_from)))
            :: found)
    else
      let decoded = String.get_utf_8_uchar inside index in
      let code = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
      from
        (index + Uchar.utf_decode_length decoded)
        ((if not (Uchar.utf_decode_is_valid decoded) then
            Wrong "this Char holds a byte that is not UTF-8 text"
          else if code = 0x09 then Wrong "a tab in a Char is written `'\\t'`"
          else if code < 0x20 || code = 0x7F then
            Wrong
              (Printf.sprintf
                 "the control character U+%04X in a Char is written `'\\u{%X}'`"
                 code code)
          else Written (Uchar.utf_decode_uchar decoded))
        :: found)
  in
  from 0 []

(* Whether [character] shows as part of the character before it, or joins
   that one and the next: an accent that combines, a variation selector, the
   joiner of an emoji, the tone of a skin, or one of the two letters of a
   flag. With one of these, several characters look like one. *)
let joins_its_neighbour character =
  let code = Uchar.to_int character in
  (0x0300 <= code && code <= 0x036F)
  || (0x1AB0 <= code && code <= 0x1AFF)
  || (0x1DC0 <= code && code <= 0x1DFF)
  || (0x20D0 <= code && code <= 0x20FF)
  || code = 0x200D
  || (0xFE00 <= code && code <= 0xFE0F)
  || (0xFE20 <= code && code <= 0xFE2F)
  || (0x1F1E6 <= code && code <= 0x1F1FF)
  || (0x1F3FB <= code && code <= 0x1F3FF)

(* "`a`, `b` and `c`". *)
let rec listed items =
  match items with
  | [] -> ""
  | [ only ] -> only
  | [ first; last ] -> first ^ " and " ^ last
  | first :: rest -> first ^ ", " ^ listed rest

(* Text between single quotes or backticks. One character between single
   quotes, or one escape, is a [Char]. Anything else is how other languages
   write a string, a type variable or a template. With no closing quote on
   the line, the opening one is all there is to report. *)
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
  let items =
    if closed && quote = '\'' then
      quoted_items
        (String.sub lexer.source (start.offset + 1)
           (lexer.position - start.offset - 2))
    else []
  in
  (* ['a -> 'b], as OCaml writes type variables: a name follows the opening
     quote, and what looked like the closing quote has a name after it too.
     More than one character is between the two, so this is never a [Char]. *)
  let starts_a_name offset =
    offset < String.length lexer.source
    &&
    let c = lexer.source.[offset] in
    ('a' <= c && c <= 'z') || c = '_'
  in
  (* The byte that is [offset] after the opening quote. *)
  let written offset =
    let index = start.offset + offset in
    if index < String.length lexer.source then Some lexer.source.[index]
    else None
  in
  match items with
  | [ (Written character | Escaped character) ] ->
      finish lexer start (fun _ -> Token.Char character)
  | [ Wrong message ] -> finish lexer start (fun _ -> Token.Error message)
  | [] when closed && quote = '\'' ->
      (* Three quotes close before the one that was meant. *)
      let is_a_quote = peek lexer 0 = Some '\'' in
      if is_a_quote then advance lexer 1;
      finish lexer start (fun _ ->
          Token.Error
            (if is_a_quote then
               "`'''` is not a Char; a `'` between the quotes takes a `\\` in \
                front of it, as in `'\\''`"
             else
               "`''` holds no character, and a Char is exactly one; the empty \
                String is `\"\"`"))
  | _
    when closed && quote = '\''
         && starts_a_name (start.offset + 1)
         && starts_a_name lexer.position ->
      lexer.position <- start.offset + 1;
      lexer.column <- start.start_column + 1;
      advance_while lexer (fun c -> is_letter c || is_digit c || c = '_');
      finish lexer start (fun lexeme ->
          Token.Error
            (Printf.sprintf
               "`%s` is not a type variable in Midnite; write `%s`, without \
                the quote"
               lexeme
               (String.sub lexeme 1 (String.length lexeme - 1))))
  | _ when closed ->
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
                  if inside.[index + 1] <> quote then
                    Buffer.add_char buffer '\\';
                  Buffer.add_char buffer inside.[index + 1];
                  copy (index + 2)
              | c ->
                  Buffer.add_char buffer c;
                  copy (index + 1)
          in
          copy 0;
          let rewritten = Printf.sprintf "\"%s\"" (Buffer.contents buffer) in
          (* The characters, if each is written as it is and one of them
             makes several look like one. *)
          let looking_like_one =
            let characters =
              List.filter_map
                (fun item ->
                  match item with
                  | Written character -> Some character
                  | Escaped _ | Wrong _ -> None)
                items
            in
            if
              List.compare_lengths characters items = 0
              && List.exists joins_its_neighbour characters
            then Some characters
            else None
          in
          Token.Error
            (if quote = '`' then
               Printf.sprintf
                 "a string takes double quotes, not backticks; write `%s`"
                 rewritten
             else
               match looking_like_one with
               | Some characters ->
                   let shown character =
                     let code = Uchar.to_int character in
                     if code <= 0x20 || joins_its_neighbour character then
                       Printf.sprintf "`\\u{%X}`" code
                     else begin
                       let buffer = Buffer.create 6 in
                       Buffer.add_utf_8_uchar buffer character;
                       Printf.sprintf "`%s`" (Buffer.contents buffer)
                     end
                   in
                   Printf.sprintf
                     "`%s` holds %d characters, %s, and a Char is exactly one; \
                      together they are the String `%s`"
                     lexeme (List.length characters)
                     (listed (List.map shown characters))
                     rewritten
               | None ->
                   Printf.sprintf
                     "`%s` is not a string in Midnite; write `%s`, with double \
                      quotes"
                     lexeme rewritten))
  | _ when quote = '\'' && written 1 = Some '\\' && written 2 = Some '\'' ->
      (* ['\'], where the backslash was meant as the character: it escapes
         the quote, and nothing closes the literal. *)
      lexer.position <- start.offset + 3;
      lexer.column <- start.start_column + 3;
      finish lexer start (fun _ ->
          Token.Error
            "`'\\'` is not closed: its `\\'` writes a `'`; a `\\` between the \
             quotes takes another in front of it, as in `'\\\\'`")
  | _ ->
      lexer.position <- start.offset + 1;
      lexer.column <- start.start_column + 1;
      finish lexer start (fun lexeme ->
          Token.Error
            (if quote = '`' then
               Printf.sprintf "unexpected character `%s`" lexeme
             else
               "`'` means nothing on its own in Midnite; a string takes double \
                quotes, and a type variable is a plain lowercase name such as \
                `a`"))

(* [?a], as Elixir and Ruby write a character: a [?] with one character
   right after it, or one escape, and nothing after that which would go on a
   name. How many bytes the character takes, the backslash of an escape
   included, if that is what stands at the cursor. With a [:] further on it
   is the choice between two values that C writes, [x ?a : b]. *)
let character_after_question lexer =
  let from = if peek lexer 1 = Some '\\' then 2 else 1 in
  match peek lexer from with
  | None | Some (' ' | '\t' | '\n' | '\r' | '?') -> None
  | Some _ -> (
      let length =
        from - 1
        + Uchar.utf_decode_length
            (String.get_utf_8_uchar lexer.source (lexer.position + from))
      in
      match peek lexer (1 + length) with
      | Some c when is_ident_char c -> None
      | _ ->
          if peek lexer (past_blanks lexer (1 + length)) = Some ':' then None
          else Some length)

let next_token lexer =
  skip_trivia lexer;
  match (peek lexer 0, peek lexer 1) with
  | None, _ -> finish lexer (mark lexer) (fun _ -> Token.EOF)
  | Some '#', _ ->
      (* [##text]: the one [#] that [skip_trivia] stops at. *)
      let start = mark lexer in
      advance_while lexer (fun c -> c <> '\n' && c <> '\r');
      finish lexer start (fun _ ->
          Token.Error
            "a space follows the `##` of a doc comment; write `## …`, or `#` \
             alone for a comment that is not one")
  | Some '0', Some ('x' | 'X') -> based_number lexer hexadecimal
  | Some '0', Some ('b' | 'B') -> based_number lexer binary
  | Some '0', Some ('o' | 'O') -> based_number lexer octal
  | Some c, _ when is_digit c -> number lexer
  | Some c, _ when is_letter c || c = '_' -> identifier lexer
  | Some '"', _ -> string lexer
  | Some (('\'' | '`') as quote), _ -> quoted lexer quote
  | Some '^', Some '.' ->
      misspelled lexer 2
        "write `^` for an Int exponent or `Float.power(…)` for a Float exponent"
  | Some (('+' | '-' | '*' | '/') as op), Some '.' ->
      misspelled lexer 2
        (Printf.sprintf "write `%c` and mark Float literals with `f64`" op)
  | Some '+', Some '+' -> fixed lexer 2 Token.PlusPlus
  | Some '+', _ -> fixed lexer 1 Token.Plus
  | Some '-', Some '>' -> fixed lexer 2 Token.Arrow
  | Some '-', _ -> fixed lexer 1 Token.Minus
  | Some '*', Some '*' -> misspelled lexer 2 "write `^` for powers"
  | Some '*', _ -> fixed lexer 1 Token.Times
  | Some '/', Some '=' -> fixed lexer 2 Token.NotEqual
  | Some '/', Some '/' ->
      misspelled lexer 2 "write `div` to divide Ints, or `#` to start a comment"
  | Some '/', _ -> fixed lexer 1 Token.Slash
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
  | Some '?', _ when Option.is_some (character_after_question lexer) ->
      let start = mark lexer in
      advance lexer 1;
      if peek lexer 0 = Some '\\' then advance lexer 1;
      advance_character lexer;
      finish lexer start (fun lexeme ->
          let character = String.sub lexeme 1 (String.length lexeme - 1) in
          Token.Error
            (Printf.sprintf
               "`%s` is not a character in Midnite; write `'%s'`, between \
                single quotes"
               lexeme
               (if character = "'" then "\\'" else character)))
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
