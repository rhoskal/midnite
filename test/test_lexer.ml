open Alcotest
open Frontend

let string_of_kind = Token.kind_name

let test_empty_input () =
  let lexer = Lexer.create "" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "EOF" (string_of_kind tok.kind);
  check string "lexeme" "" tok.lexeme;
  check int "line" 1 tok.location.position.line;
  check int "column" 1 tok.location.position.column

let test_only_whitespace () =
  let lexer = Lexer.create "   \t  \n  \r\n   " "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "EOF" (string_of_kind tok.kind);
  check string "lexeme" "" tok.lexeme;
  check int "line" 3 tok.location.position.line;
  check int "column" 4 tok.location.position.column

let test_tabs_around_number () =
  let lexer = Lexer.create "\t42\t" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "42" tok.lexeme;
  check int "line" 1 tok.location.position.line;
  check int "column" 2 tok.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_whitespace_around_numbers () =
  let lexer = Lexer.create "  \t 42 \n  123  \r\n   " "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 5 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok2.kind);
  check string "lexeme" "123" tok2.lexeme;
  check int "line" 2 tok2.location.position.line;
  check int "column" 3 tok2.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_single_integer () =
  let lexer = Lexer.create "42" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind tok2.kind)

let test_multiple_integers () =
  let lexer = Lexer.create "10 20 30" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok1.kind);
  check string "lexeme" "10" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok2.kind);
  check string "lexeme" "20" tok2.lexeme;
  check int "line" 1 tok2.location.position.line;
  check int "column" 4 tok2.location.position.column;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok3.kind);
  check string "lexeme" "30" tok3.lexeme;
  check int "line" 1 tok3.location.position.line;
  check int "column" 7 tok3.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_unrecognized () =
  let lexer = Lexer.create "42 @ 99" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok2.kind);
  check string "lexeme" "@" tok2.lexeme;
  check int "line" 1 tok2.location.position.line;
  check int "column" 4 tok2.location.position.column;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok3.kind);
  check string "lexeme" "99" tok3.lexeme;
  check int "line" 1 tok3.location.position.line;
  check int "column" 6 tok3.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_binary_operators () =
  let lexer = Lexer.create "+ - * ^" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind tok1.kind);
  check string "lexeme" "+" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Minus" (string_of_kind tok2.kind);
  check string "lexeme" "-" tok2.lexeme;
  check int "line" 1 tok2.location.position.line;
  check int "column" 3 tok2.location.position.column;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind tok3.kind);
  check string "lexeme" "*" tok3.lexeme;
  check int "line" 1 tok3.location.position.line;
  check int "column" 5 tok3.location.position.column;

  let tok4 = Lexer.next_token lexer in
  check string "kind" "Power" (string_of_kind tok4.kind);
  check string "lexeme" "^" tok4.lexeme;
  check int "line" 1 tok4.location.position.line;
  check int "column" 7 tok4.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_operators_with_numbers () =
  let lexer = Lexer.create "42 + 17 * 3 div 9 - 5" "test.mn" in

  (* 42 *)
  let t1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t1.kind);
  check string "lexeme" "42" t1.lexeme;

  (* + *)
  let t2 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind t2.kind);
  check string "lexeme" "+" t2.lexeme;

  (* 17 *)
  let t3 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t3.kind);
  check string "lexeme" "17" t3.lexeme;

  (* * *)
  let t4 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind t4.kind);
  check string "lexeme" "*" t4.lexeme;

  (* 3 *)
  let t5 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t5.kind);
  check string "lexeme" "3" t5.lexeme;

  (* div *)
  let t6 = Lexer.next_token lexer in
  check string "kind" "Div" (string_of_kind t6.kind);
  check string "lexeme" "div" t6.lexeme;

  (* 9 *)
  let t7 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t7.kind);
  check string "lexeme" "9" t7.lexeme;

  (* - *)
  let t8 = Lexer.next_token lexer in
  check string "kind" "Minus" (string_of_kind t8.kind);
  check string "lexeme" "-" t8.lexeme;

  (* 5 *)
  let t9 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t9.kind);
  check string "lexeme" "5" t9.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_parentheses () =
  let lexer = Lexer.create "( )" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "LParen" (string_of_kind tok1.kind);
  check string "lexeme" "(" tok1.lexeme;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "RParen" (string_of_kind tok2.kind);
  check string "lexeme" ")" tok2.lexeme;
  check int "column" 3 tok2.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_parentheses_with_numbers () =
  let lexer = Lexer.create "(42)" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "LParen" (string_of_kind tok1.kind);
  check string "lexeme" "(" tok1.lexeme;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok2.kind);
  check string "lexeme" "42" tok2.lexeme;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "RParen" (string_of_kind tok3.kind);
  check string "lexeme" ")" tok3.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_parentheses_with_operators () =
  let lexer = Lexer.create "(1 + 2) * 3" "test.mn" in

  (* ( *)
  let tok1 = Lexer.next_token lexer in
  check string "kind" "LParen" (string_of_kind tok1.kind);
  check string "lexeme" "(" tok1.lexeme;

  (* 1 *)
  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok2.kind);
  check string "lexeme" "1" tok2.lexeme;

  (* + *)
  let tok3 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind tok3.kind);
  check string "lexeme" "+" tok3.lexeme;

  (* 2 *)
  let tok4 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok4.kind);
  check string "lexeme" "2" tok4.lexeme;

  (* ) *)
  let tok5 = Lexer.next_token lexer in
  check string "kind" "RParen" (string_of_kind tok5.kind);
  check string "lexeme" ")" tok5.lexeme;

  (* * *)
  let tok6 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind tok6.kind);
  check string "lexeme" "*" tok6.lexeme;

  (* 3 *)
  let tok7 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok7.kind);
  check string "lexeme" "3" tok7.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_integer_with_underscores () =
  let lexer = Lexer.create "1_000" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "1_000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_multiple_underscore_groups () =
  let lexer = Lexer.create "10_20_30" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "10_20_30" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_trailing_underscore_invalid () =
  let lexer = Lexer.create "1000_" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok.kind);
  check string "lexeme" "1000_" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_consecutive_underscores_invalid () =
  let lexer = Lexer.create "1__000" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok.kind);
  check string "lexeme" "1__000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_leading_underscore_is_a_name () =
  let lexer = Lexer.create "_1000" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "LowerIdent" (string_of_kind tok.kind);
  check string "lexeme" "_1000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_underscores_with_operators () =
  let lexer = Lexer.create "1_000 + 2_000 * 3" "test.mn" in

  let t1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t1.kind);
  check string "lexeme" "1_000" t1.lexeme;

  let t2 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind t2.kind);

  let t3 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t3.kind);
  check string "lexeme" "2_000" t3.lexeme;

  let t4 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind t4.kind);

  let t5 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind t5.kind);
  check string "lexeme" "3" t5.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

(* Lex [source] to the end and return every token before EOF. *)
let tokens source =
  let lexer = Lexer.create source "test.mn" in
  let rec loop collected =
    let tok = Lexer.next_token lexer in
    match tok.kind with
    | Token.EOF -> List.rev collected
    | _ -> loop (tok :: collected)
  in
  loop []

let kinds source =
  List.map (fun (tok : Token.token) -> string_of_kind tok.kind) (tokens source)

let lexemes source =
  List.map (fun (tok : Token.token) -> tok.lexeme) (tokens source)

(* The message of the only token in [source], which must be an error. *)
let error_message source =
  match tokens source with
  | [ { kind = Token.Error message; _ } ] -> message
  | _ -> fail ("expected a single error token for: " ^ source)

let test_names () =
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "UpperIdent"; "UpperIdent" ]
    (kinds "total _unused sum_of_2 Int True");
  check (list string) "lexemes"
    [ "total"; "_unused"; "sum_of_2"; "Int"; "True" ]
    (lexemes "total _unused sum_of_2 Int True")

let test_keywords () =
  check (list string) "kinds"
    [
      "Fun";
      "Fn";
      "Let";
      "In";
      "If";
      "Then";
      "Else";
      "And";
      "Or";
      "Not";
      "Xor";
      "Div";
      "Mod";
      "Type";
      "Match";
      "With";
      "End";
      "Where";
    ]
    (kinds
       "fun fn let in if then else and or not xor div mod type match with end \
        where")

let test_keyword_prefixes_are_names () =
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "UpperIdent" ]
    (kinds "iffy lettuce funny modulo If");
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent" ]
    (kinds "divide diverge");
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "UpperIdent" ]
    (kinds "types matches without ending End");
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "UpperIdent" ]
    (kinds "whereas somewhere Where")

(* Keywords of a match in other languages are ordinary names here. The parser
   is what recognises them where they are used as keywords. *)
let test_foreign_keywords_are_names () =
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent" ]
    (kinds "case of switch data enum")

let test_underscore_is_a_name () =
  (* The parser gives a lone [_] its meaning. *)
  check (list string) "kinds" [ "LowerIdent" ] (kinds "_");
  check (list string) "lexemes" [ "_"; "_x" ] (lexemes "_ _x")

let test_bar () =
  check (list string) "kinds"
    [ "UpperIdent"; "Bar"; "UpperIdent" ]
    (kinds "Some | None");
  check (list string) "lexemes" [ "|"; "x"; "->"; "x" ] (lexemes "|x->x")

let test_copy () =
  let lexer = Lexer.create "one two three" "test.mn" in
  ignore (Lexer.next_token lexer);
  let ahead = Lexer.copy lexer in
  check string "the copy reads on from the same place" "two"
    (Lexer.next_token ahead).lexeme;
  check string "and further" "three" (Lexer.next_token ahead).lexeme;
  check string "without moving the original" "two"
    (Lexer.next_token lexer).lexeme

let test_float_operators () =
  check (list string) "kinds"
    [ "PlusDot"; "MinusDot"; "TimesDot"; "DivDot"; "PowerDot" ]
    (kinds "+. -. *. /. ^.")

let test_comparison_operators () =
  check (list string) "kinds"
    [ "EqualEqual"; "NotEqual"; "Less"; "LessEqual"; "Greater"; "GreaterEqual" ]
    (kinds "== /= < <= > >=")

let test_punctuation () =
  check (list string) "kinds"
    [ "Comma"; "Colon"; "Equals"; "Arrow" ]
    (kinds ", : = ->")

let test_arrow () =
  (* [->] is one token, with or without spaces around it. *)
  check (list string) "lexemes"
    [ "fn"; "("; "x"; ")"; "->"; "-"; "x" ]
    (lexemes "fn(x)->-x");
  (* The operators that share its characters are unaffected. *)
  check (list string) "kinds"
    [ "Minus"; "Greater"; "MinusDot"; "GreaterEqual"; "Arrow" ]
    (kinds "- > -. >= ->");
  check (list string) "lexemes"
    [ "a"; ">"; "-"; "b"; "<"; "-"; "c" ]
    (lexemes "a>-b<-c")

let test_operators_without_spaces () =
  check (list string) "lexemes"
    [ "a"; "<="; "b"; "/="; "c"; "=="; "d"; "="; "e" ]
    (lexemes "a<=b/=c==d=e");
  check (list string) "lexemes"
    [ "x"; "*."; "y"; "^."; "z"; "^"; "w"; "/."; "v" ]
    (lexemes "x*.y^.z^w/.v")

let test_float_literals () =
  check (list string) "kinds" [ "Float"; "Float" ] (kinds "3.14 1_000.5");
  match tokens "3.14 1_000.5" with
  | [ { kind = Token.Float a; _ }; { kind = Token.Float b; _ } ] ->
      check (float 0.0) "first" 3.14 a;
      check (float 0.0) "second" 1000.5 b
  | _ -> fail "expected two floats"

let test_dot_needs_a_digit_after_it () =
  (* [1.] is not a float, so the dot stays free for other syntax later. *)
  check (list string) "kinds" [ "Int"; "Error"; "LowerIdent" ] (kinds "1.x");
  check (list string) "lexemes" [ "1"; "."; "x" ] (lexemes "1.x")

let test_number_followed_by_letters () =
  check string "letters"
    "`12abc` is not a valid number: a number cannot be followed directly by \
     letters"
    (error_message "12abc");
  check (list string) "exponents are one bad literal" [ "Error" ] (kinds "1e5")

let test_underscores_in_fraction () =
  check string "trailing"
    "`1.5_` is not a valid number: underscores can only go between digits"
    (error_message "1.5_")

let test_integer_too_large () =
  check (list string) "largest Int is fine" [ "Int" ]
    (kinds "9223372036854775807");
  check string "one more is not"
    "the integer `9223372036854775808` is too large; the largest Int is \
     9223372036854775807"
    (error_message "9223372036854775808")

let test_comments () =
  let toks =
    tokens "1 # the rest is ignored: + - (\n# a whole line\n  2 # end"
  in
  check (list string) "lexemes" [ "1"; "2" ]
    (List.map (fun (tok : Token.token) -> tok.lexeme) toks);
  match toks with
  | [ _; two ] ->
      check int "line" 3 two.location.position.line;
      check int "column" 3 two.location.position.column
  | _ -> fail "expected two tokens"

let test_misspelled_operators () =
  check string "not equal"
    "`!=` is not an operator in Midnite; write `/=` instead"
    (error_message "!=");
  check string "and" "`&&` is not an operator in Midnite; write `and` instead"
    (error_message "&&");
  check string "or" "`||` is not an operator in Midnite; write `or` instead"
    (error_message "||");
  check string "remainder"
    "`%` is not an operator in Midnite; write `mod` instead" (error_message "%")

let test_function_spellings () =
  check string "fat arrow" "`=>` is not an arrow in Midnite; write `->` instead"
    (error_message "=>");
  check string "backslash"
    "`\\` is not the start of a function in Midnite; write `fn (x) -> …` \
     instead"
    (error_message "\\");
  (* The operators that start the same way are unaffected. *)
  check (list string) "kinds"
    [ "EqualEqual"; "Equals"; "GreaterEqual" ]
    (kinds "== = >=")

let test_division_and_power_spellings () =
  (* A plain [/] would have to pick between Int and Float division, so it is
     not an operator at all. *)
  check string "slash"
    "`/` is not an operator in Midnite; write `div` to divide Ints or `/.` to \
     divide Floats"
    (error_message "/");
  check string "double slash"
    "`//` is not an operator in Midnite; write `div` to divide Ints, or `#` to \
     start a comment"
    (error_message "//");
  check string "double star"
    "`**` is not an operator in Midnite; write `^` for Int powers or `^.` for \
     Float powers"
    (error_message "**");
  (* The operators that start the same way are unaffected. *)
  check (list string) "kinds"
    [ "NotEqual"; "DivDot"; "Times"; "TimesDot" ]
    (kinds "/= /. * *.")

let test_non_ascii_character () =
  (* A multi-byte character is one error, not one per byte. *)
  check (list string) "kinds" [ "Int"; "Error"; "Int" ] (kinds "1 \xce\xbb 2");
  check (list string) "lexemes" [ "1"; "\xce\xbb"; "2" ]
    (lexemes "1 \xce\xbb 2")

let test_spans () =
  match tokens "ab  <= 12" with
  | [ name; op; number ] ->
      check (pair int int) "name" (0, 2)
        (name.location.span.start, name.location.span.stop);
      check (pair int int) "operator" (4, 6)
        (op.location.span.start, op.location.span.stop);
      check (pair int int) "number" (7, 9)
        (number.location.span.start, number.location.span.stop)
  | _ -> fail "expected three tokens"

let () =
  run "Lexer tests"
    [
      ( "whitespace",
        [
          test_case "empty input returns only EOF" `Quick test_empty_input;
          test_case "only whitespace returns only EOF" `Quick
            test_only_whitespace;
          test_case "tabs around number" `Quick test_tabs_around_number;
          test_case "whitespace is skipped correctly around numbers" `Quick
            test_whitespace_around_numbers;
        ] );
      ( "literals",
        [
          test_case "single integer" `Quick test_single_integer;
          test_case "multiple integers separated by spaces" `Quick
            test_multiple_integers;
        ] );
      ( "binary operators",
        [
          test_case "basic operators + - * ^" `Quick test_binary_operators;
          test_case "operators mixed with numbers" `Quick
            test_operators_with_numbers;
        ] );
      ( "parentheses",
        [
          test_case "basic parentheses" `Quick test_parentheses;
          test_case "parentheses around number" `Quick
            test_parentheses_with_numbers;
          test_case "parentheses with operators" `Quick
            test_parentheses_with_operators;
        ] );
      ( "error handling",
        [
          test_case "unrecognized characters produce Unrecognized tokens" `Quick
            test_unrecognized;
        ] );
      ( "integer underscores",
        [
          test_case "single underscore integer" `Quick
            test_integer_with_underscores;
          test_case "multiple underscore groups" `Quick
            test_multiple_underscore_groups;
          test_case "trailing underscore invalid" `Quick
            test_trailing_underscore_invalid;
          test_case "consecutive underscores invalid" `Quick
            test_consecutive_underscores_invalid;
          test_case "leading underscore makes a name" `Quick
            test_leading_underscore_is_a_name;
          test_case "underscores with operators" `Quick
            test_underscores_with_operators;
        ] );
      ( "names and keywords",
        [
          test_case "names" `Quick test_names;
          test_case "keywords" `Quick test_keywords;
          test_case "keyword prefixes are names" `Quick
            test_keyword_prefixes_are_names;
          test_case "keywords of other languages are names" `Quick
            test_foreign_keywords_are_names;
          test_case "an underscore on its own" `Quick test_underscore_is_a_name;
          test_case "a copy reads ahead" `Quick test_copy;
        ] );
      ( "operators",
        [
          test_case "float operators" `Quick test_float_operators;
          test_case "comparison operators" `Quick test_comparison_operators;
          test_case "punctuation" `Quick test_punctuation;
          test_case "bar" `Quick test_bar;
          test_case "arrow" `Quick test_arrow;
          test_case "operators without spaces" `Quick
            test_operators_without_spaces;
          test_case "operators from other languages" `Quick
            test_misspelled_operators;
          test_case "plain / and ** are not operators" `Quick
            test_division_and_power_spellings;
          test_case "function syntax from other languages" `Quick
            test_function_spellings;
        ] );
      ( "numbers",
        [
          test_case "float literals" `Quick test_float_literals;
          test_case "a dot needs a digit after it" `Quick
            test_dot_needs_a_digit_after_it;
          test_case "number followed by letters" `Quick
            test_number_followed_by_letters;
          test_case "underscores in the fraction" `Quick
            test_underscores_in_fraction;
          test_case "integer too large" `Quick test_integer_too_large;
        ] );
      ( "comments and locations",
        [
          test_case "comments" `Quick test_comments;
          test_case "non-ASCII character" `Quick test_non_ascii_character;
          test_case "byte spans" `Quick test_spans;
        ] );
    ]
