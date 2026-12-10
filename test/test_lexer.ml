open Alcotest
open Frontend

let string_of_kind kind =
  match kind with
  | Token.Int64 _ -> "Int64"
  | Token.Plus -> "Plus"
  | Token.Minus -> "Minus"
  | Token.Times -> "Times"
  | Token.Div -> "Div"
  | Token.LParen -> "LParen"
  | Token.RParen -> "RParen"
  | Token.EOF -> "EOF"
  | Token.Error _ -> "Error"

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
  check string "kind" "Int64" (string_of_kind tok.kind);
  check string "lexeme" "42" tok.lexeme;
  check int "line" 1 tok.location.position.line;
  check int "column" 2 tok.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_whitespace_around_numbers () =
  let lexer = Lexer.create "  \t 42 \n  123  \r\n   " "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 5 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok2.kind);
  check string "lexeme" "123" tok2.lexeme;
  check int "line" 2 tok2.location.position.line;
  check int "column" 3 tok2.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_single_integer () =
  let lexer = Lexer.create "42" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind tok2.kind)

let test_multiple_integers () =
  let lexer = Lexer.create "10 20 30" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok1.kind);
  check string "lexeme" "10" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok2.kind);
  check string "lexeme" "20" tok2.lexeme;
  check int "line" 1 tok2.location.position.line;
  check int "column" 4 tok2.location.position.column;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok3.kind);
  check string "lexeme" "30" tok3.lexeme;
  check int "line" 1 tok3.location.position.line;
  check int "column" 7 tok3.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_unrecognized () =
  let lexer = Lexer.create "42 @ 99" "test.mn" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok2.kind);
  check string "lexeme" "@" tok2.lexeme;
  check int "line" 1 tok2.location.position.line;
  check int "column" 4 tok2.location.position.column;

  let tok3 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok3.kind);
  check string "lexeme" "99" tok3.lexeme;
  check int "line" 1 tok3.location.position.line;
  check int "column" 6 tok3.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_binary_operators () =
  let lexer = Lexer.create "+ - * /" "test.mn" in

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
  check string "kind" "Div" (string_of_kind tok4.kind);
  check string "lexeme" "/" tok4.lexeme;
  check int "line" 1 tok4.location.position.line;
  check int "column" 7 tok4.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_operators_with_numbers () =
  let lexer = Lexer.create "42 + 17 * 3 / 9 - 5" "test.mn" in

  (* 42 *)
  let t1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t1.kind);
  check string "lexeme" "42" t1.lexeme;

  (* + *)
  let t2 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind t2.kind);
  check string "lexeme" "+" t2.lexeme;

  (* 17 *)
  let t3 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t3.kind);
  check string "lexeme" "17" t3.lexeme;

  (* * *)
  let t4 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind t4.kind);
  check string "lexeme" "*" t4.lexeme;

  (* 3 *)
  let t5 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t5.kind);
  check string "lexeme" "3" t5.lexeme;

  (* / *)
  let t6 = Lexer.next_token lexer in
  check string "kind" "Div" (string_of_kind t6.kind);
  check string "lexeme" "/" t6.lexeme;

  (* 9 *)
  let t7 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t7.kind);
  check string "lexeme" "9" t7.lexeme;

  (* - *)
  let t8 = Lexer.next_token lexer in
  check string "kind" "Minus" (string_of_kind t8.kind);
  check string "lexeme" "-" t8.lexeme;

  (* 5 *)
  let t9 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t9.kind);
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
  check string "kind" "Int64" (string_of_kind tok2.kind);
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
  check string "kind" "Int64" (string_of_kind tok2.kind);
  check string "lexeme" "1" tok2.lexeme;

  (* + *)
  let tok3 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind tok3.kind);
  check string "lexeme" "+" tok3.lexeme;

  (* 2 *)
  let tok4 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok4.kind);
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
  check string "kind" "Int64" (string_of_kind tok7.kind);
  check string "lexeme" "3" tok7.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_integer_with_underscores () =
  let lexer = Lexer.create "1_000" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok.kind);
  check string "lexeme" "1_000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_multiple_underscore_groups () =
  let lexer = Lexer.create "10_20_30" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind tok.kind);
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

let test_leading_underscore_invalid () =
  let lexer = Lexer.create "_1000" "test.mn" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok.kind);
  check string "lexeme" "_1000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_underscores_with_operators () =
  let lexer = Lexer.create "1_000 + 2_000 * 3" "test.mn" in

  let t1 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t1.kind);
  check string "lexeme" "1_000" t1.lexeme;

  let t2 = Lexer.next_token lexer in
  check string "kind" "Plus" (string_of_kind t2.kind);

  let t3 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t3.kind);
  check string "lexeme" "2_000" t3.lexeme;

  let t4 = Lexer.next_token lexer in
  check string "kind" "Times" (string_of_kind t4.kind);

  let t5 = Lexer.next_token lexer in
  check string "kind" "Int64" (string_of_kind t5.kind);
  check string "lexeme" "3" t5.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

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
          test_case "basic operators + - * /" `Quick test_binary_operators;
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
          test_case "leading underscore invalid" `Quick
            test_leading_underscore_invalid;
          test_case "underscores with operators" `Quick
            test_underscores_with_operators;
        ] );
    ]
