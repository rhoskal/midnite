open Alcotest
open Frontend

let string_of_kind = Token.kind_name

let test_empty_input () =
  let lexer = Lexer.create "" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "EOF" (string_of_kind tok.kind);
  check string "lexeme" "" tok.lexeme;
  check int "line" 1 tok.location.position.line;
  check int "column" 1 tok.location.position.column

let test_only_whitespace () =
  let lexer = Lexer.create "   \t  \n  \r\n   " "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "EOF" (string_of_kind tok.kind);
  check string "lexeme" "" tok.lexeme;
  check int "line" 3 tok.location.position.line;
  check int "column" 4 tok.location.position.column

let test_tabs_around_number () =
  let lexer = Lexer.create "\t42\t" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "42" tok.lexeme;
  check int "line" 1 tok.location.position.line;
  check int "column" 2 tok.location.position.column;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_whitespace_around_numbers () =
  let lexer = Lexer.create "  \t 42 \n  123  \r\n   " "test.nite" in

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
  let lexer = Lexer.create "42" "test.nite" in

  let tok1 = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok1.kind);
  check string "lexeme" "42" tok1.lexeme;
  check int "line" 1 tok1.location.position.line;
  check int "column" 1 tok1.location.position.column;

  let tok2 = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind tok2.kind)

let test_multiple_integers () =
  let lexer = Lexer.create "10 20 30" "test.nite" in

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
  let lexer = Lexer.create "42 @ 99" "test.nite" in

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
  let lexer = Lexer.create "+ - * ^" "test.nite" in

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
  let lexer = Lexer.create "42 + 17 * 3 div 9 - 5" "test.nite" in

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
  let lexer = Lexer.create "( )" "test.nite" in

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
  let lexer = Lexer.create "(42)" "test.nite" in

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
  let lexer = Lexer.create "(1 + 2) * 3" "test.nite" in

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
  let lexer = Lexer.create "1_000" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "1_000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_multiple_underscore_groups () =
  let lexer = Lexer.create "10_20_30" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Int" (string_of_kind tok.kind);
  check string "lexeme" "10_20_30" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_trailing_underscore_invalid () =
  let lexer = Lexer.create "1000_" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok.kind);
  check string "lexeme" "1000_" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_consecutive_underscores_invalid () =
  let lexer = Lexer.create "1__000" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "Error" (string_of_kind tok.kind);
  check string "lexeme" "1__000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_leading_underscore_is_a_name () =
  let lexer = Lexer.create "_1000" "test.nite" in

  let tok = Lexer.next_token lexer in
  check string "kind" "LowerIdent" (string_of_kind tok.kind);
  check string "lexeme" "_1000" tok.lexeme;

  let eof = Lexer.next_token lexer in
  check string "EOF" "EOF" (string_of_kind eof.kind)

let test_underscores_with_operators () =
  let lexer = Lexer.create "1_000 + 2_000 * 3" "test.nite" in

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
  let lexer = Lexer.create source "test.nite" in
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
      "Div";
      "Mod";
      "Type";
      "Match";
      "Handle";
      "With";
      "End";
      "Where";
    ]
    (kinds
       "fun fn let in if then else and or not div mod type match handle with \
        end where");
  check (list string) "xor is a name"
    [ "LowerIdent"; "LowerIdent" ]
    (kinds "xor xor?")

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
    (kinds "handles handler Handle");
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "UpperIdent" ]
    (kinds "whereas somewhere Where");
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "UpperIdent" ]
    (kinds "modules imports exposings ask Module")

let test_module_keywords () =
  check (list string) "kinds"
    [ "Module"; "Import"; "Exposing"; "As" ]
    (kinds "module import exposing as")

(* Keywords of a match in other languages are ordinary names here. The parser
   is what recognises them where they are used as keywords. *)
let test_foreign_keywords_are_names () =
  check (list string) "kinds"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent" ]
    (kinds "case of switch data enum");
  check (list string) "the words other languages import with"
    [ "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent"; "LowerIdent" ]
    (kinds "open use include hiding foreign")

let test_underscore_is_a_name () =
  (* The parser gives a lone [_] its meaning. *)
  check (list string) "kinds" [ "LowerIdent" ] (kinds "_");
  check (list string) "lexemes" [ "_"; "_x" ] (lexemes "_ _x")

(* One [?] can end a name, and it is part of the token. What such a name can
   be the name of is for the parser to say. *)
let test_names_that_end_in_a_question_mark () =
  check (list string) "kinds"
    [ "LowerIdent"; "LParen"; "LowerIdent"; "RParen" ]
    (kinds "empty?(list)");
  check (list string) "lexemes"
    [ "empty?"; "starts_with?"; "_hidden?"; "in_2?" ]
    (lexemes "empty? starts_with? _hidden? in_2?");
  check (list string) "after a module" [ "List"; "."; "empty?" ]
    (lexemes "List.empty?");
  check (list string) "a name that starts like a keyword" [ "LowerIdent" ]
    (kinds "iffy?");
  check (list string) "a name without one stops where it did"
    [ "empty"; "("; "list"; ")" ]
    (lexemes "empty(list)")

let test_question_marks_that_end_no_name () =
  check string "a reserved word"
    "`if?` is not a valid name: `if` is a reserved word, and a `?` after it \
     does not make it a name"
    (error_message "if?");
  check string "a word that is an operator"
    "`mod?` is not a valid name: `mod` is a reserved word, and a `?` after it \
     does not make it a name"
    (error_message "mod?");
  check string "more of a name after it"
    "`is?empty` is not a valid name: a `?` can only be the last character of a \
     name"
    (error_message "is?empty");
  check (list string) "a choice as C writes it, without its spaces"
    [ "x?1"; ":"; "2" ] (lexemes "x?1:2");
  check string "a capitalised name, as Swift writes a value that may be missing"
    "`Int?` is not a valid name: a `?` can only end a name that starts with a \
     lowercase letter; a value that may be missing has the type `Option<Int>`"
    (error_message "Int?");
  check string "on its own"
    "`?` is not an operator in Midnite; it can only end the name of a \
     function, as in `empty?`, and a choice between two values is written `if \
     … then … else …`"
    (error_message "?");
  check (list string) "after a space it is on its own"
    [ "LowerIdent"; "Error"; "Int" ]
    (kinds "empty ? 1");
  check (list string) "a name takes one" [ "empty?"; "?" ] (lexemes "empty??");
  check (list string) "an underscore on its own takes none" [ "_"; "?" ]
    (lexemes "_?");
  check (list string) "nor does a number" [ "Int"; "Error" ] (kinds "1?")

let test_bar () =
  check (list string) "kinds"
    [ "UpperIdent"; "Bar"; "UpperIdent" ]
    (kinds "Some | None");
  check (list string) "lexemes" [ "|"; "x"; "->"; "x" ] (lexemes "|x->x")

(* A pipe is one token, and a bar with a space after it is not part of one. *)
let test_pipe () =
  check (list string) "kinds"
    [ "LowerIdent"; "Pipe"; "LowerIdent"; "LParen"; "RParen" ]
    (kinds "numbers |> f()");
  check (list string) "lexemes" [ "a"; "|>"; "f" ] (lexemes "a|>f");
  check (list string) "a bar and a comparison on two lines"
    [ "LowerIdent"; "Bar"; "Greater"; "LowerIdent" ]
    (kinds "a |\n> f");
  check (list string) "a bar and another comparison"
    [ "LowerIdent"; "Bar"; "GreaterEqual"; "LowerIdent" ]
    (kinds "a | >= f");
  check (list string) "a bar keeps what follows a pipe"
    [ "Pipe"; "GreaterEqual" ] (kinds "|>>=");
  check (list string) "two bars are still the operator of another language"
    [ "Error"; "Greater" ] (kinds "||>")

let test_pipe_spellings () =
  check string "a space between the two"
    "`| >` is not an operator in Midnite; write `|>`, without a space"
    (error_message "| >");
  check (list string) "the token is the two and what is between them"
    [ "a"; "|  \t>"; "f" ] (lexemes "a |  \t> f");
  check (list string) "what follows is read on its own"
    [ "LowerIdent"; "Error"; "LowerIdent"; "LParen"; "RParen" ]
    (kinds "a | > f()");
  check string "the other way round"
    "`<|` is not an operator in Midnite; write the call with its parentheses, \
     as in `f(x)`"
    (error_message "<|");
  check (list string) "a comparison and a bar with a space between them"
    [ "LowerIdent"; "Less"; "Bar"; "LowerIdent" ]
    (kinds "a < | b");
  check string "a dollar sign at the end"
    "`$` is not an operator in Midnite; write the call with its parentheses, \
     as in `f(x)`"
    (error_message "$");
  check (list string) "a dollar sign between two names"
    [ "LowerIdent"; "Error"; "LowerIdent" ]
    (kinds "f $ x");
  check (list string) "the message of a dollar sign between two names"
    [
      "`$` is not an operator in Midnite; write the call with its parentheses, \
       as in `f(x)`";
    ]
    (List.filter_map
       (fun (tok : Token.token) ->
         match tok.kind with Token.Error message -> Some message | _ -> None)
       (tokens "f $\n  x"));
  check (list string) "a dollar sign in front of a name is another mistake"
    [ "unexpected character `$`" ]
    (List.filter_map
       (fun (tok : Token.token) ->
         match tok.kind with Token.Error message -> Some message | _ -> None)
       (tokens "$x"))

let test_copy () =
  let lexer = Lexer.create "one two three" "test.nite" in
  ignore (Lexer.next_token lexer);
  let ahead = Lexer.copy lexer in
  check string "the copy reads on from the same place" "two"
    (Lexer.next_token ahead).lexeme;
  check string "and further" "three" (Lexer.next_token ahead).lexeme;
  check string "without moving the original" "two"
    (Lexer.next_token lexer).lexeme

let test_dotted_operators () =
  check (list string) "dotted operators are retired"
    [ "Error"; "Error"; "Error"; "Error"; "Error" ]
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
    [ "Minus"; "Greater"; "GreaterEqual"; "Arrow" ]
    (kinds "- > >= ->");
  check (list string) "lexemes"
    [ "a"; ">"; "-"; "b"; "<"; "-"; "c" ]
    (lexemes "a>-b<-c")

let test_operators_without_spaces () =
  check (list string) "lexemes"
    [ "a"; "<="; "b"; "/="; "c"; "=="; "d"; "="; "e" ]
    (lexemes "a<=b/=c==d=e");
  check (list string) "lexemes"
    [ "x"; "*"; "y"; "^"; "z"; "^"; "w"; "/"; "v" ]
    (lexemes "x*y^z^w/v")

let test_decimal_literals () =
  let decimal text =
    match tokens text with
    | [ { kind = Token.Dec n; _ } ] -> Decimal.to_string n
    | _ -> fail ("expected a decimal for " ^ text)
  in
  List.iter
    (fun (source, value) -> check string source value (decimal source))
    [
      ("3.14", "3.14");
      ("1_000.5_0", "1000.5");
      ("1.0e-18", "0.000000000000000001");
      ("1.2345678901234567891e1", "12.345678901234567891");
      ( "9007199254740993.000000000000000001",
        "9007199254740993.000000000000000001" );
      ( "170141183460469231731.687303715884105727",
        "170141183460469231731.687303715884105727" );
    ];
  check (list string) "out of range"
    [ "MinDecMagnitude"; "Error"; "Error"; "Error" ]
    (kinds
       "170141183460469231731.687303715884105728 \
        170141183460469231731.687303715884105729 1.0e-19 0.0000000000000000001");
  let precision =
    "a Dec has at most 18 fractional places; round the input before writing it"
  in
  let overflow =
    "the largest Dec is 170141183460469231731.687303715884105727"
  in
  let alternative = "; for an approximate Float, add `f64`" in
  check string "offer a Float for a tiny measurement"
    ("`1.0e-19` is not a valid number: " ^ precision ^ alternative)
    (error_message "1.0e-19");
  check string "offer a Float above the decimal range"
    ("the decimal `1.0e30` is too large; " ^ overflow ^ alternative)
    (error_message "1.0e30");
  check string "no suggestion if the Float would be zero"
    ("`1.0e-400` is not a valid number: " ^ precision)
    (error_message "1.0e-400");
  check string "no suggestion if the Float would overflow"
    ("the decimal `1.0e400` is too large; " ^ overflow)
    (error_message "1.0e400");
  let huge = String.make 10_000 '9' in
  check (list string) "no exponent expansion"
    [ "Error"; "Error"; "Dec" ]
    (kinds ("1.0e" ^ huge ^ " 1.0e-" ^ huge ^ " 0.0e" ^ huge))

(* The text that the only token of [source] stands for, which must be a
   string. *)
let string_value source =
  match tokens source with
  | [ { kind = Token.String text; _ } ] -> text
  | _ -> fail ("expected a single string token for: " ^ source)

(* The error among the tokens of [source], as "column: `lexeme`: message". *)
let string_error source =
  match
    List.filter
      (fun (tok : Token.token) ->
        match tok.kind with Token.Error _ -> true | _ -> false)
      (tokens source)
  with
  | [ ({ kind = Token.Error message; _ } as tok) ] ->
      Printf.sprintf "%d: `%s`: %s" tok.location.position.column tok.lexeme
        message
  | _ -> fail ("expected a single error token for: " ^ source)

let test_string_literals () =
  check string "plain" "hello" (string_value {|"hello"|});
  check string "empty" "" (string_value {|""|});
  check string "spaces and a hash" "a # b" (string_value {|"a # b"|});
  check string "single quotes inside" "it's" (string_value {|"it's"|});
  check string "not ASCII" "h\xc3\xa9llo \xf0\x9f\x98\x80"
    (string_value "\"h\xc3\xa9llo \xf0\x9f\x98\x80\"");
  check (list string) "kinds"
    [ "LowerIdent"; "LessGreater"; "String"; "RParen" ]
    (kinds {|name <> "!")|});
  check (list string) "the lexeme keeps the quotes" [ {|"a\nb"|} ]
    (lexemes {|"a\nb"|})

let test_string_escapes () =
  check string "newline, tab and return" "a\nb\tc\rd"
    (string_value {|"a\nb\tc\rd"|});
  check string "quote and backslash" {|say "hi" \ bye|}
    (string_value {|"say \"hi\" \\ bye"|});
  check string "a character by its number" "A\xc3\xa9\xf0\x9f\x98\x80"
    (string_value {|"\u{41}\u{e9}\u{1F600}"|});
  check string "leading zeros" "A" (string_value {|"\u{000041}"|});
  check string "the first and the last character" "\x00\xf4\x8f\xbf\xbf"
    (string_value {|"\u{0}\u{10FFFF}"|})

let test_string_escape_errors () =
  check string "an unknown escape"
    "4: `\\q`: `\\q` is not an escape in a string; the escapes are `\\n`, \
     `\\t`, `\\r`, `\\\"`, `\\\\` and `\\u{…}`"
    (string_error {|"ab\q"|});
  check string "a single quote needs none"
    "4: `\\'`: `\\'` is not an escape in a string; a `'` needs no `\\` in \
     front of it"
    (string_error {|"it\'s"|});
  check string "a byte in hexadecimal, as in C"
    "2: `\\x41`: `\\x41` is not an escape in a string; a character is written \
     by its number as `\\u{41}`"
    (string_error {|"\x41"|});
  check string "four digits without braces, as in JavaScript"
    "2: `\\u00e9`: `\\u00e9` is not an escape in a string; the number of a \
     character goes in braces, as `\\u{00e9}`"
    (string_error {|"\u00e9"|});
  check string "nothing between the braces"
    "2: `\\u{}`: `\\u{}` is not a character; the number of one goes between \
     the braces in hexadecimal, as in `\\u{1F600}`"
    (string_error {|"\u{}"|});
  check string "not hexadecimal"
    "2: `\\u{smile}`: `\\u{smile}` is not a character; the number of one goes \
     between the braces in hexadecimal, as in `\\u{1F600}`"
    (string_error {|"\u{smile}"|});
  check string "too large"
    "2: `\\u{110000}`: `\\u{110000}` is not a character; the largest one is \
     `\\u{10FFFF}`"
    (string_error {|"\u{110000}"|});
  check string "too many digits"
    "2: `\\u{0000041}`: `\\u{0000041}` has more than six digits; the number of \
     a character has six at most, and the largest one is `\\u{10FFFF}`"
    (string_error {|"\u{0000041}"|});
  check string "half of a character in UTF-16"
    "2: `\\u{D800}`: `\\u{D800}` is not a character; the numbers from D800 to \
     DFFF are set aside for UTF-16 and never stand for a character of their \
     own"
    (string_error {|"\u{D800}"|});
  check string "no closing brace"
    "3: `\\u{41`: `\\u{41` is missing its closing `}`, as in `\\u{1F600}`"
    (string_error {|"a\u{41"|});
  check string "only the first flaw is reported"
    "2: `\\q`: `\\q` is not an escape in a string; the escapes are `\\n`, \
     `\\t`, `\\r`, `\\\"`, `\\\\` and `\\u{…}`"
    (string_error {|"\q\w"|})

let test_string_interpolation () =
  check string "a dollar and a brace, as in JavaScript"
    "9: `${`: `${` does not put a value into a string; join the parts with \
     `<>`, as in `\"hello, \" <> name`, or write `\\u{24}{` for the two \
     characters themselves"
    (string_error {|"hello, ${name}"|});
  check string "a hash and a brace, as in Elixir"
    "9: `#{`: `#{` does not put a value into a string; join the parts with \
     `<>`, as in `\"hello, \" <> name`, or write `\\u{23}{` for the two \
     characters themselves"
    (string_error {|"hello, #{name}"|});
  check string "a backslash and a parenthesis, as in Swift"
    "9: `\\(`: `\\(` does not put a value into a string; join the parts with \
     `<>`, as in `\"hello, \" <> name`"
    (string_error {|"hello, \(name)"|});
  check string "either sign alone is itself" "$5 #1 {x}"
    (string_value {|"$5 #1 {x}"|});
  check string "the two characters, with an escape" "${name}"
    (string_value {|"\u{24}{name}"|})

let test_string_that_is_not_closed () =
  let not_closed =
    "this string is not closed; close it on this line and write line breaks as \
     `\\n`, or use `\"\"\"` for a multiline string"
  in
  check string "at the end of the file"
    (Printf.sprintf "8: `\"hello`: %s" not_closed)
    (string_error {|name = "hello|});
  check (list string) "the next line is lexed as usual"
    [ "LowerIdent"; "Equals"; "Error"; "LowerIdent"; "Equals"; "Int" ]
    (kinds "a = \"hello\nb = 1");
  check (list string) "a carriage return ends the line as well"
    [ "Error"; "Int" ] (kinds "\"hello\r\n1");
  check string "a backslash at the end of the line"
    (Printf.sprintf "1: `\"hello\\`: %s" not_closed)
    (string_error "\"hello\\\n")

(* A multiline literal with its closing quotes in column three. *)
let indented_string lines = "\"\"\"\n" ^ lines ^ "\n  \"\"\""

let test_multiline_strings () =
  check string "no lines" "" (string_value "\"\"\"\n\"\"\"");
  check string "one line" "text" (string_value (indented_string "  text"));
  check string "the closing quotes set the indentation, not the shortest line"
    "  a\n b  "
    (string_value (indented_string "    a\n   b  "));
  check string "a blank line at either end adds a newline" "\na\nb\n"
    (string_value (indented_string "\n  a\n  b\n"));
  check string "blank lines need no indentation and keep no blanks" "a\n\n\nb"
    (string_value (indented_string "  a\n \n   \t\n  b"));
  check string "one or two quotes are text; escape the first of three"
    "say \"hi\" or \"\"\n\"\"\""
    (string_value (indented_string "  say \"hi\" or \"\"\n  \\\"\"\""));
  check string "escapes are read after indentation" "a\nb\t\\\r😀"
    (string_value (indented_string {|  a\nb\t\\\r\u{1F600}|}))

let test_multiline_locations () =
  let literal = "\"\"\" \t\r\n\t## café\r\n\t# two\r\n\t\"\"\"" in
  let lexer = Lexer.create ("  " ^ literal ^ " # after\r\nx") "test.nite" in
  let tok = Lexer.next_token lexer in
  (match tok.kind with
  | String text -> check string "CRLF and hashes" "## café\n# two" text
  | _ -> fail "expected a string");
  check string "source as written" literal tok.lexeme;
  check (pair int int) "opening quotes" (1, 3)
    (tok.location.position.line, tok.location.position.column);
  check (pair int int) "span in bytes"
    (2, 2 + String.length literal)
    (tok.location.span.start, tok.location.span.stop);
  let next = Lexer.next_token lexer in
  check (pair int int) "after the string" (5, 1)
    (next.location.position.line, next.location.position.column);
  check int "no doc comment" 0 (List.length (Lexer.take_docs lexer));
  match Lexer.take_comments lexer with
  | [ comment ] ->
      check string "only the comment after the quotes" "# after" comment.text;
      check bool "after code on the closing line" true comment.after_code
  | _ -> fail "expected one comment"

let test_multiline_errors () =
  let error name source where message =
    match tokens source with
    | [ { kind = Token.Error actual; lexeme; location } ] ->
        check (triple int int string) name where
          (location.position.line, location.position.column, lexeme);
        check string name message actual
    | _ -> fail ("expected one error for: " ^ source)
  in
  error "text after the opening quotes" {|"""hello"""|} (1, 1, {|"""|})
    {|the opening `"""` ends its line; start the text on the next line|};
  error "text before the closing quotes" "\"\"\"\n  hi\"\"\"" (2, 5, {|"""|})
    {|the closing `"""` starts a line; move it below the text, or write `\"""` for three quotes|};
  error "missing closing quotes" "\n  \"\"\"\n  one\n  two" (2, 3, {|"""|})
    {|this multiline string is not closed; start a line with `"""` to close it|};
  error "not enough indentation"
    (indented_string "  one\n é")
    (3, 2, "é")
    "this line needs to start in column 3 or further right; indent it or move \
     the closing `\"\"\"` to the left";
  error "a backslash cannot join lines"
    (indented_string "  a\\\n  b")
    (2, 4, "\\")
    {|a `\` cannot continue a string on the next line; write `\\` for a backslash|};
  error "no interpolation"
    (indented_string "  hé ${x}")
    (2, 6, "${") (error_message {|"${x}"|});
  error "a tab in the text" (indented_string "  a\tb") (2, 4, "\t")
    (error_message "\"a\tb\"");
  error "not UTF-8"
    (indented_string "  a\xff")
    (2, 4, "\xff")
    (error_message "\"a\xff\"")

let test_multiline_lookahead () =
  let next = "\n\nmain = first <>\n    \"\"\"\n    world\n    \"\"\"" in
  let misplaced line =
    let first = "first =\n  \"\"\"\n  " ^ line in
    check string line (string_error first) (string_error (first ^ next))
  in
  misplaced {|hello"""|};
  misplaced {|hello\\"""|}

let test_multiline_recovery () =
  match tokens (indented_string "  a\n  é\\q\n  #{x}" ^ ")") with
  | [
   { kind = Token.Error message; lexeme; location };
   { kind = RParen; location = after; _ };
  ] ->
      check string "first mistake" (error_message {|"\q"|}) message;
      check (triple int int string) "where it was written" (3, 4, "\\q")
        (location.position.line, location.position.column, lexeme);
      check (pair int int) "just after the closing quotes" (5, 6)
        (after.position.line, after.position.column)
  | _ -> fail "expected one error and a closing parenthesis"

let test_string_raw_characters () =
  check string "a tab" "3: `\t`: a tab in a string is written `\\t`"
    (string_error "\"a\tb\"");
  check string "another control character"
    "2: `\x07`: the control character U+0007 in a string is written `\\u{7}`"
    (string_error "\"\x07\"");
  check string "a byte that is not UTF-8"
    "3: `\xff`: this string holds a byte that is not UTF-8 text"
    (string_error "\"a\xffb\"")

let test_quotes_of_other_languages () =
  check string "single quotes"
    "`'hello'` is not a string in Midnite; write `\"hello\"`, with double \
     quotes"
    (error_message "'hello'");
  check string "a double quote inside"
    "`'say \"hi\"'` is not a string in Midnite; write `\"say \\\"hi\\\"\"`, \
     with double quotes"
    (error_message {|'say "hi"'|});
  check string "an escaped single quote inside"
    "`'it\\'s'` is not a string in Midnite; write `\"it's\"`, with double \
     quotes"
    (error_message {|'it\'s'|});
  check string "an escape among the characters"
    "`'a\\nb'` is not a string in Midnite; write `\"a\\nb\"`, with double \
     quotes"
    (error_message {|'a\nb'|});
  check string "backticks"
    "a string takes double quotes, not backticks; write `\"hello\"`"
    (error_message "`hello`");
  check (list string) "a quote that is not closed is one character"
    [ "LowerIdent"; "Colon"; "Error"; "LowerIdent" ]
    (kinds "x : 'a");
  check string "and says what it could have been"
    "5: `'`: `'` means nothing on its own in Midnite; a string takes double \
     quotes, and a type variable is a plain lowercase name such as `a`"
    (string_error "x : 'a");
  (* Two type variables, as OCaml writes them: the second quote does not close
     a string that the first one opened. *)
  check (list string) "a quoted name before another is a token of its own"
    [ "LowerIdent"; "Colon"; "Error"; "Arrow"; "Error"; "LowerIdent" ]
    (kinds "f : 'a -> 'b");
  (match tokens "f : 'elem, 'b" with
  | [ _; _; { kind = Token.Error message; lexeme; location }; _; _; _ ] ->
      check string "its text" "'elem" lexeme;
      check int "its column" 5 location.position.column;
      check string "its message"
        "`'elem` is not a type variable in Midnite; write `elem`, without the \
         quote"
        message
  | _ -> fail "expected six tokens");
  check string "a string in single quotes before a closing parenthesis is one"
    "1: `'a b'`: `'a b'` is not a string in Midnite; write `\"a b\"`, with \
     double quotes"
    (string_error "'a b')")

(* The number of the character that the only token in [source] stands for. *)
let char_value source =
  match tokens source with
  | [ { kind = Token.Char character; _ } ] -> Uchar.to_int character
  | _ -> fail ("expected a single Char token for: " ^ source)

let test_char_literals () =
  check int "a letter" 97 (char_value "'a'");
  check int "a space" 32 (char_value "' '");
  check int "a double quote, as it is" 34 (char_value {|'"'|});
  check int "a character that is not ASCII" 0xE9 (char_value "'\xc3\xa9'");
  check int "a character outside the first plane" 0x1F600
    (char_value "'\xf0\x9f\x98\x80'");
  check (list string) "kinds"
    [ "LowerIdent"; "Equals"; "Char" ]
    (kinds "comma = ','");
  check (list string) "the lexeme has its quotes" [ "'a'" ] (lexemes "'a'");
  check (list string) "two of them in a call"
    [ "f"; "("; "'a'"; ","; "'b'"; ")" ]
    (lexemes "f('a', 'b')");
  check (list string) "one right before a name is one all the same"
    [ "Char"; "Then" ] (kinds "'a'then");
  match tokens "x = '\xc3\xa9' <> y" with
  | [ _; _; char; op; _ ] ->
      check int "its column" 5 char.location.position.column;
      check (pair int int) "its bytes" (4, 8)
        (char.location.span.start, char.location.span.stop);
      check int "what follows counts it as one column" 9
        op.location.position.column
  | _ -> fail "expected five tokens"

let test_char_escapes () =
  check int "a line break" 10 (char_value {|'\n'|});
  check int "a tab" 9 (char_value {|'\t'|});
  check int "a carriage return" 13 (char_value {|'\r'|});
  check int "its own quote" 39 (char_value {|'\''|});
  check int "a backslash" 92 (char_value {|'\\'|});
  check int "a number" 0xE9 (char_value {|'\u{e9}'|});
  check int "a number of six digits" 0x10FFFF (char_value {|'\u{10FFFF}'|});
  check int "zero" 0 (char_value {|'\u{0}'|})

let test_char_escape_errors () =
  check string "the quote of a string"
    "`\\\"` is not an escape in a Char; a `\"` needs no `\\` in front of it"
    (error_message {|'\"'|});
  check string "the whole literal is the token"
    "1: `'\\q'`: `\\q` is not an escape in a Char; the escapes are `\\n`, \
     `\\t`, `\\r`, `\\'`, `\\\\` and `\\u{…}`"
    (string_error {|'\q'|});
  check string "a number as C writes it"
    "`\\x41` is not an escape in a Char; a character is written by its number \
     as `\\u{41}`"
    (error_message {|'\x41'|});
  check string "a number without braces"
    "`\\u0041` is not an escape in a Char; the number of a character goes in \
     braces, as `\\u{0041}`"
    (error_message {|'\u0041'|});
  check string "a number that UTF-16 sets aside"
    "`\\u{D800}` is not a character; the numbers from D800 to DFFF are set \
     aside for UTF-16 and never stand for a character of their own"
    (error_message {|'\u{D800}'|});
  check string "a number beyond the last"
    "`\\u{110000}` is not a character; the largest one is `\\u{10FFFF}`"
    (error_message {|'\u{110000}'|});
  check string "too many digits"
    "`\\u{0000041}` has more than six digits; the number of a character has \
     six at most, and the largest one is `\\u{10FFFF}`"
    (error_message {|'\u{0000041}'|});
  check string "not a number"
    "`\\u{zz}` is not a character; the number of one goes between the braces \
     in hexadecimal, as in `\\u{1F600}`"
    (error_message {|'\u{zz}'|});
  check string "no closing brace"
    "`\\u{41` is missing its closing `}`, as in `\\u{1F600}`"
    (error_message {|'\u{41'|})

let test_char_raw_characters () =
  check string "a tab" "a tab in a Char is written `'\\t'`"
    (error_message "'\t'");
  check string "another control character"
    "the control character U+0007 in a Char is written `'\\u{7}'`"
    (error_message "'\x07'");
  check string "a byte that is not UTF-8"
    "this Char holds a byte that is not UTF-8 text" (error_message "'\xff'")

let test_chars_of_none_or_several () =
  check string "none"
    "`''` holds no character, and a Char is exactly one; the empty String is \
     `\"\"`"
    (error_message "''");
  check string "its own quote without a backslash"
    "1: `'''`: `'''` is not a Char; a `'` between the quotes takes a `\\` in \
     front of it, as in `'\\''`"
    (string_error "'''");
  check string "a backslash without another"
    "5: `'\\'`: `'\\'` is not closed: its `\\'` writes a `'`; a `\\` between \
     the quotes takes another in front of it, as in `'\\\\'`"
    (string_error {|x = '\'|});
  check (list string) "what follows that one is lexed as usual"
    [ "LowerIdent"; "LParen"; "Error"; "Comma"; "Int"; "RParen" ]
    (kinds {|f('\', 1)|});
  check string "several are a string of another language"
    "`'ab'` is not a string in Midnite; write `\"ab\"`, with double quotes"
    (error_message "'ab'");
  check string "a letter and an accent that combines with it"
    "`'e\xcc\x81'` holds 2 characters, `e` and `\\u{301}`, and a Char is \
     exactly one; together they are the String `\"e\xcc\x81\"`"
    (error_message "'e\xcc\x81'");
  check string "the two letters of a flag"
    "`'\xf0\x9f\x87\xab\xf0\x9f\x87\xb7'` holds 2 characters, `\\u{1F1EB}` and \
     `\\u{1F1F7}`, and a Char is exactly one; together they are the String \
     `\"\xf0\x9f\x87\xab\xf0\x9f\x87\xb7\"`"
    (error_message "'\xf0\x9f\x87\xab\xf0\x9f\x87\xb7'");
  check string "three that an emoji joins"
    "`'\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x92\xbb'` holds 3 characters, \
     `\xf0\x9f\x91\xa9`, `\\u{200D}` and `\xf0\x9f\x92\xbb`, and a Char is \
     exactly one; together they are the String \
     `\"\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x92\xbb\"`"
    (error_message "'\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x92\xbb'");
  check string "several that do not look like one"
    "`'caf\xc3\xa9'` is not a string in Midnite; write `\"caf\xc3\xa9\"`, with \
     double quotes"
    (error_message "'caf\xc3\xa9'")

let test_chars_of_other_languages () =
  check string "a question mark, as Elixir and Ruby write one"
    "`?a` is not a character in Midnite; write `'a'`, between single quotes"
    (error_message "?a");
  check string "with an escape"
    "`?\\n` is not a character in Midnite; write `'\\n'`, between single quotes"
    (error_message {|?\n|});
  check string "the quote itself"
    "`?'` is not a character in Midnite; write `'\\''`, between single quotes"
    (error_message "?'");
  check string "one that is not ASCII"
    "9: `?\xc3\xa9`: `?\xc3\xa9` is not a character in Midnite; write \
     `'\xc3\xa9'`, between single quotes"
    (string_error "main = [?\xc3\xa9, 1]");
  check (list string) "what follows is lexed as usual"
    [ "LBracket"; "Error"; "Comma"; "Error"; "RBracket" ]
    (kinds "[?a, ?b]");
  check string "a choice as C writes it, with a space on one side only"
    "3: `?`: `?` is not an operator in Midnite; it can only end the name of a \
     function, as in `empty?`, and a choice between two values is written `if \
     … then … else …`"
    (string_error "x ?a : b");
  check string "more than one character after it"
    "3: `?`: `?` is not an operator in Midnite; it can only end the name of a \
     function, as in `empty?`, and a choice between two values is written `if \
     … then … else …`"
    (string_error "x ?ab")

let test_columns_count_characters () =
  match tokens "\"h\xc3\xa9llo \xf0\x9f\x98\x80\" <> 1" with
  | [ text; op; number ] ->
      check int "the string" 1 text.location.position.column;
      check (pair int int) "its bytes" (0, 13)
        (text.location.span.start, text.location.span.stop);
      check int "the operator" 11 op.location.position.column;
      check int "the number" 14 number.location.position.column
  | _ -> fail "expected three tokens"

let test_list_tokens () =
  check (list string) "kinds"
    [ "LBracket"; "Int"; "Comma"; "Int"; "RBracket" ]
    (kinds "[1, 2]");
  check (list string) "an empty list" [ "LBracket"; "RBracket" ] (kinds "[]");
  check (list string) "operators"
    [ "LowerIdent"; "ColonColon"; "LowerIdent"; "PlusPlus"; "LowerIdent" ]
    (kinds "x :: xs ++ ys");
  check (list string) "without spaces"
    [ "x"; "::"; "xs"; "++"; "ys" ]
    (lexemes "x::xs++ys");
  check (list string) "a colon alone is still a colon"
    [ "LowerIdent"; "Colon"; "UpperIdent" ]
    (kinds "x : Int");
  check (list string) "the comparisons are unaffected"
    [ "Less"; "LessEqual"; "LessGreater"; "Greater"; "GreaterEqual" ]
    (kinds "< <= <> > >=");
  check (list string) "addition and append" [ "Plus"; "PlusPlus" ]
    (kinds "+ ++")

let test_list_spellings () =
  check string "append, as in OCaml"
    "`@` is not an operator in Midnite; write `++` to append two lists"
    (error_message "@");
  check string "three dots"
    "`...` is not an operator in Midnite; write `first :: rest` for a first \
     element and the rest of a list, or `++` to append two lists"
    (error_message "...")

let test_dot_needs_a_digit_after_it () =
  (* [1.] is not a decimal. The dot is a token of its own, which the parser
     reports here. *)
  check (list string) "kinds" [ "Int"; "Dot"; "LowerIdent" ] (kinds "1.x");
  check (list string) "lexemes" [ "1"; "."; "x" ] (lexemes "1.x")

(* A dot and two dots are tokens wherever they stand. The parser knows where
   each belongs: between a module and a name, and in [Shape(..)]. *)
let test_dots () =
  check (list string) "a name of a module"
    [ "UpperIdent"; "Dot"; "LowerIdent" ]
    (kinds "Shape.area");
  check (list string) "lexemes" [ "Shape"; "."; "area" ] (lexemes "Shape.area");
  check (list string) "a dotted module"
    [ "UpperIdent"; "Dot"; "UpperIdent"; "Dot"; "UpperIdent" ]
    (kinds "Geometry.Shape.Circle");
  check (list string) "spaces do not change the tokens"
    [ "UpperIdent"; "Dot"; "LowerIdent" ]
    (kinds "Shape . area");
  check (list string) "every constructor of a type"
    [ "UpperIdent"; "LParen"; "DotDot"; "RParen" ]
    (kinds "Shape(..)");
  check (list string) "two dots between numbers" [ "Int"; "DotDot"; "Int" ]
    (kinds "1..5");
  check (list string) "next to an arithmetic operator"
    [
      "Float";
      "Times";
      "UpperIdent";
      "Dot";
      "LowerIdent";
      "Minus";
      "UpperIdent";
      "Dot";
      "LowerIdent";
    ]
    (kinds "2.0f64*Float.pi-Float.e");
  check (list string) "a Dec keeps its point"
    [ "Dec"; "Dot"; "LowerIdent" ]
    (kinds "1.5.x")

let test_number_followed_by_letters () =
  check string "letters"
    "`12abc` is not a valid number: a number cannot be followed directly by \
     letters"
    (error_message "12abc");
  check string "a keyword glued to a Dec is not an exponent"
    "`1.0else` is not a valid number: a number cannot be followed directly by \
     letters"
    (error_message "1.0else");
  check string "letters after an exponent"
    "`1.0e3x` is not a valid number: a number cannot be followed directly by \
     letters"
    (error_message "1.0e3x");
  check string "a second exponent"
    "`1.5e3e4` is not a valid number: a number cannot be followed directly by \
     letters"
    (error_message "1.5e3e4")

let test_underscores_in_fraction () =
  check string "trailing"
    "`1.5_` is not a valid number: underscores can only go between digits"
    (error_message "1.5_")

let test_integer_too_large () =
  check (list string) "largest Int is fine" [ "Int" ]
    (kinds "9223372036854775807");
  check string "too large even with a minus"
    "the integer `9223372036854775809` is too large; the largest Int is \
     9223372036854775807; write `9223372036854775809.0` for an exact Dec"
    (error_message "9223372036854775809");
  check string "too large even as an unsigned number"
    "the integer `18446744073709551616` is too large; the largest Int is \
     9223372036854775807; write `18446744073709551616.0` for an exact Dec"
    (error_message "18446744073709551616");
  check string "preserve separators up to the largest whole Dec"
    "the integer `170_141_183_460_469_231_731` is too large; the largest Int \
     is 9223372036854775807; write `170_141_183_460_469_231_731.0` for an \
     exact Dec"
    (error_message "170_141_183_460_469_231_731");
  check string "no decimal suggestion beyond the Dec range"
    "the integer `170141183460469231732` is too large; the largest Int is \
     9223372036854775807"
    (error_message "170141183460469231732")

let test_min_int_magnitude () =
  List.iter
    (fun digits ->
      check (list string) "the sign stays separate"
        [ "Minus"; "MinIntMagnitude" ]
        (kinds ("-" ^ digits));
      check (list string) "the spelling is kept" [ "-"; digits ]
        (lexemes ("- " ^ digits));
      check (list string) "the lexer does not decide what a minus means"
        [ "Int"; "Minus"; "MinIntMagnitude" ]
        (kinds ("0-" ^ digits)))
    [
      "9223372036854775808";
      "000_9_223_372_036_854_775_808";
      "0b001" ^ String.make 63 '0';
      "0o01_000_000_000_000_000_000_000";
      "0x00_8000_0000_0000_0000";
    ]

(* The [Float]s that the tokens of [source] hold, which must all be
   [Float]s. *)
let floats source =
  List.map
    (fun (tok : Token.token) ->
      match tok.kind with
      | Token.Float value -> value
      | _ -> fail ("expected only Float tokens for: " ^ source))
    (tokens source)

let test_explicit_floats () =
  check
    (list (float 0.0))
    "binary64"
    [ 2.0; 1.34; 0.001; 1000.25 ]
    (floats "2f64 1.34f64 1.0e-3f64 1_000.2_5f64");
  check (list string) "preserve the suffix"
    [ "-"; "0.0f64"; "."; "x" ]
    (lexemes "-0.0f64.x");
  check (list string) "reject unknown or joined suffixes"
    [ "Error"; "Error"; "Error"; "Error" ]
    (kinds "1f32 2.0F64 3.0f64x 4.0e2f640");
  check string "preserve the explicit type in a fix"
    "`1.0e+3f64` is not a valid number: an exponent takes a `-` or no sign; \
     write `1.0e3f64`"
    (error_message "1.0e+3f64")

let test_float_exponents () =
  check
    (list (float 0.0))
    "an exponent" [ 1000.0; 0.001; 0.0025 ]
    (floats "1.0e3f64 1.0e-3f64 2.5e-3f64");
  check
    (list (float 0.0))
    "underscores before the exponent" [ 1000500.0 ] (floats "1_000.5e3f64");
  check
    (list (float 0.0))
    "zeros in front of the exponent, and an exponent of zero" [ 1000.0; 1.0 ]
    (floats "1.0e03f64 1.0e0f64");
  check
    (list (float 0.0))
    "the largest Float and the smallest above zero"
    [ Float.max_float; Float.min_float; 4.94065645841246544e-324 ]
    (floats "1.7976931348623157e308f64 2.2250738585072014e-308f64 5.0e-324f64");
  check
    (list (float 0.0))
    "zero with any exponent" [ 0.0; 0.0 ]
    (floats "0.0e400f64 0.0e-400f64");
  check (list string) "the lexeme is what is written" [ "1_000.5e-3" ]
    (lexemes "1_000.5e-3");
  check (list string) "a minus in front is a token of its own"
    [ "Minus"; "Float" ] (kinds "-1.5e2f64");
  check (list string) "a minus after the literal is an operator"
    [ "Float"; "Minus"; "Int" ]
    (kinds "1.0e3f64-1");
  check (list string) "a dot with no digit after it is a token of its own"
    [ "Float"; "Dot"; "LowerIdent" ]
    (kinds "1.0e3f64.x");
  check (list string) "an `e` after a dot with no digit is a name"
    [ "Int"; "Dot"; "LowerIdent" ]
    (kinds "1.e3")

let test_float_exponent_errors () =
  check string "no point"
    "`1e3` is not a valid number: a number with an exponent needs a point, \
     with a digit on each side of it; write `1.0e3`"
    (error_message "1e3");
  check string "no point, with a sign and underscores before the exponent"
    "`1_000e-3` is not a valid number: a number with an exponent needs a \
     point, with a digit on each side of it; write `1_000.0e-3`"
    (error_message "1_000e-3");
  check string "an uppercase letter"
    "`1.0E3` is not a valid number: the `e` of an exponent is lowercase; write \
     `1.0e3`"
    (error_message "1.0E3");
  check string "a plus"
    "`1.0e+3` is not a valid number: an exponent takes a `-` or no sign; write \
     `1.0e3`"
    (error_message "1.0e+3");
  check string
    "what `Float.to_string` writes, with everything put right at once"
    "`1E+21` is not a valid number: a number with an exponent needs a point, \
     with a digit on each side of it; write `1.0e21`"
    (error_message "1E+21");
  check string "an uppercase letter and a plus"
    "`1.0E+3` is not a valid number: the `e` of an exponent is lowercase; \
     write `1.0e3`"
    (error_message "1.0E+3");
  check string "no digits"
    "`1.0e` is not a valid number: an exponent has at least one digit after \
     its `e`, as in `1.0e3`"
    (error_message "1.0e");
  check string "a plus and no digits"
    "`1.0e+` is not a valid number: an exponent has at least one digit after \
     its `e`, as in `1.0e3`"
    (error_message "1.0e+");
  check string "a minus and no digits"
    "`1.0e-` is not a valid number: an exponent has at least one digit after \
     its `e`, as in `1.0e3`"
    (error_message "1.0e-");
  check string "no digits and no point"
    "`5e` is not a valid number: an exponent has at least one digit after its \
     `e`, as in `1.0e3`"
    (error_message "5e");
  check string "only an underscore"
    "`1.0e_` is not a valid number: an exponent has at least one digit after \
     its `e`, as in `1.0e3`"
    (error_message "1.0e_");
  check (list string) "a sign with no digit ends the literal"
    [ "Error"; "LowerIdent" ] (kinds "1.0e-x");
  check (list string) "and a blank ends it before the sign"
    [ "Error"; "Minus"; "Int" ]
    (kinds "1.0e - 3");
  check string "an underscore between the digits"
    "`1.0e1_0` is not a valid number: an exponent takes no underscores; write \
     `1.0e10`"
    (error_message "1.0e1_0");
  check string "an underscore in front of the digits"
    "`1.0e_3` is not a valid number: an exponent takes no underscores; write \
     `1.0e3`"
    (error_message "1.0e_3");
  check string "an underscore that ends the digits before the exponent"
    "`1.0_e3` is not a valid number: underscores can only go between digits"
    (error_message "1.0_e3");
  check string "a point in the exponent"
    "`1.0e2.5` is not a valid number: an exponent is a whole number"
    (error_message "1.0e2.5");
  check string "a point in the exponent, and none before it"
    "`1e2.5` is not a valid number: an exponent is a whole number"
    (error_message "1e2.5")

let test_float_out_of_range () =
  check string "beyond the largest Float"
    "the Float `1.0e400f64` is too large; the largest Float is \
     1.7976931348623157e308f64"
    (error_message "1.0e400f64");
  check string "just beyond it"
    "the Float `1.8e308f64` is too large; the largest Float is \
     1.7976931348623157e308f64"
    (error_message "1.8e308f64");
  check string "too small to tell from zero"
    "the Float `1.0e-400f64` is too small to tell from zero; the smallest \
     Float above zero is 5.0e-324f64"
    (error_message "1.0e-400f64");
  check string "just too small"
    "the Float `2.0e-324f64` is too small to tell from zero; the smallest \
     Float above zero is 5.0e-324f64"
    (error_message "2.0e-324f64");
  let large = "1" ^ String.make 400 '0' ^ ".0f64" in
  check string "too large without an exponent"
    (Printf.sprintf
       "the Float `%s` is too large; the largest Float is \
        1.7976931348623157e308f64"
       large)
    (error_message large);
  let small = "0." ^ String.make 400 '0' ^ "1f64" in
  check string "too small without an exponent"
    (Printf.sprintf
       "the Float `%s` is too small to tell from zero; the smallest Float \
        above zero is 5.0e-324f64"
       small)
    (error_message small);
  check
    (list (float 0.0))
    "a long zero is zero" [ 0.0 ]
    (floats ("0." ^ String.make 400 '0' ^ "f64"))

(* The [Int]s that the tokens of [source] hold, which must all be [Int]s. *)
let ints source =
  List.map
    (fun (tok : Token.token) ->
      match tok.kind with
      | Token.Int n -> n
      | _ -> fail ("expected only Int tokens for: " ^ source))
    (tokens source)

let test_hexadecimal_literals () =
  check (list int64) "digits in either case"
    [ 31L; 255L; 255L; 43981L ]
    (ints "0x1F 0xff 0xFF 0xaBcD");
  check (list int64) "zeros in front" [ 0L; 255L ] (ints "0x0 0x00ff");
  check (list int64) "underscores between digits" [ 65535L; 1193046L ]
    (ints "0xFF_FF 0x12_34_56");
  check (list int64) "an `e` is a digit, not an exponent" [ 483L; 14L ]
    (ints "0x1e3 0xe");
  check (list int64) "f64 is three digits, not a suffix"
    [ 130916L; 130916L; 3940L ]
    (ints "0x1Ff64 0x1F_f64 0xf64");
  check (list int64) "the largest Int" [ Int64.max_int ]
    (ints "0x7FFFFFFFFFFFFFFF");
  check (list int64) "zeros in front do not make it too large" [ 1L ]
    (ints "0x00000000000000001");
  check (list string) "the lexeme is what is written" [ "0xFF_FF" ]
    (lexemes "0xFF_FF");
  check (list string) "a minus is a token of its own" [ "Minus"; "Int" ]
    (kinds "-0x10");
  check (list string) "next to operators"
    [ "Int"; "Plus"; "Int"; "RParen" ]
    (kinds "0x1F+0x20)");
  check (list string) "a dot with no digit after it is a token of its own"
    [ "Int"; "Dot"; "LowerIdent" ]
    (kinds "0x1F.x");
  check (list string) "two dots" [ "Int"; "DotDot"; "Int" ] (kinds "0x41..0x5A");
  check (list int64) "a zero in front of a decimal number means nothing"
    [ 10L; 7L ] (ints "010 007")

let test_hexadecimal_errors () =
  check string "an uppercase prefix"
    "`0X1F` is not a valid number: a hexadecimal number starts with `0x`, in \
     lowercase; write `0x1F`"
    (error_message "0X1F");
  check string "an uppercase prefix in front of what is no number either"
    "`0XG1` is not a valid number: a hexadecimal number starts with `0x`, in \
     lowercase"
    (error_message "0XG1");
  check string "no digits"
    "`0x` is not a valid number: a hexadecimal number has at least one digit \
     after its `0x`, as in `0x1F`"
    (error_message "0x");
  check (list string) "no digits, and the token ends where the name would"
    [ "Error"; "RParen" ] (kinds "0x)");
  check string "a letter that is no digit"
    "`0xG1` is not a valid number: `G` is not a hexadecimal digit; those are \
     `0` to `9` and `a` to `f`, in either case"
    (error_message "0xG1");
  check string "a letter after the digits"
    "`0x1Fg` is not a valid number: `g` is not a hexadecimal digit; those are \
     `0` to `9` and `a` to `f`, in either case"
    (error_message "0x1Fg");
  check string "an underscore after the prefix"
    "`0x_FF` is not a valid number: underscores can only go between digits"
    (error_message "0x_FF");
  check string "an underscore at the end"
    "`0xFF_` is not a valid number: underscores can only go between digits"
    (error_message "0xFF_");
  check string "two underscores"
    "`0xF__F` is not a valid number: underscores can only go between digits"
    (error_message "0xF__F");
  check string "a point, as C writes a Float in hexadecimal"
    "`0x1.8` is not a valid number: a hexadecimal number has no point; write \
     fractional numbers in decimal"
    (error_message "0x1.8");
  check string "a point, and more after its digit"
    "`0x1.8p3` is not a valid number: a hexadecimal number has no point; write \
     fractional numbers in decimal"
    (error_message "0x1.8p3");
  check (list string) "a point with no digit after it is a token of its own"
    [ "Int"; "Dot"; "UpperIdent" ]
    (kinds "0x1.F");
  check string "the high bit and another bit"
    "the integer `0x8000000000000001` is too large; the largest Int is \
     0x7FFFFFFFFFFFFFFF"
    (error_message "0x8000000000000001");
  check string "all bits set is not a spelling of -1"
    "the integer `0xFFFF_FFFF_FFFF_FFFF` is too large; the largest Int is \
     0x7FFFFFFFFFFFFFFF"
    (error_message "0xFFFF_FFFF_FFFF_FFFF");
  check string "more digits than an Int has"
    "the integer `0xFFFF_FFFF_FFFF_FFFF_F` is too large; the largest Int is \
     0x7FFFFFFFFFFFFFFF"
    (error_message "0xFFFF_FFFF_FFFF_FFFF_F")

let test_binary_and_octal_literals () =
  check (list int64) "binary" [ 0L; 5L; 240L ] (ints "0b0 0b00101 0b1111_0000");
  check (list int64) "octal" [ 0L; 15L; 493L ] (ints "0o0 0o017 0o7_55");
  check (list int64) "only the prefix changes the base" [ 2L; 8L; 10L; 16L ]
    (ints "0b10 0o10 010 0x10");
  check (list string) "the lexemes keep the prefixes and underscores"
    [ "0b11_00"; "0o7_55" ] (lexemes "0b11_00 0o7_55");
  check (list string) "next to operators"
    [ "Minus"; "Int"; "Plus"; "Int" ]
    (kinds "-0b10+0o17");
  check (list string) "a dot before a name"
    [ "Int"; "Dot"; "LowerIdent" ]
    (kinds "0b1.x");
  check (list string) "two dots" [ "Int"; "DotDot"; "Int" ] (kinds "0o1..0o7")

let test_binary_and_octal_errors () =
  check string "binary with an uppercase prefix"
    "`0B11_00` is not a valid number: a binary number starts with `0b`, in \
     lowercase; write `0b11_00`"
    (error_message "0B11_00");
  check string "octal with an uppercase prefix"
    "`0O17` is not a valid number: an octal number starts with `0o`, in \
     lowercase; write `0o17`"
    (error_message "0O17");
  check string "no suggestion when the lowercase spelling is wrong too"
    "`0O8` is not a valid number: an octal number starts with `0o`, in \
     lowercase"
    (error_message "0O8");
  check string "binary with no digits"
    "`0b` is not a valid number: a binary number has at least one digit after \
     its `0b`, as in `0b101`"
    (error_message "0b");
  check string "octal with no digits"
    "`0o` is not a valid number: an octal number has at least one digit after \
     its `0o`, as in `0o17`"
    (error_message "0o");
  check string "a digit outside binary"
    "`0b102` is not a valid number: `2` is not a binary digit; those are `0` \
     and `1`"
    (error_message "0b102");
  check string "a digit outside octal"
    "`0o18` is not a valid number: `8` is not an octal digit; those are `0` to \
     `7`"
    (error_message "0o18");
  check string "an exponent is not part of a binary number"
    "`0b1e3` is not a valid number: `e` is not a binary digit; those are `0` \
     and `1`"
    (error_message "0b1e3");
  check (list string) "each error stops at the next token"
    [ "Error"; "Plus"; "Error"; "RParen" ]
    (kinds "0b102+0o7ff)");
  List.iter
    (fun literal ->
      check string literal
        (Printf.sprintf
           "`%s` is not a valid number: underscores can only go between digits"
           literal)
        (error_message literal))
    [ "0b_1"; "0b1_"; "0b1__0"; "0o_7"; "0o7_"; "0o7__5" ];
  check string "a point in binary"
    "`0b1.01` is not a valid number: a binary number has no point; write \
     fractional numbers in decimal"
    (error_message "0b1.01");
  check string "a point in octal"
    "`0o7.8` is not a valid number: an octal number has no point; write \
     fractional numbers in decimal"
    (error_message "0o7.8")

let test_binary_and_octal_limits () =
  let limits prefix largest_digit length =
    let largest = prefix ^ String.make length largest_digit in
    check (list int64) largest [ Int64.max_int ] (ints largest);
    check (list int64) "leading zeros do not count" [ 1L ]
      (ints (prefix ^ String.make 64 '0' ^ "1"));
    let too_large literal =
      check string literal
        (Printf.sprintf "the integer `%s` is too large; the largest Int is %s"
           literal largest)
        (error_message literal)
    in
    too_large (prefix ^ "1" ^ String.make (length - 1) '0' ^ "1");
    too_large (largest ^ "_00")
  in
  limits "0b" '1' 63;
  limits "0o" '7' 21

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

let test_kept_comments () =
  let source = "\"é#\" # café \t\r\n  ###\n## A value.\nvalue" in
  let lexer = Lexer.create source "test.nite" in
  check string "a hash in a string" "\"é#\"" (Lexer.next_token lexer).lexeme;
  check string "the next token" "value" (Lexer.next_token lexer).lexeme;
  (match Lexer.take_comments lexer with
  | [ first; second ] ->
      check string "as written, without the line break" "# café \t" first.text;
      check bool "after code" true first.after_code;
      check int "column in characters" 6 first.location.position.column;
      check (pair int int) "span in bytes" (6, 15)
        (first.location.span.start, first.location.span.stop);
      check string "a row of hashes" "###" second.text;
      check bool "on its own line" false second.after_code;
      check int "line" 2 second.location.position.line;
      check int "after the indentation" 3 second.location.position.column
  | _ -> fail "expected two plain comments");
  match Lexer.take_docs lexer with
  | [ line ] -> check string "the doc is still there" "A value." line.text
  | _ -> fail "expected one line of a doc comment"

let test_comments_and_copies () =
  let lexer = Lexer.create "#\none#last" "test.nite" in
  let take lexer =
    List.map (fun (c : Lexer.comment) -> c.text) (Lexer.take_comments lexer)
  in
  ignore (Lexer.next_token lexer);
  let ahead = Lexer.copy lexer in
  check string "the copy reads to the end" "EOF"
    (string_of_kind (Lexer.next_token ahead).kind);
  check (list string) "both comments in order" [ "#"; "#last" ] (take ahead);
  check (list string) "only once" [] (take ahead);
  check (list string) "the original still has the first" [ "#" ] (take lexer);
  ignore (Lexer.next_token lexer);
  check (list string) "and reads the last" [ "#last" ] (take lexer)

(* Each token of [source] and its end, with the text of the lines of doc
   comments that stand in front of it. *)
let docs source =
  let lexer = Lexer.create source "test.nite" in
  let rec loop collected =
    let tok = Lexer.next_token lexer in
    let lines =
      List.map
        (fun (line : Lexer.doc_line) -> line.text)
        (Lexer.take_docs lexer)
    in
    let collected = (tok.lexeme, lines) :: collected in
    match tok.kind with Token.EOF -> List.rev collected | _ -> loop collected
  in
  loop []

let with_docs = list (pair string (list string))

(* A line that starts with [##] is a line of a doc comment. It makes no token,
   and the lexer keeps it for whoever takes it. *)
let test_doc_comments () =
  let source = "## The area.\n##\n##   of a shape  \nfun area" in
  check (list string) "a doc comment makes no token" [ "Fun"; "LowerIdent" ]
    (kinds source);
  check with_docs "its lines are in front of the next token"
    [ ("fun", [ "The area."; ""; "  of a shape" ]); ("area", []); ("", []) ]
    (docs source);
  check with_docs "a `#` comment is not a doc comment"
    [ ("one", []); ("", []) ]
    (docs "# The area.\none # of a shape");
  check with_docs "at the end of the input"
    [ ("one", []); ("", [ "The end." ]) ]
    (docs "one\n## The end.");
  check with_docs "a line that ends with a carriage return"
    [ ("one", [ "A number."; ""; "It is one." ]); ("", []) ]
    (docs "## A number.\r\n##\r\n## It is one.\r\none");
  check with_docs "text that is not ASCII"
    [ ("one", [ "Ein Stück." ]); ("", []) ]
    (docs "## Ein Stück.\none");
  check (list string) "a `##` in a string is text" [ "String" ]
    (kinds {|"## not a doc"|})

(* Exactly two [#] start one. More of them start a plain comment, and so does
   one [#] in front of a doc comment. *)
let test_doc_comments_have_two_hashes () =
  check with_docs "three" [ ("one", []); ("", []) ] (docs "### The area.\none");
  check with_docs "a row" [ ("one", []); ("", []) ] (docs "########\none");
  check with_docs "a doc comment that is commented out"
    [ ("one", []); ("", []) ]
    (docs "# ## The area.\none")

(* A space or the end of the line follows the [##]. *)
let test_doc_comment_needs_a_space () =
  let message =
    "a space follows the `##` of a doc comment; write `## …`, or `#` alone for \
     a comment that is not one"
  in
  check string "text right after it" message (error_message "##The area.");
  check string "a tab" message (error_message "##\tThe area.");
  check (list string) "the whole line is the error" [ "##The area." ]
    (lexemes "##The area.");
  check (list string) "and the next line is read as before"
    [ "Error"; "LowerIdent" ] (kinds "##The area.\none")

(* Where a line of a doc comment is, and whether code stands in front of it. *)
let test_doc_comment_locations () =
  let lexer = Lexer.create "x = 1 ## one\n  ## two\n##\ny" "test.nite" in
  let rec lines taken =
    let tok = Lexer.next_token lexer in
    let taken = taken @ Lexer.take_docs lexer in
    match tok.kind with Token.EOF -> taken | _ -> lines taken
  in
  match lines [] with
  | [ one; two; empty ] ->
      check bool "after code" true one.after_code;
      check int "its column" 7 one.location.position.column;
      check bool "on a line of its own" false two.after_code;
      check int "its line" 2 two.location.position.line;
      check int "its column, after the indentation" 3
        two.location.position.column;
      check (pair int int) "from the first `#` to the end of the text" (15, 21)
        (two.location.span.start, two.location.span.stop);
      check string "a line with no text" "" empty.text;
      check (pair int int) "is its `##`" (22, 24)
        (empty.location.span.start, empty.location.span.stop)
  | _ -> fail "expected three lines of doc comments"

(* Reading ahead on a copy leaves the lines of the original where they are. *)
let test_doc_comments_and_copies () =
  let lexer = Lexer.create "one\n## Two.\ntwo" "test.nite" in
  ignore (Lexer.next_token lexer);
  ignore (Lexer.take_docs lexer);
  let ahead = Lexer.copy lexer in
  check string "the copy reads on" "two" (Lexer.next_token ahead).lexeme;
  check int "and has the line" 1 (List.length (Lexer.take_docs ahead));
  check int "the original has not read it yet" 0
    (List.length (Lexer.take_docs lexer));
  check string "the original reads on" "two" (Lexer.next_token lexer).lexeme;
  check int "and has the line too" 1 (List.length (Lexer.take_docs lexer));
  check int "once" 0 (List.length (Lexer.take_docs lexer))

(* A tilde marks a parameter that a call gives by name, and the argument that
   gives it. *)
let test_tilde () =
  check (list string) "in front of a name" [ "Tilde"; "LowerIdent" ]
    (kinds "~width");
  check (list string) "lexemes" [ "~"; "width" ] (lexemes "~width");
  check (list string) "an argument with its value"
    [ "LowerIdent"; "LParen"; "Tilde"; "LowerIdent"; "Equals"; "Int"; "RParen" ]
    (kinds "pad(~width = 3)");
  check (list string) "a space after it is for the parser to report"
    [ "Tilde"; "LowerIdent" ] (kinds "~ width");
  check (list string) "a name and its value without a space"
    [ "Tilde"; "LowerIdent"; "Equals"; "Int" ]
    (kinds "~width=3")

let test_misspelled_operators () =
  check string "not equal"
    "`!=` is not an operator in Midnite; write `/=` instead"
    (error_message "!=");
  check string "and" "`&&` is not an operator in Midnite; write `and` instead"
    (error_message "&&");
  check string "or" "`||` is not an operator in Midnite; write `or` instead"
    (error_message "||");
  check string "not equal, as in Lua"
    "`~=` is not an operator in Midnite; write `/=` instead"
    (error_message "~=");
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
  check string "dotted slash"
    "`/.` is not an operator in Midnite; write `/` and mark Float literals \
     with `f64`"
    (error_message "/.");
  check string "double slash"
    "`//` is not an operator in Midnite; write `div` to divide Ints, or `#` to \
     start a comment"
    (error_message "//");
  check string "double star"
    "`**` is not an operator in Midnite; write `^` for powers"
    (error_message "**");
  (* The operators that start the same way are unaffected. *)
  check (list string) "kinds"
    [ "NotEqual"; "Slash"; "Times"; "Power" ]
    (kinds "/= / * ^")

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
          test_case "the keywords of modules" `Quick test_module_keywords;
          test_case "keyword prefixes are names" `Quick
            test_keyword_prefixes_are_names;
          test_case "keywords of other languages are names" `Quick
            test_foreign_keywords_are_names;
          test_case "an underscore on its own" `Quick test_underscore_is_a_name;
          test_case "a name can end in a question mark" `Quick
            test_names_that_end_in_a_question_mark;
          test_case "a question mark that ends no name" `Quick
            test_question_marks_that_end_no_name;
          test_case "a copy reads ahead" `Quick test_copy;
        ] );
      ( "operators",
        [
          test_case "dotted operators" `Quick test_dotted_operators;
          test_case "comparison operators" `Quick test_comparison_operators;
          test_case "punctuation" `Quick test_punctuation;
          test_case "bar" `Quick test_bar;
          test_case "pipe" `Quick test_pipe;
          test_case "what other languages write for a pipe" `Quick
            test_pipe_spellings;
          test_case "arrow" `Quick test_arrow;
          test_case "operators without spaces" `Quick
            test_operators_without_spaces;
          test_case "operators from other languages" `Quick
            test_misspelled_operators;
          test_case "division and power spellings" `Quick
            test_division_and_power_spellings;
          test_case "function syntax from other languages" `Quick
            test_function_spellings;
        ] );
      ( "numbers",
        [
          test_case "exact decimal literals" `Quick test_decimal_literals;
          test_case "dots" `Quick test_dots;
          test_case "a tilde" `Quick test_tilde;
          test_case "a dot needs a digit after it" `Quick
            test_dot_needs_a_digit_after_it;
          test_case "number followed by letters" `Quick
            test_number_followed_by_letters;
          test_case "underscores in the fraction" `Quick
            test_underscores_in_fraction;
          test_case "integer too large" `Quick test_integer_too_large;
          test_case "the magnitude of the smallest Int" `Quick
            test_min_int_magnitude;
          test_case "an explicit f64" `Quick test_explicit_floats;
          test_case "an exponent in a Float" `Quick test_float_exponents;
          test_case "exponents that are not ones" `Quick
            test_float_exponent_errors;
          test_case "a Float that no Float holds" `Quick test_float_out_of_range;
          test_case "hexadecimal literals" `Quick test_hexadecimal_literals;
          test_case "hexadecimal literals that are not ones" `Quick
            test_hexadecimal_errors;
          test_case "binary and octal literals" `Quick
            test_binary_and_octal_literals;
          test_case "malformed binary and octal literals" `Quick
            test_binary_and_octal_errors;
          test_case "the limits of Int in binary and octal" `Quick
            test_binary_and_octal_limits;
        ] );
      ( "strings",
        [
          test_case "literals" `Quick test_string_literals;
          test_case "escapes" `Quick test_string_escapes;
          test_case "escapes that do not exist" `Quick test_string_escape_errors;
          test_case "interpolation from other languages" `Quick
            test_string_interpolation;
          test_case "a string that is not closed" `Quick
            test_string_that_is_not_closed;
          test_case "multiline strings" `Quick test_multiline_strings;
          test_case "multiline locations and comments" `Quick
            test_multiline_locations;
          test_case "multiline errors" `Quick test_multiline_errors;
          test_case "a later string cannot change a misplaced quote error"
            `Quick test_multiline_lookahead;
          test_case "after a malformed multiline string" `Quick
            test_multiline_recovery;
          test_case "characters that need an escape" `Quick
            test_string_raw_characters;
          test_case "quotes from other languages" `Quick
            test_quotes_of_other_languages;
          test_case "columns count characters" `Quick
            test_columns_count_characters;
        ] );
      ( "characters",
        [
          test_case "literals" `Quick test_char_literals;
          test_case "escapes" `Quick test_char_escapes;
          test_case "escapes that do not exist" `Quick test_char_escape_errors;
          test_case "characters that need an escape" `Quick
            test_char_raw_characters;
          test_case "none and several" `Quick test_chars_of_none_or_several;
          test_case "characters of other languages" `Quick
            test_chars_of_other_languages;
        ] );
      ( "lists",
        [
          test_case "brackets and operators" `Quick test_list_tokens;
          test_case "spellings from other languages" `Quick test_list_spellings;
        ] );
      ( "comments and locations",
        [
          test_case "comments" `Quick test_comments;
          test_case "plain comments as written" `Quick test_kept_comments;
          test_case "plain comments and copies" `Quick test_comments_and_copies;
          test_case "doc comments" `Quick test_doc_comments;
          test_case "a doc comment has two hashes" `Quick
            test_doc_comments_have_two_hashes;
          test_case "a doc comment has a space after them" `Quick
            test_doc_comment_needs_a_space;
          test_case "where a doc comment is" `Quick test_doc_comment_locations;
          test_case "doc comments and copies" `Quick
            test_doc_comments_and_copies;
          test_case "non-ASCII character" `Quick test_non_ascii_character;
          test_case "byte spans" `Quick test_spans;
        ] );
    ]
