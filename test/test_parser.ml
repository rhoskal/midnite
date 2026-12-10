open Alcotest
open Frontend

let test_basic () =
  let source = "42" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int Node"

let test_zero () =
  let source = "0" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Int n -> check int64 "value" 0L n
  | _ -> fail "Expected Int 0"

let test_addition () =
  let source = "1 + 2" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int l, Ast.Int r ->
          check int64 "lhs operand" 1L l;
          check int64 "rhs operand" 2L r
      | _ -> fail "Expected Int operands")
  | _ -> fail "Expected Add binary expression"

let test_left_associativity () =
  let source = "1 + 2 + 3" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 3L -> (
          match lhs.node with
          | Ast.Binary (Ast.Add, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 1L, Ast.Int 2L -> ()
              | _ -> fail "Expected lhs to be (1 + 2)")
          | _ -> fail "Expected lhs to be a binary expression")
      | _ -> fail "Expected rhs operand to be 3")
  | _ -> fail "Expected top-level Add binary expression"

let test_precedence () =
  let source = "2 * 3 + 4" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 4L -> (
          match lhs.node with
          | Ast.Binary (Ast.Mul, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 2L, Ast.Int 3L -> ()
              | _ -> fail "Expected lhs to be (2 * 3)")
          | _ -> fail "Expected lhs to be a multiplication")
      | _ -> fail "Expected rhs operand to be 4")
  | _ -> fail "Expected top-level Add expression"

let test_parentheses_override_precedence () =
  let source = "(2 + 3) * 4" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 4L -> (
          match lhs.node with
          | Ast.Binary (Ast.Add, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 2L, Ast.Int 3L -> ()
              | _ -> fail "Expected (2 + 3) inside parentheses")
          | _ -> fail "Expected lhs to be an addition")
      | _ -> fail "Expected rhs operand to be 4")
  | _ -> fail "Expected top-level multiplication"

let test_parentheses_single_value () =
  let source = "(42)" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int inside parentheses"

let test_nested_parentheses () =
  let source = "((1 + 2))" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int 1L, Ast.Int 2L -> ()
      | _ -> fail "Expected (1 + 2)")
  | _ -> fail "Expected addition expression"

let test_unary_minus_basic () =
  let source = "-5" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.UnaryMinus inner -> (
      match inner.node with
      | Ast.Int 5L -> ()
      | _ -> fail "Expected inner Int 5")
  | _ -> fail "Expected UnaryMinus"

let test_double_unary_minus () =
  let source = "--5" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.UnaryMinus inner -> (
      match inner.node with
      | Ast.UnaryMinus inner2 -> (
          match inner2.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected nested UnaryMinus")
  | _ -> fail "Expected UnaryMinus"

let test_unary_with_addition () =
  let source = "-5 + 3" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.UnaryMinus inner, Ast.Int 3L -> (
          match inner.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected (-5) + 3")
  | _ -> fail "Expected Add expression"

let test_unary_precedence () =
  let source = "-3 * 4" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.UnaryMinus inner, Ast.Int 4L -> (
          match inner.node with Ast.Int 3L -> () | _ -> fail "Expected Int 3")
      | _ -> fail "Expected (-3) * 4")
  | _ -> fail "Expected multiplication"

let test_unary_parentheses () =
  let source = "-(1 + 2)" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.UnaryMinus inner -> (
      match inner.node with
      | Ast.Binary (Ast.Add, l, r) -> (
          match (l.node, r.node) with
          | Ast.Int 1L, Ast.Int 2L -> ()
          | _ -> fail "Expected (1 + 2)")
      | _ -> fail "Expected addition inside unary")
  | _ -> fail "Expected UnaryMinus"

let test_multiple_unary () =
  let source = "-2 * -3" in
  let filename = "test.ml" in
  let lexer = Lexer.create source filename in
  let parser = Parser.create lexer in
  let expr = Parser.parse_expr parser in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.UnaryMinus l, Ast.UnaryMinus r -> (
          match (l.node, r.node) with
          | Ast.Int 2L, Ast.Int 3L -> ()
          | _ -> fail "Expected Ints inside unary")
      | _ -> fail "Expected unary operands")
  | _ -> fail "Expected multiplication"

let () =
  run "Parser tests"
    [
      ( "literals",
        [
          test_case "single integer" `Quick test_basic;
          test_case "0" `Quick test_zero;
        ] );
      ("binary operators", [ test_case "1 + 2" `Quick test_addition ]);
      ( "associativity",
        [ test_case "1 + 2 + 3 (lhs assoc)" `Quick test_left_associativity ] );
      ( "precedence",
        [ test_case "2 * 3 + 4 (precedence)" `Quick test_precedence ] );
      ( "parentheses",
        [
          test_case "parentheses override precedence" `Quick
            test_parentheses_override_precedence;
          test_case "parentheses around single value" `Quick
            test_parentheses_single_value;
          test_case "nested parentheses" `Quick test_nested_parentheses;
        ] );
      ( "unary minus",
        [
          test_case "basic unary" `Quick test_unary_minus_basic;
          test_case "double unary" `Quick test_double_unary_minus;
          test_case "unary with addition" `Quick test_unary_with_addition;
          test_case "unary precedence" `Quick test_unary_precedence;
          test_case "unary parentheses" `Quick test_unary_parentheses;
          test_case "multiple unary" `Quick test_multiple_unary;
        ] );
    ]
