open Alcotest
open Frontend

let parse source =
  match Parser.parse_expression ~filename:"test.mn" source with
  | Ok expr -> expr
  | Error diagnostic -> fail diagnostic.message

let test_basic () =
  let expr = parse "42" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int Node"

let test_zero () =
  let expr = parse "0" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 0L n
  | _ -> fail "Expected Int 0"

let test_addition () =
  let expr = parse "1 + 2" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int l, Ast.Int r ->
          check int64 "lhs operand" 1L l;
          check int64 "rhs operand" 2L r
      | _ -> fail "Expected Int operands")
  | _ -> fail "Expected Add binary expression"

let test_left_associativity () =
  let expr = parse "1 + 2 + 3" in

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
  let expr = parse "2 * 3 + 4" in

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
  let expr = parse "(2 + 3) * 4" in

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
  let expr = parse "(42)" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int inside parentheses"

let test_nested_parentheses () =
  let expr = parse "((1 + 2))" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int 1L, Ast.Int 2L -> ()
      | _ -> fail "Expected (1 + 2)")
  | _ -> fail "Expected addition expression"

let test_unary_minus_basic () =
  let expr = parse "-5" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Int 5L -> ()
      | _ -> fail "Expected inner Int 5")
  | _ -> fail "Expected UnaryMinus"

let test_double_unary_minus () =
  let expr = parse "--5" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Unary (Ast.Negate, inner2) -> (
          match inner2.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected nested UnaryMinus")
  | _ -> fail "Expected UnaryMinus"

let test_unary_with_addition () =
  let expr = parse "-5 + 3" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, inner), Ast.Int 3L -> (
          match inner.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected (-5) + 3")
  | _ -> fail "Expected Add expression"

let test_unary_precedence () =
  let expr = parse "-3 * 4" in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, inner), Ast.Int 4L -> (
          match inner.node with Ast.Int 3L -> () | _ -> fail "Expected Int 3")
      | _ -> fail "Expected (-3) * 4")
  | _ -> fail "Expected multiplication"

let test_unary_parentheses () =
  let expr = parse "-(1 + 2)" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Binary (Ast.Add, l, r) -> (
          match (l.node, r.node) with
          | Ast.Int 1L, Ast.Int 2L -> ()
          | _ -> fail "Expected (1 + 2)")
      | _ -> fail "Expected addition inside unary")
  | _ -> fail "Expected UnaryMinus"

let test_multiple_unary () =
  let expr = parse "-2 * -3" in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, l), Ast.Unary (Ast.Negate, r) -> (
          match (l.node, r.node) with
          | Ast.Int 2L, Ast.Int 3L -> ()
          | _ -> fail "Expected Ints inside unary")
      | _ -> fail "Expected unary operands")
  | _ -> fail "Expected multiplication"

(* The remaining tests compare against a compact prefix notation, which keeps
   the shape of a tree readable: [1 - 2 + 3] is [(+ (- 1 2) 3)]. *)

let rec show_type (annotation : Ast.type_expr) =
  match annotation.node with
  | Ast.TypeName name | Ast.TypeVariable name -> name
  | Ast.TypeFunction (params, result) ->
      Printf.sprintf "((%s) -> %s)"
        (String.concat ", " (List.map show_type params))
        (show_type result)

let rec show (expr : Ast.expr) =
  match expr.node with
  | Ast.Int n -> Int64.to_string n
  | Ast.Float f -> Printf.sprintf "%F" f
  | Ast.Var name | Ast.Constructor name -> name
  | Ast.Unary (op, operand) ->
      Printf.sprintf "(%s %s)" (Ast.unary_op_symbol op) (show operand)
  | Ast.Binary (op, left, right) ->
      Printf.sprintf "(%s %s %s)" (Ast.binary_op_symbol op) (show left)
        (show right)
  | Ast.Call (callee, arguments) ->
      Printf.sprintf "(call %s)"
        (String.concat " " (List.map show (callee :: arguments)))
  | Ast.If (condition, then_branch, else_branch) ->
      Printf.sprintf "(if %s %s %s)" (show condition) (show then_branch)
        (show else_branch)
  | Ast.Let (declarations, body) ->
      Printf.sprintf "(let [%s] %s)"
        (String.concat " " (List.map show_decl declarations))
        (show body)
  | Ast.Lambda (params, body) ->
      Printf.sprintf "(fn (%s) %s)" (show_params params) (show body)

and show_params (params : Ast.param list) =
  let param (param : Ast.param) =
    match param.annotation with
    | None -> param.name.node
    | Some annotation ->
        Printf.sprintf "%s : %s" param.name.node (show_type annotation)
  in
  String.concat ", " (List.map param params)

and show_decl (decl : Ast.decl) =
  match decl.node with
  | Ast.Value { name; annotation = None; body } ->
      Printf.sprintf "(%s = %s)" name.node (show body)
  | Ast.Value { name; annotation = Some annotation; body } ->
      Printf.sprintf "(%s : %s = %s)" name.node (show_type annotation)
        (show body)
  | Ast.Function { name; params; return_type; body } ->
      Printf.sprintf "(fun %s (%s)%s = %s)" name.node (show_params params)
        (match return_type with
        | None -> ""
        | Some return_type -> " : " ^ show_type return_type)
        (show body)

let parses_as expected source () =
  check string source expected (show (parse source))

let program source =
  match Parser.parse_program ~filename:"test.mn" source with
  | Ok program -> String.concat " " (List.map show_decl program.declarations)
  | Error diagnostic -> fail diagnostic.message

let program_parses_as expected source () =
  check string source expected (program source)

(* The diagnostic for [source] parsed as a whole file: "line:column: message". *)
let program_error source =
  match Parser.parse_program ~filename:"test.mn" source with
  | Ok _ -> fail ("expected a parse error for: " ^ source)
  | Error diagnostic ->
      Printf.sprintf "%d:%d: %s" diagnostic.location.position.line
        diagnostic.location.position.column diagnostic.message

let fails_with expected source () =
  check string source expected (program_error source)

(* The hint of the diagnostic for [source] parsed as a whole file. *)
let hints expected source () =
  match Parser.parse_program ~filename:"test.mn" source with
  | Ok _ -> fail ("expected a parse error for: " ^ source)
  | Error diagnostic ->
      check (option string) source (Some expected) diagnostic.hint

let test_expression_must_end () =
  match Parser.parse_expression ~filename:"test.mn" "1 2" with
  | Ok _ -> fail "trailing input was accepted"
  | Error diagnostic ->
      check string "message"
        "expected the end of the expression, but found the number `2`"
        diagnostic.message

let test_locations () =
  let expr = parse "f(1) + (2 * 3)" in
  check (pair int int) "whole expression" (0, 14)
    (expr.location.span.start, expr.location.span.stop);
  match expr.node with
  | Ast.Binary (_, call, product) ->
      check (pair int int) "call" (0, 4)
        (call.location.span.start, call.location.span.stop);
      (* Parentheses leave no node, but the location covers them. *)
      check (pair int int) "parenthesized" (7, 14)
        (product.location.span.start, product.location.span.stop)
  | _ -> fail "expected a binary expression"

let test_fn_location () =
  let expr = parse "f(fn (x) -> x + 1, 2)" in
  match expr.node with
  | Ast.Call (_, [ lambda; _ ]) ->
      (* From the keyword to the end of the body. *)
      check (pair int int) "fn" (2, 17)
        (lambda.location.span.start, lambda.location.span.stop)
  | _ -> fail "expected a call with two arguments"

let test_hint_for_missing_operator () =
  match
    Parser.parse_program ~filename:"test.mn" "main = let total = a b in total"
  with
  | Ok _ -> fail "expected a parse error"
  | Error diagnostic ->
      check int "points at the stray name" 22
        diagnostic.location.position.column;
      check (option string) "hint"
        (Some
           "if `b` was meant to continue the expression before it, an operator \
            or `,` is missing")
        diagnostic.hint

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
      ( "operator precedence",
        [
          test_case "or is loosest" `Quick
            (parses_as "(or a (xor b (and c d)))" "a or b xor c and d");
          test_case "not sits between and and comparison" `Quick
            (parses_as "(and (not (== a b)) c)" "not a == b and c");
          test_case "comparison is looser than arithmetic" `Quick
            (parses_as "(<= (+ a 1) (* b 2))" "a + 1 <= b * 2");
          test_case "mod binds like multiplication" `Quick
            (parses_as "(== (+ a (mod b 2)) 0)" "a + b mod 2 == 0");
          test_case "float operators mirror the int ones" `Quick
            (parses_as "(-. (+. a (*. b c)) (/. d e))" "a +. b *. c -. d /. e");
          test_case "power is right-associative" `Quick
            (parses_as "(^ a (^ b c))" "a ^ b ^ c");
          test_case "float power is right-associative" `Quick
            (parses_as "(^. a (^. b c))" "a ^. b ^. c");
          test_case "power binds tighter than negation" `Quick
            (parses_as "(- (^ a b))" "-a ^ b");
          test_case "float power binds tighter than negation" `Quick
            (parses_as "(-. (^. a b))" "-.a ^. b");
          test_case "power binds tighter than multiplication" `Quick
            (parses_as "(* a (^ b 2))" "a * b ^ 2");
          test_case "negation in an exponent" `Quick
            (parses_as "(*. (^. a (-. b)) c)" "a ^. -.b *. c");
          test_case "subtraction is left-associative" `Quick
            (parses_as "(- (- a b) c)" "a - b - c");
          test_case "division and multiplication share a level" `Quick
            (parses_as "(* (div a b) c)" "a div b * c");
          test_case "div and mod group from the left" `Quick
            (parses_as "(mod (div a b) c)" "a div b mod c");
          test_case "parentheses allow comparing comparisons" `Quick
            (parses_as "(== (< a b) (< c d))" "(a < b) == (c < d)");
        ] );
      ( "negative float literals",
        [
          test_case "minus on a float literal negates a float" `Quick
            (parses_as "(-. 1.5)" "-1.5");
          test_case "the dotted minus still works on a literal" `Quick
            (parses_as "(-. 1.5)" "-.1.5");
          test_case "space after the minus makes no difference" `Quick
            (parses_as "(-. 1.5)" "- 1.5");
          test_case "minus on an int literal negates an int" `Quick
            (parses_as "(- 1)" "-1");
          test_case "minus on a name negates an int" `Quick
            (parses_as "(- x)" "-x");
          test_case "minus on a parenthesized float negates an int" `Quick
            (parses_as "(- 1.5)" "-(1.5)");
          test_case "as an operand" `Quick
            (parses_as "(*. a (-. 1.5))" "a *. -1.5");
          test_case "as an argument" `Quick
            (parses_as "(call f (-. 1.5) (- 2))" "f(-1.5, -2)");
          test_case "the minus still covers a power" `Quick
            (parses_as "(-. (^. 2. 2.))" "-2.0 ^. 2.0");
          test_case "binary minus is unaffected" `Quick
            (parses_as "(- a 1.5)" "a - 1.5");
        ] );
      ( "calls",
        [
          test_case "no arguments" `Quick (parses_as "(call f)" "f()");
          test_case "several arguments" `Quick
            (parses_as "(call f 1 (+ x 2) (call g y))" "f(1, x + 2, g(y))");
          test_case "a call binds tighter than any operator" `Quick
            (parses_as "(- (- (call f x)) (^ (call g y) 2))" "-f(x) - g(y) ^ 2");
          test_case "a call result can be called" `Quick
            (parses_as "(call (call f 1) 2)" "f(1)(2)");
        ] );
      ( "if and let",
        [
          test_case "if" `Quick
            (parses_as "(if (< a b) a b)" "if a < b then a else b");
          test_case "else extends as far as it can" `Quick
            (parses_as "(if c 1 (+ 2 3))" "if c then 1 else 2 + 3");
          test_case "else if chains" `Quick
            (parses_as "(if a 1 (if b 2 3))"
               "if a then 1 else if b then 2 else 3");
          test_case "if as an operand" `Quick
            (parses_as "(+ 1 (if c 2 3))" "1 + if c then 2 else 3");
          test_case "let with one binding" `Quick
            (parses_as "(let [(x = 1)] (+ x 1))" "let x = 1 in x + 1");
          test_case "let with several bindings needs no separators" `Quick
            (parses_as "(let [(a = (call f x)) (b : Int = (* a 2))] (+ a b))"
               "let a = f(x) b : Int = a * 2 in a + b");
          test_case "let with a local function without annotations" `Quick
            (parses_as "(let [(fun twice (n) = (+ n n))] (call twice 2))"
               "let fun twice(n) = n + n in twice(2)");
          test_case "let with a local function" `Quick
            (parses_as
               "(let [(fun twice (n : Int) : Int = (+ n n)) (t = (call twice \
                2))] t)"
               "let fun twice(n : Int) : Int = n + n t = twice(2) in t");
          test_case "nested let" `Quick
            (parses_as "(let [(x = (let [(y = 1)] y))] x)"
               "let x = let y = 1 in y in x");
        ] );
      ( "anonymous functions",
        [
          test_case "one parameter" `Quick
            (parses_as "(fn (x) (* x 2))" "fn (x) -> x * 2");
          test_case "annotated parameters" `Quick
            (parses_as "(fn (a : Int, b : Int) (+ a b))"
               "fn (a : Int, b : Int) -> a + b");
          test_case "annotations are optional one by one" `Quick
            (parses_as "(fn (a : Int, b) (+ a b))" "fn (a : Int, b) -> a + b");
          test_case "no parameters" `Quick
            (parses_as "(fn () 42)" "fn () -> 42");
          test_case "a parameter that is a function" `Quick
            (parses_as "(fn (f : ((Int) -> Int)) (call f 1))"
               "fn (f : (Int) -> Int) -> f(1)");
          test_case "the body extends as far as it can" `Quick
            (parses_as "(fn (x) (== (+ x 1) (* y 2)))"
               "fn (x) -> x + 1 == y * 2");
          test_case "a call after the body belongs to the body" `Quick
            (parses_as "(fn (x) (call x 1))" "fn (x) -> x(1)");
          test_case "called on the spot when parenthesized" `Quick
            (parses_as "(call (fn (x) x) 1)" "(fn (x) -> x)(1)");
          test_case "as an argument, the body stops at the comma" `Quick
            (parses_as "(call twice (fn (x) (* x 2)) 5)"
               "twice(fn (x) -> x * 2, 5)");
          test_case "returning an fn" `Quick
            (parses_as "(fn (a) (fn (b) (+ a b)))" "fn (a) -> fn (b) -> a + b");
          test_case "in both branches of an if" `Quick
            (parses_as "(if c (fn (x) x) (fn (x) (+ x 1)))"
               "if c then fn (x) -> x else fn (x) -> x + 1");
          test_case "a minus right after the arrow" `Quick
            (parses_as "(fn (x) (- x))" "fn (x) ->-x");
        ] );
      ( "function types",
        [
          test_case "as a parameter and as a return type" `Quick
            (program_parses_as
               "(fun twice (f : ((Int) -> Int), x : Int) : Int = (call f (call \
                f x))) (fun adder (n : Int) : ((Int) -> Int) = (fn (x) (+ x \
                n)))"
               "fun twice(f : (Int) -> Int, x : Int) : Int = f(f(x))\n\
                fun adder(n : Int) : (Int) -> Int = fn (x) -> x + n");
          test_case "several parameters, and none" `Quick
            (program_parses_as
               "(f : ((Int, Float) -> Bool) = g) (h : (() -> Int) = k)"
               "f : (Int, Float) -> Bool = g\nh : () -> Int = k");
          test_case "the arrow groups to the right" `Quick
            (program_parses_as "(f : ((Int) -> ((Int) -> Int)) = g)"
               "f : (Int) -> (Int) -> Int = g");
          test_case "a function that takes a function" `Quick
            (program_parses_as "(f : ((((Int) -> Int), Int) -> Int) = g)"
               "f : ((Int) -> Int, Int) -> Int = g");
        ] );
      ( "type variables",
        [
          test_case "in the signature of a fun" `Quick
            (program_parses_as
               "(fun apply (f : ((a) -> b), x : a) : b = (call f x))"
               "fun apply(f : (a) -> b, x : a) : b = f(x)");
          test_case "with longer names" `Quick
            (program_parses_as
               "(fun first (x : left_side, y : other2) : left_side = x)"
               "fun first(x : left_side, y : other2) : left_side = x");
          test_case "on an fn parameter and on a value" `Quick
            (parses_as "(let [(y : a = x)] (fn (z : a) z))"
               "let y : a = x in fn (z : a) -> z");
          test_case "a lowercase name is a variable, whatever it spells" `Quick
            (program_parses_as "(fun f (x : int) = x)" "fun f(x : int) = x");
        ] );
      ( "declarations",
        [
          test_case "function" `Quick
            (program_parses_as "(fun add (x : Int, y : Int) : Int = (+ x y))"
               "fun add(x : Int, y : Int) : Int = x + y");
          test_case "function without parameters" `Quick
            (program_parses_as "(fun one () : Int = 1)" "fun one() : Int = 1");
          test_case "function without annotations" `Quick
            (program_parses_as "(fun add (x, y) = (+ x y))"
               "fun add(x, y) = x + y");
          test_case "function without parameters or annotations" `Quick
            (program_parses_as "(fun one () = 1)" "fun one() = 1");
          test_case "annotations are optional one by one" `Quick
            (program_parses_as
               "(fun f (a : Int, b) = a) (fun g (a, b) : Int = a) (fun h (a, b \
                : Bool) = b)"
               "fun f(a : Int, b) = a\n\
                fun g(a, b) : Int = a\n\
                fun h(a, b : Bool) = b");
          test_case "a body that starts on the next line" `Quick
            (program_parses_as "(fun f (x) = (call g x)) (main = (call f 1))"
               "fun f(x) =\n  g(x)\nmain = f(1)");
          test_case "value with and without annotation" `Quick
            (program_parses_as "(a = 1) (b : Bool = True)"
               "a = 1 b : Bool = True");
          test_case "declarations need no separators" `Quick
            (program_parses_as
               "(fun f (n : Int) : Int = (call g n)) (fun g (n : Int) : Int = \
                n) (main = (call f 1))"
               "fun f(n : Int) : Int = g(n)\n\
                fun g(n : Int) : Int = n\n\
                main = f(1)");
          test_case "comments and blank lines are ignored" `Quick
            (program_parses_as "(main = 1)" "# leading\n\nmain = 1 # trailing\n");
          test_case "empty file" `Quick (program_parses_as "" "");
        ] );
      ( "errors",
        [
          test_case "an expression must end" `Quick test_expression_must_end;
          test_case "chained comparison" `Quick
            (fails_with "1:14: `<` cannot be chained onto another comparison"
               "main = 1 < 2 < 3");
          test_case "chained equality" `Quick
            (fails_with "1:15: `==` cannot be chained onto another comparison"
               "main = a == b == c");
          test_case "missing else" `Quick
            (fails_with "1:22: expected `else`, but found the end of the file"
               "main = if c then 1   ");
          test_case "missing then" `Quick
            (fails_with
               "1:13: expected `then` after the condition of this `if`, but \
                found the number `1`"
               "main = if c 1 else 2");
          test_case "unclosed parenthesis" `Quick
            (fails_with
               "1:14: expected `)` to close this `(`, but found the end of the \
                file"
               "main = (1 + 2");
          test_case "missing operand" `Quick
            (fails_with "1:12: expected an expression, but found `)`"
               "main = (1 +)");
          test_case "unclosed argument list" `Quick
            (fails_with
               "1:12: expected `,` or `)` in this argument list, but found the \
                number `2`"
               "main = f(1 2)");
          test_case "let without bindings" `Quick
            (fails_with "1:12: this `let` block has no bindings"
               "main = let in 1");
          test_case "let without in" `Quick
            (fails_with
               "1:18: expected a binding or `in`, but found the number `2`"
               "main = let x = 1 2");
          test_case "function without fun" `Quick
            (fails_with
               "1:1: `square(` looks like the start of a function, but \
                functions are declared with `fun`"
               "square(n : Int) : Int = n * n");
          test_case "function without `=`" `Quick
            (fails_with
               "1:10: expected `=` before the body of `f`, but found the name \
                `x`"
               "fun f(x) x");
          test_case "return type after an arrow" `Quick
            (fails_with
               "1:16: expected `=` before the body of `f`, but found `->`"
               "fun f(x : Int) -> Int = x");
          test_case "return type after an arrow is pointed to the colon" `Quick
            (hints
               "a return type is written after `:`, as in `fun f(…) : Int = …`"
               "fun f(x : Int) -> Int = x");
          test_case "fat arrow before the body" `Quick
            (fails_with
               "1:10: expected `=` before the body of `f`, but found `=>`"
               "fun f(x) => x");
          test_case "fat arrow before the body, after a return type" `Quick
            (fails_with
               "1:16: expected `=` before the body of `f`, but found `=>`"
               "fun f(x) : Int => x");
          test_case "fat arrow before the body is pointed to `=`" `Quick
            (hints "the body of a `fun` follows `=`, as in `fun f(…) = …`"
               "fun f(x) => x");
          test_case "an arrow after a return type gets no such hint" `Quick
            (fails_with
               "1:18: the parameters of a function type go in parentheses"
               "fun f(x : Int) : Int -> Int = x");
          test_case "underscore as a type" `Quick
            (fails_with "1:11: expected a type, but found the name `_`"
               "fun f(x : _) = x");
          test_case "underscore as a type is told to leave it out" `Quick
            (hints
               "a type variable starts with a lowercase letter, as in `a`; to \
                have a type inferred, leave the annotation out"
               "fun f(x : _rest) = x");
          test_case "fun without a name" `Quick
            (fails_with "1:5: expected a function name after `fun`"
               "fun (x : Int) : Int = x");
          test_case "top-level let" `Quick
            (fails_with "1:1: top-level values are written without `let`"
               "let main = 1");
          test_case "expression at the top level" `Quick
            (fails_with "1:1: expected a declaration, but found the number `1`"
               "1 + 2");
          test_case "value that is only an fn" `Quick
            (fails_with
               "1:1: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "double = fn (x) -> x * 2");
          test_case "value that is only an fn, annotated" `Quick
            (fails_with
               "1:1: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "double : (Int) -> Int = fn (x) -> x * 2");
          test_case "binding that is only an fn, in parentheses" `Quick
            (fails_with
               "1:12: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "main = let double = (fn (x) -> x * 2) in double(1)");
          test_case "value that is only an fn gets the fun to write" `Quick
            (hints "write `fun double(…) : Type = …`" "double = fn (x) -> x * 2");
          test_case "fn without parentheses" `Quick
            (fails_with
               "1:13: the parameters of an anonymous function go in parentheses"
               "main = f(fn x -> x)");
          test_case "fn without parentheses gets them in the hint" `Quick
            (hints "write `fn (x) -> …`" "main = f(fn x -> x)");
          test_case "fn without parameters" `Quick
            (fails_with "1:13: expected `(` after `fn`, but found `->`"
               "main = f(fn -> 1)");
          test_case "fn parameter that is not a name" `Quick
            (fails_with
               "1:14: expected a parameter name, but found the number `1`"
               "main = f(fn (1) -> 1)");
          test_case "fn without an arrow" `Quick
            (fails_with
               "1:17: expected `->` after the parameters of this `fn`, but \
                found the name `x`"
               "main = f(fn (x) x)");
          test_case "fn with a return type" `Quick
            (fails_with "1:17: an anonymous function takes no return type"
               "main = f(fn (x) : Int -> x)");
          test_case "fn with a return type is pointed to fun" `Quick
            (hints
               "the body decides what it returns; to state the type, declare \
                the function with `fun`"
               "main = f(fn (x) : Int -> x)");
          test_case "fn with a fat arrow" `Quick
            (fails_with
               "1:17: `=>` is not an arrow in Midnite; write `->` instead"
               "main = f(fn (x) => x)");
          test_case "backslash function" `Quick
            (fails_with
               "1:10: `\\` is not the start of a function in Midnite; write \
                `fn (x) -> …` instead"
               "main = f(\\x -> x)");
          test_case "fun inside an expression" `Quick
            (fails_with
               "1:10: `fun` declares a named function, so it cannot appear \
                inside an expression"
               "main = f(fun (x) -> x)");
          test_case "anonymous fun is pointed to fn" `Quick
            (hints "anonymous functions are written with `fn`, not `fun`"
               "main = f(fun (x) -> x)");
          test_case "named fun in an expression is pointed to let" `Quick
            (hints
               "to define a local helper, put the `fun` inside a `let … in` \
                block"
               "main = 1 + fun one() : Int = 1");
          test_case "parenthesized type on its own" `Quick
            (fails_with
               "1:5: parentheses in a type are only for the parameters of a \
                function, so `->` has to follow them"
               "x : (Int) = 1");
          test_case "parenthesized type on its own can drop them" `Quick
            (hints
               "write the type without parentheses, or finish the function \
                type, as in `(Int) -> Int`"
               "x : (Int) = 1");
          test_case "several parenthesized types are not a tuple" `Quick
            (hints
               "finish the function type, as in `(Int, Float) -> Bool`; there \
                are no tuple types yet"
               "x : (Int, Float) = 1");
          test_case "empty parentheses are not a type" `Quick
            (hints
               "a function that takes nothing is written with a result, as in \
                `() -> Int`"
               "x : () = 1");
          test_case "function type without parentheses" `Quick
            (fails_with
               "1:11: the parameters of a function type go in parentheses"
               "fun f(g : Int -> Int) : Int = g(1)");
          test_case "function type without parentheses gets them in the hint"
            `Quick
            (hints "write `(Int) -> …`" "fun f(g : Int -> Int) : Int = g(1)");
          test_case "function type from a type variable, without parentheses"
            `Quick
            (fails_with
               "1:11: the parameters of a function type go in parentheses"
               "fun f(g : a -> a) = g");
          test_case "type variable without parentheses gets them in the hint"
            `Quick
            (hints "write `(a) -> …`" "fun f(g : a -> a) = g");
          test_case "returned function type without parentheses" `Quick
            (fails_with
               "1:20: the parameters of a function type go in parentheses"
               "fun f(g : (Int) -> Int -> Int) : Int = 1");
          test_case "unclosed parameter types" `Quick
            (fails_with
               "1:15: expected `,` or `)` in this list of parameter types, but \
                found `=`"
               "x : (Int, Int = 1");
          test_case "lexer errors are reported where they occur" `Quick
            (fails_with "2:3: unexpected character `@`" "main = 1 +\n  @ 2");
          test_case "plain division" `Quick
            (fails_with
               "1:10: `/` is not an operator in Midnite; write `div` to divide \
                Ints or `/.` to divide Floats"
               "main = 7 / 2");
          test_case "double-star power" `Quick
            (fails_with
               "1:12: `**` is not an operator in Midnite; write `^` for Int \
                powers or `^.` for Float powers"
               "main = 2.0 ** 3.0");
          test_case "missing operator gets a hint" `Quick
            test_hint_for_missing_operator;
        ] );
      ( "locations",
        [
          test_case "spans cover the whole node" `Quick test_locations;
          test_case "an fn runs to the end of its body" `Quick test_fn_location;
        ] );
    ]
