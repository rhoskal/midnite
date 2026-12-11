open Alcotest
open Frontend
open Semantics

let check_source source =
  match Parser.parse_program ~filename:"test.mn" source with
  | Error diagnostic -> fail ("parse error: " ^ diagnostic.message)
  | Ok program -> Type_checker.check program

let checked source =
  match check_source source with
  | Ok checked -> checked
  | Error diagnostic -> fail diagnostic.message

let diagnostic source =
  match check_source source with
  | Ok _ -> fail ("expected a type error for: " ^ source)
  | Error diagnostic -> diagnostic

(* [source] type checks and its [main] has type [expected]. *)
let accepts expected source () =
  check string source expected
    (Type_checker.string_of_ty (checked source).main_type)

(* [source] is rejected with [expected], written "line:column: message". *)
let rejects expected source () =
  let diagnostic = diagnostic source in
  check string source expected
    (Printf.sprintf "%d:%d: %s" diagnostic.location.position.line
       diagnostic.location.position.column diagnostic.message)

let hints expected source () =
  check (option string) source (Some expected) (diagnostic source).hint

let test_initialization_order () =
  let checked =
    checked
      "main : Int = total\n\
       total = base + helper()\n\
       fun helper() : Int = base * 2\n\
       unrelated = 1\n\
       base = 7"
  in
  let names declarations =
    List.map (fun decl -> (Ast.decl_name decl).node) declarations
  in
  (* [total] reaches [base] both directly and through [helper]. *)
  check (list string) "values"
    [ "base"; "total"; "main"; "unrelated" ]
    (names checked.values);
  check (list string) "functions" [ "helper" ] (names checked.functions)

let () =
  run "Type checker tests"
    [
      ( "operators",
        [
          test_case "int arithmetic" `Quick
            (accepts "Int" "main = 1 + 2 * 3 - 4");
          test_case "mod" `Quick (accepts "Int" "main = 7 mod 2");
          test_case "int division" `Quick (accepts "Int" "main = 7 div 2");
          test_case "int power" `Quick (accepts "Int" "main = 2 ^ 10");
          test_case "float arithmetic" `Quick
            (accepts "Float" "main = 1.5 +. 2.0 *. 3.0 -. 4.0 /. 2.0 ^. 2.0");
          test_case "negation" `Quick (accepts "Int" "main = -(1 + 2)");
          test_case "float negation" `Quick
            (accepts "Float" "x = 1.5\nmain = -.x");
          test_case "dotted minus on a float literal" `Quick
            (accepts "Float" "main = -.1.5");
          test_case "negative float literal" `Quick
            (accepts "Float" "main = -1.5");
          test_case "negative float literal in float arithmetic" `Quick
            (accepts "Float" "main = 2.0 *. -1.5 +. -0.5");
          test_case "negative float literal under a power" `Quick
            (accepts "Float" "main = -2.0 ^. 2.0");
          test_case "comparison of ints" `Quick (accepts "Bool" "main = 1 < 2");
          test_case "comparison of floats" `Quick
            (accepts "Bool" "main = 1.0 >= 2.0");
          test_case "equality of bools" `Quick
            (accepts "Bool" "main = True /= False");
          test_case "boolean operators" `Quick
            (accepts "Bool" "main = True and not False or True xor False");
          test_case "int operator on a bool" `Quick
            (rejects "1:12: `+` needs an Int on each side, but this is a Bool"
               "main = 1 + True");
          test_case "int operator on a float" `Quick
            (rejects "1:12: `+` needs an Int on each side, but this is a Float"
               "main = 1 + 2.5");
          test_case "float operator on an int" `Quick
            (rejects "1:15: `*.` needs a Float on each side, but this is an Int"
               "main = 1.5 *. 2");
          test_case "boolean operator on an int" `Quick
            (rejects "1:8: `and` needs a Bool on each side, but this is an Int"
               "main = 1 and True");
          test_case "not on an int" `Quick
            (rejects "1:12: `not` needs a Bool, but this is an Int"
               "main = not 1");
          test_case "minus on a float that is not a literal" `Quick
            (rejects "2:9: `-` needs an Int, but this is a Float"
               "x = 1.5\nmain = -x");
          test_case "minus on a parenthesized float" `Quick
            (rejects "1:9: `-` needs an Int, but this is a Float"
               "main = -(1.5)");
          test_case "float minus on an int" `Quick
            (rejects "1:10: `-.` needs a Float, but this is an Int" "main = -.1");
          test_case "equality across types" `Quick
            (rejects
               "1:13: `==` compares two values of the same type, but the left \
                side is an Int and the right side is a Bool"
               "main = 1 == True");
          test_case "ordering across types" `Quick
            (rejects
               "1:12: `<` compares two values of the same type, but the left \
                side is an Int and the right side is a Float"
               "main = 1 < 2.0");
          test_case "ordering of bools" `Quick
            (rejects "1:8: `<` compares numbers, but this is a Bool"
               "main = True < False");
          test_case "int division on floats" `Quick
            (rejects "1:8: `div` needs an Int on each side, but this is a Float"
               "main = 7.0 div 2.0");
          test_case "mod on floats" `Quick
            (rejects "1:8: `mod` needs an Int on each side, but this is a Float"
               "main = 7.5 mod 2.0");
          test_case "int power on a float" `Quick
            (rejects "1:8: `^` needs an Int on each side, but this is a Float"
               "main = 2.0 ^ 3");
          test_case "float power on an int" `Quick
            (rejects "1:15: `^.` needs a Float on each side, but this is an Int"
               "main = 2.0 ^. 3");
          test_case "float division on ints" `Quick
            (rejects "1:8: `/.` needs a Float on each side, but this is an Int"
               "main = 7 /. 2");
        ] );
      ( "hints",
        [
          test_case "points to the float operator" `Quick
            (hints "`+` works on Ints; use `+.` for Floats" "main = 1.5 + 2.5");
          test_case "points to the int operator and the float literal" `Quick
            (hints
               "`*.` works on Floats; use `*` for Ints, or write this number \
                as `2.0`"
               "main = 1.5 *. 2");
          test_case "points to the int operator and to_float" `Quick
            (hints
               "`*.` works on Floats; use `*` for Ints, or convert this Int \
                with `to_float(…)`"
               "n = 2\nmain = 1.5 *. n");
          test_case "points to float division" `Quick
            (hints "`div` works on Ints; use `/.` for Floats"
               "main = 7.0 div 2.0");
          test_case "points to int division" `Quick
            (hints
               "`/.` works on Floats; use `div` for Ints, or write this number \
                as `7.0`"
               "main = 7 /. 2");
          test_case "points to float power" `Quick
            (hints "`^` works on Ints; use `^.` for Floats" "main = 2.0 ^ 3");
          test_case "suggests float negation" `Quick
            (hints "use `-.` to negate a Float" "x = 1.5\nmain = -x");
          test_case "suggests int negation" `Quick
            (hints "use `-` to negate an Int, or write this number as `1.0`"
               "main = -.1");
          test_case "suggests to_float for an argument" `Quick
            (hints "convert this Int with `to_float(…)`"
               "fun half(x : Float) : Float = x /. 2.0\nn = 3\nmain = half(n)");
          test_case "suggests rounding for an annotation" `Quick
            (hints
               "convert this Float with `round(…)`, `floor(…)`, `ceiling(…)` \
                or `truncate(…)`"
               "main : Int = 7.0 /. 2.0");
          test_case "suggests rounding for a return value" `Quick
            (hints
               "convert this Float with `round(…)`, `floor(…)`, `ceiling(…)` \
                or `truncate(…)`"
               "fun f(x : Float) : Int = x\nmain = 1");
        ] );
      ( "built-in functions",
        [
          test_case "to_float" `Quick
            (accepts "Float" "main = to_float(7) /. 2.0");
          test_case "float to int" `Quick
            (accepts "Int"
               "main = round(2.5) + floor(2.5) + ceiling(2.5) + truncate(2.5)");
          test_case "do not disturb the order of top-level values" `Quick
            (accepts "Float" "main = to_float(total)\ntotal = round(2.5)");
          test_case "argument of the wrong type" `Quick
            (rejects
               "1:14: argument 1 of `round` must be a Float, but this is an Int"
               "main = round(2)");
          test_case "converting what is already a float" `Quick
            (hints "this is already a Float, so there is nothing to convert"
               "main = to_float(2.5)");
          test_case "converting what is already an int" `Quick
            (hints "this is already an Int, so there is nothing to convert"
               "main = round(2)");
          test_case "wrong number of arguments" `Quick
            (rejects "1:8: `round` takes 1 argument, but this call passes 2"
               "main = round(2.5, 1)");
          test_case "used as a value" `Quick
            (rejects
               "1:8: `round` is a function, and functions cannot be used as \
                values yet"
               "main = round");
          test_case "cannot be redefined" `Quick
            (rejects "1:5: `round` is already defined"
               "fun round(x : Float) : Int = 1\nmain = 1");
          test_case "cannot name a top-level value" `Quick
            (rejects "1:1: `ceiling` is already defined"
               "ceiling = 10\nmain = ceiling");
          test_case "cannot name a parameter" `Quick
            (rejects "1:7: `floor` is already defined"
               "fun f(floor : Int) : Int = floor\nmain = 1");
          test_case "cannot name a binding" `Quick
            (rejects "1:12: `truncate` is already defined"
               "main = let truncate = 1 in truncate");
          test_case "says that the name is built in" `Quick
            (hints
               "`round` is a built-in function, and a name cannot be redefined \
                while another definition of it is in scope"
               "fun round(x : Float) : Int = 1\nmain = 1");
        ] );
      ( "if",
        [
          test_case "branches of the same type" `Quick
            (accepts "Int" "main = if 1 < 2 then 3 else 4");
          test_case "condition must be a bool" `Quick
            (rejects
               "1:11: the condition of an `if` must be a Bool, but this is an \
                Int"
               "main = if 1 then 2 else 3");
          test_case "branches must agree" `Quick
            (rejects
               "1:28: both branches of an `if` must have the same type, but \
                the `then` branch is an Int and the `else` branch is a Bool"
               "main = if True then 1 else False");
        ] );
      ( "functions",
        [
          test_case "recursion" `Quick
            (accepts "Int"
               "fun factorial(n : Int) : Int =\n\
               \  if n <= 1 then 1 else n * factorial(n - 1)\n\
                main = factorial(5)");
          test_case "mutual recursion in any order" `Quick
            (accepts "Bool"
               "main = is_even(10)\n\
                fun is_even(n : Int) : Bool = if n == 0 then True else \
                is_odd(n - 1)\n\
                fun is_odd(n : Int) : Bool = if n == 0 then False else \
                is_even(n - 1)");
          test_case "no parameters" `Quick
            (accepts "Float" "fun half() : Float = 0.5\nmain = half()");
          test_case "too many arguments" `Quick
            (rejects "2:8: `f` takes 1 argument, but this call passes 2"
               "fun f(a : Int) : Int = a\nmain = f(1, 2)");
          test_case "too few arguments" `Quick
            (rejects "2:8: `f` takes 2 arguments, but this call passes 1"
               "fun f(a : Int, b : Int) : Int = a\nmain = f(1)");
          test_case "argument of the wrong type" `Quick
            (rejects
               "2:13: argument 2 of `f` must be a Bool, but this is an Int"
               "fun f(a : Int, b : Bool) : Int = a\nmain = f(1, 2)");
          test_case "body of the wrong type" `Quick
            (rejects
               "1:25: `f` is declared to return a Bool, but its body is an Int"
               "fun f(a : Int) : Bool = a\nmain = 1");
          test_case "unknown function" `Quick
            (rejects "1:8: there is no function named `f` in scope"
               "main = f(1)");
          test_case "calling a value" `Quick
            (rejects
               "2:8: `x` is an Int, not a function, so it cannot be called"
               "x = 1\nmain = x(2)");
          test_case "function used as a value" `Quick
            (rejects
               "2:8: `f` is a function, and functions cannot be used as values \
                yet"
               "fun f() : Int = 1\nmain = f");
          test_case "calling the result of a call" `Quick
            (rejects "2:8: only named functions can be called for now"
               "fun f() : Int = 1\nmain = f()()");
        ] );
      ( "names and types",
        [
          test_case "annotation that matches" `Quick
            (accepts "Bool" "main : Bool = 1 == 1");
          test_case "annotation that does not match" `Quick
            (rejects
               "1:15: `main` is annotated as a Bool, but its definition is an \
                Int"
               "main : Bool = 1");
          test_case "unknown value" `Quick
            (rejects "1:8: there is no value named `x` in scope" "main = x");
          test_case "unknown type" `Quick
            (rejects "1:11: there is no type named `Foo`"
               "fun f(x : Foo) : Int = 1\nmain = 1");
          test_case "unknown constructor" `Quick
            (rejects "1:8: there is no constructor named `Foo`" "main = Foo");
        ] );
      ( "let",
        [
          test_case "bindings see the ones above them" `Quick
            (accepts "Int" "main = let a = 1 b = a + 1 in a + b");
          test_case "binding with an annotation" `Quick
            (accepts "Float" "main = let half : Float = 1.0 /. 2.0 in half");
          test_case "local function can recurse and use its surroundings" `Quick
            (accepts "Int"
               "fun f(base : Int) : Int =\n\
               \  let\n\
               \    fun count(n : Int) : Int = if n == 0 then base else \
                count(n - 1)\n\
               \  in\n\
               \  count(3)\n\
                main = f(1)");
          test_case "sibling blocks can reuse a name" `Quick
            (accepts "Int" "main = (let x = 1 in x) + (let x = 2 in x)");
          test_case "binding used before it is defined" `Quick
            (rejects "1:16: there is no value named `b` in scope"
               "main = let a = b b = 1 in a");
          test_case "binding is not visible outside its block" `Quick
            (rejects "1:27: there is no value named `x` in scope"
               "main = (let x = 1 in x) + x");
        ] );
      ( "no shadowing",
        [
          test_case "two top-level definitions" `Quick
            (rejects "2:1: `a` is already defined" "a = 1\na = 2\nmain = a");
          test_case "function and value with one name" `Quick
            (rejects "2:5: `a` is already defined"
               "a = 1\nfun a() : Int = 2\nmain = 1");
          test_case "repeated parameter" `Quick
            (rejects "1:16: `a` is already defined"
               "fun f(a : Int, a : Int) : Int = a\nmain = 1");
          test_case "parameter named like a top-level value" `Quick
            (rejects "2:7: `x` is already defined"
               "x = 1\nfun f(x : Int) : Int = x\nmain = f(x)");
          test_case "binding named like a parameter" `Quick
            (rejects "1:28: `x` is already defined"
               "fun f(x : Int) : Int = let x = 1 in x\nmain = f(1)");
          test_case "binding named like an outer binding" `Quick
            (rejects "1:25: `x` is already defined"
               "main = let x = 1 in let x = 2 in x");
          test_case "says where the other definition is" `Quick
            (hints
               "`a` is also defined on line 1, and a name cannot be redefined \
                while another definition of it is in scope"
               "a = 1\na = 2\nmain = a");
        ] );
      ( "top-level values",
        [
          test_case "are ordered by what they need" `Quick
            test_initialization_order;
          test_case "functions may be mutually recursive" `Quick
            (accepts "Int" "fun f() : Int = g()\nfun g() : Int = f()\nmain = 1");
          test_case "value defined with itself" `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = a + 1\nmain = a");
          test_case "value defined with itself through a function" `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = f()\nfun f() : Int = a\nmain = a");
          test_case "values defined with each other" `Quick
            (rejects
               "1:1: these values are defined in terms of each other: `a`, `b`"
               "a = b\nb = a\nmain = a");
        ] );
      ( "main",
        [
          test_case "is required" `Quick
            (rejects "1:18: this file has no `main`" "fun f() : Int = 1");
          test_case "is required even in an empty file" `Quick
            (rejects "1:1: this file has no `main`" "");
          test_case "must be a value" `Quick
            (rejects "1:5: `main` must be a value, not a function"
               "fun main() : Int = 1");
        ] );
    ]
