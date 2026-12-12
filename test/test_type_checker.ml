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

(* The names of the top-level values of [source], in the order they are
   computed. *)
let value_order source =
  List.map
    (fun decl -> (Ast.decl_name decl).node)
    (checked source).Type_checker.values

let orders expected source () =
  check (list string) source expected (value_order source)

let twice = "fun twice(f : (Int) -> Int, x : Int) : Int = f(f(x))\n"
let adder = "fun adder(n : Int) : (Int) -> Int = fn (x) -> x + n\n"
let square = "fun square(n : Int) : Int = n * n\n"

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
          test_case "passed as a value" `Quick
            (accepts "Int"
               "fun convert(f : (Float) -> Int, x : Float) : Int = f(x)\n\
                main = convert(round, 2.5) + convert(floor, 2.5)");
          test_case "bound to a name" `Quick
            (accepts "Float" "widen = to_float\nmain = widen(2)");
          test_case "passed where another function type is needed" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> Float`"
               (twice ^ "main = twice(to_float, 2)"));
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
          test_case "calling the result of a call that is not a function" `Quick
            (rejects
               "2:8: this is an Int, not a function, so it cannot be called"
               "fun f() : Int = 1\nmain = f()()");
        ] );
      ( "functions as values",
        [
          test_case "passed, returned and written in place" `Quick
            (accepts "Int"
               (twice ^ adder ^ square
              ^ "main : Int =\n\
                \  twice(adder(3), 10) + twice(square, 2) + twice(fn (x) -> x \
                 * 2, 5)"));
          test_case "a returned function can be called at once" `Quick
            (accepts "Int" (adder ^ "main = adder(3)(10)"));
          test_case "bound to a top-level value" `Quick
            (accepts "Int"
               (adder ^ "add_three = adder(3)\nmain = add_three(10)"));
          test_case "bound in a let block" `Quick
            (accepts "Int"
               (adder ^ "main = let add_three = adder(3) in add_three(10)"));
          test_case "a local fun is a value too" `Quick
            (accepts "Int"
               (twice
              ^ "fun start(n : Int) : Int =\n\
                \  let fun step(x : Int) : Int = x + n in twice(step, n)\n\
                 main = start(1)"));
          test_case "chosen by an if" `Quick
            (accepts "Int"
               (adder ^ square
              ^ "main = (if 1 < 2 then square else adder(1))(5)"));
          test_case "a function that takes a function and returns one" `Quick
            (accepts "Int"
               "fun compose(f : (Int) -> Int, g : (Int) -> Int) : (Int) -> Int =\n\
               \  fn (x) -> f(g(x))\n\
                fun inc(n : Int) : Int = n + 1\n\
                main = compose(inc, inc)(1)");
          test_case "several parameters and none" `Quick
            (accepts "Bool"
               "fun both(f : (Int, Float) -> Bool, g : () -> Bool) : Bool =\n\
               \  f(1, 2.0) and g()\n\
                fun check(n : Int, x : Float) : Bool = to_float(n) < x\n\
                fun yes() : Bool = True\n\
                main = both(check, yes)");
          test_case "a function that returns a function that returns one" `Quick
            (accepts "Int"
               "fun add(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (c) -> a + b + c\n\
                main = add(1)(2)(3)");
          test_case "a function of another type" `Quick
            (rejects
               "3:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> Bool`"
               (twice ^ "fun even(n : Int) : Bool = n mod 2 == 0\n"
              ^ "main = twice(even, 2)"));
          test_case "a function with other parameters" `Quick
            (rejects
               "3:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int, Int) -> Int`"
               (twice ^ "fun add(a : Int, b : Int) : Int = a + b\n"
              ^ "main = twice(add, 2)"));
          test_case "a value that is not a function" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is an Int"
               (twice ^ "main = twice(1, 2)"));
          test_case "a function where a number is needed" `Quick
            (rejects
               "2:12: `+` needs an Int on each side, but this is a function of \
                type `(Int) -> Int`"
               (square ^ "main = 1 + square"));
          test_case "returning something that is not the declared function"
            `Quick
            (rejects
               "1:37: `adder` is declared to return a function of type `(Int) \
                -> Int`, but its body is an Int"
               "fun adder(n : Int) : (Int) -> Int = n\nmain = 1");
          test_case "annotation that does not match" `Quick
            (rejects
               "2:23: `op` is annotated as a function of type `(Float) -> \
                Int`, but its definition is a function of type `(Int) -> Int`"
               (square
              ^ "op : (Float) -> Int = if True then square else square\n"
              ^ "main = 1"));
          test_case "branches of different function types" `Quick
            (rejects
               "2:34: both branches of an `if` must have the same type, but \
                the `then` branch is a function of type `(Int) -> Int` and the \
                `else` branch is a function of type `(Float) -> Int`"
               (square ^ "main = (if True then square else round)(1)"));
          test_case "unknown type inside a function type" `Quick
            (rejects "1:20: there is no type named `Foo`"
               "fun f(g : (Int) -> Foo) : Int = 1\nmain = 1");
          test_case "too many arguments for an unnamed function" `Quick
            (rejects
               "2:8: this function takes 1 argument, but this call passes 2"
               (adder ^ "main = adder(3)(1, 2)"));
          test_case "wrong argument for an unnamed function" `Quick
            (rejects
               "2:17: argument 1 of this function must be an Int, but this is \
                a Bool"
               (adder ^ "main = adder(3)(True)"));
          test_case "calling a parameter that is not a function" `Quick
            (rejects
               "1:24: `x` is an Int, not a function, so it cannot be called"
               "fun f(x : Int) : Int = x(1)\nmain = f(1)");
          test_case "calling a parenthesized value" `Quick
            (rejects
               "1:8: this is an Int, not a function, so it cannot be called"
               "main = (1 + 2)(3)");
        ] );
      ( "anonymous functions",
        [
          test_case "parameter types from the function that is called" `Quick
            (accepts "Int" (twice ^ "main = twice(fn (x) -> x * 2, 5)"));
          test_case "parameter types from the declared return type" `Quick
            (accepts "Int" (adder ^ "main = adder(1)(2)"));
          test_case "parameter types from an annotation, through an if" `Quick
            (accepts "Int"
               (square
              ^ "op : (Int) -> Int = if True then fn (x) -> x + 1 else square\n\
                 main = op(1)"));
          test_case "parameter types through a let" `Quick
            (accepts "Int"
               "fun scaled(k : Int) : (Int) -> Int =\n\
               \  let double = k * 2 in fn (x) -> x * double\n\
                main = scaled(2)(3)");
          test_case "parameter types through an enclosing fn" `Quick
            (accepts "Int"
               "fun add(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (c) -> a + b + c\n\
                main = add(1)(2)(3)");
          test_case "annotated parameters need no context" `Quick
            (accepts "Int" "main = (fn (x : Int) -> x + 1)(5)");
          test_case "annotations are optional one by one" `Quick
            (accepts "Int"
               "fun fold(f : (Int, Int) -> Int) : Int = f(1, 2)\n\
                main = fold(fn (a : Int, b) -> a + b)");
          test_case "no parameters" `Quick
            (accepts "Int"
               "fun force(f : () -> Int) : Int = f()\nmain = force(fn () -> 42)");
          test_case "the body can use its surroundings" `Quick
            (accepts "Int"
               (twice
              ^ "base = 10\n\
                 fun start(n : Int) : Int =\n\
                \  let k = n + 1 in twice(fn (y) -> y + n + k + base, 0)\n\
                 main = start(1)"));
          test_case "the body can hold a let" `Quick
            (accepts "Int"
               (twice ^ "main = twice(fn (x) -> let y = x + 1 in y * 2, 5)"));
          test_case "parameter with nothing to say its type" `Quick
            (rejects "1:13: the parameter `x` needs a type"
               "main = (fn (x) -> x + 1)(5)");
          test_case "parameter with nothing to say its type gets a hint" `Quick
            (hints
               "nothing around this `fn` says what `x` is; write `x : Int`, \
                for example"
               "main = (fn (x) -> x + 1)(5)");
          test_case "an unannotated value says nothing" `Quick
            (rejects "1:22: the parameter `x` needs a type"
               "f = if True then fn (x) -> x else fn (x) -> x\nmain = f(1)");
          test_case "one branch of an if says nothing to the other" `Quick
            (rejects "2:34: the parameter `x` needs a type"
               (square ^ "f = if True then square else fn (x) -> x\nmain = f(1)"));
          test_case "annotation that disagrees with the context" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Float) -> Float`"
               (twice ^ "main = twice(fn (x : Float) -> x, 5)"));
          test_case "body of the wrong type" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> Bool`"
               (twice ^ "main = twice(fn (x) -> x == 1, 5)"));
          test_case "annotated parameters, but too many" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int, Int) -> Int`"
               (twice ^ "main = twice(fn (a : Int, b : Int) -> a + b, 5)"));
          test_case "unannotated parameters, but too many" `Quick
            (rejects
               "2:14: this function takes 2 parameters, but a function of type \
                `(Int) -> Int` is expected here"
               (twice ^ "main = twice(fn (a, b) -> a, 5)"));
          test_case "an fn where something else is expected" `Quick
            (rejects "2:27: this is a function, but an Int is expected here"
               (twice ^ "main = twice(fn (a) -> a, fn (b) -> b)"));
          test_case "a type error inside the body" `Quick
            (rejects "2:28: `+` needs an Int on each side, but this is a Bool"
               (twice ^ "main = twice(fn (x) -> x + True, 5)"));
        ] );
      ( "comparing functions",
        [
          test_case "equality" `Quick
            (rejects
               "2:8: `==` cannot compare functions, but this is a function of \
                type `(Int) -> Int`"
               (square ^ "main = square == square"));
          test_case "inequality, with the function on the right" `Quick
            (rejects
               "2:13: `/=` cannot compare functions, but this is a function of \
                type `(Int) -> Int`"
               (square ^ "main = 1 /= square"));
          test_case "equality of anonymous functions" `Quick
            (rejects
               "1:8: `==` cannot compare functions, but this is a function of \
                type `(Int) -> Int`"
               "main = (fn (x : Int) -> x) == (fn (x : Int) -> x)");
          test_case "says to compare what they return" `Quick
            (hints
               "two functions cannot be tested for being the same; to compare \
                what a function returns, call it first"
               (square ^ "main = square == square"));
          test_case "ordering" `Quick
            (rejects
               "2:8: `<` compares numbers, but this is a function of type \
                `(Int) -> Int`"
               (square ^ "main = square < square"));
          test_case "what functions return can be compared" `Quick
            (accepts "Bool" (square ^ "main = square(2) == square(-2)"));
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
          test_case "fn parameter named like an enclosing parameter" `Quick
            (rejects "1:29: `x` is already defined"
               "fun f(x : Int) : Int = (fn (x : Int) -> x)(x)\nmain = f(1)");
          test_case "fn parameter named like a top-level value" `Quick
            (rejects "3:18: `x` is already defined"
               (twice ^ "x = 1\nmain = twice(fn (x) -> x, 2)"));
          test_case "repeated fn parameter" `Quick
            (rejects "1:22: `a` is already defined"
               "main = (fn (a : Int, a : Int) -> a)(1, 2)");
          test_case "fn parameter named like an enclosing fn parameter" `Quick
            (rejects "2:17: `b` is already defined"
               "fun f(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (b) -> a + b\n\
                main = 1");
          test_case "fn parameter named like a built-in" `Quick
            (rejects "2:18: `round` is already defined"
               (twice ^ "main = twice(fn (round) -> round, 2)"));
          test_case "sibling fns can reuse a name" `Quick
            (accepts "Int"
               (twice
              ^ "main = twice(fn (x) -> x + 1, 1) + twice(fn (x) -> x * 2, 5)"));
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
          test_case "a value used inside an fn comes first" `Quick
            (orders
               [ "flag"; "base"; "step"; "main" ]
               "main = step(1)\n\
                step = if flag then fn (x : Int) -> x + base else fn (x : Int) \
                -> x\n\
                flag = True\n\
                base = 7");
          test_case "a value used by a function that is only passed comes first"
            `Quick
            (orders
               [ "base"; "total"; "main" ]
               "total = force(get)\n\
                fun force(f : () -> Int) : Int = f()\n\
                fun get() : Int = base\n\
                main = total\n\
                base = 7");
          test_case "a value used by a returned fn comes first" `Quick
            (orders
               [ "late"; "add_one"; "main" ]
               "add_one = make(1)\n\
                fun make(n : Int) : (Int) -> Int = fn (x) -> x + n + late\n\
                main = add_one(1)\n\
                late = 100");
          test_case "value that uses itself inside an fn" `Quick
            (rejects "2:1: the value `count` is defined in terms of itself"
               "fun keep(f : (Int) -> Int) : (Int) -> Int = f\n\
                count = keep(fn (n : Int) -> if n <= 0 then 0 else count(n - 1))\n\
                main = count(3)");
          test_case "value that uses itself inside an fn is pointed to fun"
            `Quick
            (hints
               "`count` is used inside an `fn`, and that counts as using it \
                straight away; a function that calls itself is declared with \
                `fun`"
               "fun keep(f : (Int) -> Int) : (Int) -> Int = f\n\
                count = keep(fn (n : Int) -> if n <= 0 then 0 else count(n - 1))\n\
                main = count(3)");
          test_case "value that uses itself through a function keeps its hint"
            `Quick
            (hints
               "computing `a` would need `a` itself, either directly or \
                through a function it uses"
               "a = f()\nfun f() : Int = a\nmain = a");
          test_case "values that use each other inside an fn" `Quick
            (rejects
               "1:1: these values are defined in terms of each other: `a`, `b`"
               "a = b(1)\n\
                b = if True then fn (n : Int) -> a + n else fn (n : Int) -> n\n\
                main = a");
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
          test_case "declared with fun gets the value to write" `Quick
            (hints "write `main : Int = …` instead of `fun main() …`"
               "fun main() : Int = 1");
          test_case "cannot be a function that was passed along" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               "fun f() : Int = 1\nmain = f");
          test_case "cannot be a returned function" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               (adder ^ "main : (Int) -> Int = adder(1)"));
          test_case "cannot be a built-in function" `Quick
            (rejects "1:1: `main` must be a value, not a function"
               "main = round");
          test_case "that is a function is told to call it" `Quick
            (hints
               "this `main` is a function of type `() -> Int`; call the \
                function, so that `main` is what it returns"
               "fun f() : Int = 1\nmain = f");
        ] );
    ]
