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

(* [source] is rejected, and the diagnostic carries no hint. *)
let has_no_hint source () =
  check (option string) source None (diagnostic source).hint

(* [source] type checks and its top-level declaration [name] has type
   [expected]. *)
let has_type name expected source () =
  check string source expected
    (Type_checker.string_of_ty (List.assoc name (checked source).types))

(* The declarations of [source], as [midnite check] prints them. *)
let signatures expected source () =
  check (list string) source expected (Type_checker.signatures (checked source))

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

(* The same kind of helpers, with nothing annotated. *)
let identity = "fun identity(x) = x\n"
let compose = "fun compose(f, g) = fn (x) -> f(g(x))\n"
let apply = "fun apply(f, x) = f(x)\n"
let loop = "fun loop() = loop()\n"

let example =
  "fun identity(x) = x\n\
   fun compose(f, g) = fn (x) -> f(g(x))\n\
   fun twice(f, x) = f(f(x))\n\
   fun apply(f : (a) -> b, x : a) : b = f(x)\n\
   main : Int =\n\
  \  twice(compose(fn (x) -> x + 1, fn (x) -> x * 2), 5)\n\
  \  + (if identity(True) then identity(1) else 0)\n\
  \  + round(apply(to_float, 2))"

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
          test_case "parameter types from the body" `Quick
            (accepts "Int" "main = (fn (x) -> x + 1)(5)");
          test_case "parameter types from the argument" `Quick
            (accepts "Bool" "main = (fn (x) -> x)(True)");
          test_case "parameter types from the other branch of an if" `Quick
            (has_type "f" "(Int) -> Int"
               (square ^ "f = if True then square else fn (x) -> x\nmain = f(1)"));
          test_case "parameter types from a later use in the declaration" `Quick
            (accepts "Float"
               "main =\n\
               \  let f = if True then fn (x) -> x else fn (y) -> y in f(1.5)");
          test_case "parameter types that nothing settles" `Quick
            (rejects
               "1:1: `f` is a function of type `(a) -> a`, but nothing says \
                what `a` is"
               "f = if True then fn (x) -> x else fn (x) -> x\nmain = f(1)");
          test_case "a parameter that is never used" `Quick
            (accepts "Int" "main = (fn (x) -> 1)(True) + (fn (y) -> 2)(2.5)");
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
      ( "inference",
        [
          test_case "from an int operator" `Quick
            (has_type "double" "(Int) -> Int"
               "fun double(x) = x * 2\nmain = double(4)");
          test_case "from a float operator" `Quick
            (has_type "half" "(Float) -> Float"
               "fun half(x) = x /. 2.0\nmain = half(1.0)");
          test_case "from a boolean operator" `Quick
            (has_type "neither" "(Bool, Bool) -> Bool"
               "fun neither(a, b) = not a and not b\nmain = neither(True, True)");
          test_case "from a prefix minus" `Quick
            (has_type "negate" "(Int) -> Int"
               "fun negate(x) = -x\nmain = negate(1)");
          test_case "from a dotted prefix minus" `Quick
            (has_type "negate" "(Float) -> Float"
               "fun negate(x) = -.x\nmain = negate(1.5)");
          test_case "from a call" `Quick
            (has_type "widen" "(Int) -> Float"
               "fun widen(n) = to_float(n)\nmain = widen(1)");
          test_case "from the condition and the branches of an if" `Quick
            (has_type "pick" "(Bool, a, a) -> a"
               "fun pick(c, a, b) = if c then a else b\nmain = pick(True, 1, 2)");
          test_case "from being called" `Quick
            (has_type "apply" "((a) -> b, a) -> b"
               (apply ^ "main = apply(round, 2.5)"));
          test_case "no parameters" `Quick
            (has_type "one" "() -> Int" "fun one() = 1\nmain = one()");
          test_case "a function that returns an fn" `Quick
            (has_type "adder" "(Int) -> (Int) -> Int"
               "fun adder(n) = fn (x) -> x + n\nmain = adder(1)(2)");
          test_case "only some parameters annotated" `Quick
            (has_type "scale" "(Float, Float) -> Float"
               "fun scale(a : Float, b) = a *. b\nmain = scale(1.0, 2.0)");
          test_case "only the return type annotated" `Quick
            (has_type "same" "(Int) -> Int"
               "fun same(x) : Int = x\nmain = same(1)");
          test_case "only the parameters annotated" `Quick
            (has_type "is_big" "(Int) -> Bool"
               "fun is_big(n : Int) = n > 100\nmain = is_big(1)");
          test_case "recursion" `Quick
            (has_type "factorial" "(Int) -> Int"
               "fun factorial(n) = if n <= 1 then 1 else n * factorial(n - 1)\n\
                main = factorial(5)");
          test_case "mutual recursion in any order" `Quick
            (has_type "is_odd" "(Int) -> Bool"
               "main = is_even(10)\n\
                fun is_even(n) = if n == 0 then True else is_odd(n - 1)\n\
                fun is_odd(n) = if n == 0 then False else is_even(n - 1)");
          test_case "a local function and a local value" `Quick
            (has_type "sum_of_squares" "(Int, Int) -> Int"
               "fun sum_of_squares(a, b) =\n\
               \  let\n\
               \    fun square(n) = n * n\n\
               \    total = square(a) + square(b)\n\
               \  in\n\
               \  total\n\
                main = sum_of_squares(3, 4)");
          test_case "the example program" `Quick (accepts "Int" example);
          test_case "an annotation still has to match" `Quick
            (rejects
               "1:19: `f` is declared to return a Bool, but its body is an Int"
               "fun f(x) : Bool = x + 1\nmain = 1");
          test_case "an inferred type is checked where the function is used"
            `Quick
            (rejects
               "2:15: argument 1 of `double` must be an Int, but this is a \
                Float"
               "fun double(x) = x * 2\nmain = double(1.5)");
          test_case "an inferred type keeps the conversion hint" `Quick
            (hints
               "convert this Float with `round(…)`, `floor(…)`, `ceiling(…)` \
                or `truncate(…)`"
               "fun double(x) = x * 2\nmain = double(1.5)");
          test_case "an inferred return type is checked where it is used" `Quick
            (rejects "2:17: `and` needs a Bool on each side, but this is an Int"
               "fun double(x) = x * 2\nmain = True and double(1)");
          test_case "wrong number of arguments for an inferred function" `Quick
            (rejects "2:8: `double` takes 1 argument, but this call passes 2"
               "fun double(x) = x * 2\nmain = double(1, 2)");
        ] );
      ( "generic functions",
        [
          test_case "identity" `Quick
            (has_type "identity" "(a) -> a" (identity ^ "main = identity(1)"));
          test_case "compose" `Quick
            (has_type "compose" "((a) -> b, (c) -> a) -> (c) -> b" example);
          test_case "twice" `Quick
            (has_type "twice" "((a) -> a, a) -> a" example);
          test_case "a parameter that is not used" `Quick
            (has_type "first" "(a, b) -> a"
               "fun first(x, y) = x\nmain = first(1, True)");
          test_case "used at several types" `Quick
            (accepts "Int"
               (identity ^ "main = if identity(True) then identity(1) else 0"));
          test_case "used at a function type" `Quick
            (accepts "Int" (identity ^ square ^ "main = identity(square)(3)"));
          test_case "passed to a generic function" `Quick
            (accepts "Float"
               (identity ^ compose
              ^ "main = compose(identity, to_float)(identity(2))"));
          test_case "a built-in passed to a generic function" `Quick
            (accepts "Float" (apply ^ "main = apply(to_float, 2)"));
          test_case "an fn passed to a generic function" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x == 1, 2)"));
          test_case "a local fun is generic" `Quick
            (accepts "Int"
               "main = let fun id(x) = x in if id(True) then id(1) else 0");
          test_case "a local fun is not generic in what surrounds it" `Quick
            (has_type "outer" "(a) -> a"
               "fun outer(x) = let fun or_x(y) = if True then x else y in \
                or_x(x)\n\
                main = outer(1)");
          test_case "a local fun shares the type of what surrounds it" `Quick
            (rejects
               "3:27: argument 1 of `or_x` must be a Bool, but this is an Int"
               "fun outer(x) =\n\
               \  let fun or_x(y) = if True then x else y in\n\
               \  if or_x(True) then or_x(1) else 0\n\
                main = 1");
          test_case "functions that call each other are generic afterwards"
            `Quick
            (has_type "pong" "(a, Int) -> a"
               "fun ping(x, n) = if n == 0 then x else pong(x, n - 1)\n\
                fun pong(x, n) = ping(x, n)\n\
                main = if ping(True, 1) then pong(1, 1) else 0");
          test_case "a function has one type inside its own definition" `Quick
            (rejects
               "2:52: argument 1 of `count` must be a Bool, but this is an Int"
               "fun count(x, n) =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = 1");
          test_case "a function with one type in its definition gets a hint"
            `Quick
            (hints
               "inside its own definition `count` has one type, and an earlier \
                use made this parameter a Bool; to use it at more than one \
                type there, annotate every parameter and the result"
               "fun count(x, n) =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = 1");
          test_case "functions that depend on each other get that hint too"
            `Quick
            (hints
               "`a` and `b` depend on each other, so `a` has one type inside \
                `b`, and an earlier use made this parameter a Bool; to use it \
                at more than one type there, annotate every parameter and the \
                result of `a`"
               "fun a(x) = b(x)\n\
                fun b(y) = if y then a(1) else a(True)\n\
                main = 1");
          test_case "an annotated parameter gets no such hint" `Quick
            (has_no_hint "fun f(x : Int, y) = f(True, y)\nmain = 1");
          test_case "a finished function gets no such hint" `Quick
            (has_no_hint "fun f(x, y) = x + 1\nmain = f(True, 2)");
          test_case "unless its signature is complete" `Quick
            (accepts "Int"
               "fun count(x : a, n : Int) : Int =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = count(1.5, 3)");
          test_case "a parameter has one type inside the function" `Quick
            (rejects
               "1:33: argument 1 of `f` must be a Bool, but this is an Int"
               "fun both(f) = if f(True) then f(1) else 0\nmain = 1");
          test_case "the types of two uses do not mix" `Quick
            (rejects "2:8: `+` needs an Int on each side, but this is a Bool"
               (identity ^ "main = identity(True) + identity(1)"));
          test_case "a generic function still checks its arguments together"
            `Quick
            (rejects
               "2:31: argument 2 of `apply` must be an Int, but this is a Bool"
               (apply ^ "main = apply(fn (x) -> x + 1, True)"));
          test_case "an fn with too many parameters for a generic function"
            `Quick
            (rejects
               "2:14: this function takes 2 parameters, but a function of type \
                `(a) -> b` is expected here"
               (apply ^ "main = apply(fn (a, b) -> a, 5)"));
        ] );
      ( "type variables",
        [
          test_case "in a signature" `Quick
            (has_type "apply" "((a) -> b, a) -> b" example);
          test_case "keep the names they were given" `Quick
            (has_type "first" "(left, right) -> left"
               "fun first(x : left, y : right) : left = x\nmain = first(1, 2)");
          test_case "inferred ones get the letters that are free" `Quick
            (has_type "second" "(a, b, c) -> c"
               "fun second(x : a, y : b, z) = z\nmain = second(1, 2, 3)");
          test_case "can share a name with a value" `Quick
            (accepts "Int" "fun f(a : a) : a = a\nmain = f(7)");
          test_case "next to parameters without annotations" `Quick
            (has_type "either" "(a, a) -> a"
               "fun either(x : a, y) = if True then x else y\n\
                main = either(1, 2)");
          test_case "only in the return type" `Quick
            (has_type "never" "(Int) -> a"
               "fun never(n : Int) : a = never(n)\nmain = 1");
          test_case "are a promise" `Quick
            (rejects
               "1:20: `+` needs an Int on each side, but this is a value of \
                type `a`"
               "fun f(x : a) : a = x + 1\nmain = f(1)");
          test_case "that the hint explains" `Quick
            (hints
               "`a` is a type variable of `f`, so it can stand for any type; \
                write `Int` instead of `a` if it is always an Int"
               "fun f(x : a) : a = x + 1\nmain = f(1)");
          test_case "are a promise about the result too" `Quick
            (rejects
               "1:20: `f` is declared to return a value of type `a`, but its \
                body is an Int"
               "fun f(x : a) : a = 1\nmain = f(1)");
          test_case "cannot be mixed with a type in an if" `Quick
            (rejects
               "1:49: both branches of an `if` must have the same type, but \
                the `then` branch is a value of type `a` and the `else` branch \
                is an Int"
               "fun f(x : a, y : Int) : a = if True then x else y\nmain = 1");
          test_case "two of them are two types" `Quick
            (rejects
               "1:27: `f` is declared to return a value of type `a`, but its \
                body is a value of type `b`"
               "fun f(x : a, y : b) : a = y\nmain = 1");
          test_case "two of them get their own hint" `Quick
            (hints
               "`a` and `b` are type variables, and each can stand for a \
                different type"
               "fun f(x : a, y : b) : a = y\nmain = 1");
          test_case "inside a function type" `Quick
            (rejects
               "1:31: argument 1 of `g` must be a value of type `a`, but this \
                is an Int"
               "fun f(g : (a) -> a) : Int = g(1)\nmain = 1");
          test_case "a value of one cannot be called" `Quick
            (rejects
               "1:22: `x` is a value of type `a`, not a function, so it cannot \
                be called"
               "fun f(x : a) : Int = x(1)\nmain = 1");
          test_case "a value of one cannot be called, with a hint" `Quick
            (hints
               "`a` is a type variable of `f`, so it can stand for any type, \
                and nothing can be assumed about it"
               "fun f(x : a) : Int = x(1)\nmain = 1");
          test_case "stay in scope through the body" `Quick
            (accepts "Int"
               "fun pair(x : a) : a =\n\
               \  let\n\
               \    y : a = x\n\
               \    fun keep(z : a) : a = z\n\
               \  in\n\
               \  (fn (w : a) -> w)(keep(y))\n\
                main = pair(3)");
          test_case "mean the same type through the body" `Quick
            (rejects
               "2:42: argument 1 of `g` must be a value of type `a`, but this \
                is a Bool"
               "fun f(x : a) : Int =\n\
               \  let fun g(y : a) : Int = 1 in g(x) + g(True)\n\
                main = 1");
          test_case "a local fun can introduce its own" `Quick
            (accepts "Int"
               "fun first(x : a, y) =\n\
               \  let fun other(z : b) : b = z in\n\
               \  if other(True) then x else other(x)\n\
                main = first(1, 2.0)");
          test_case "cannot take the type of something outside the function"
            `Quick
            (rejects
               "1:43: `inner` is declared to return a value of type `a`, but \
                its body is a value of type `b`"
               "fun outer(y) = let fun inner(x : a) : a = y in inner(1)\n\
                main = outer(1)");
          test_case "cannot take the type of something outside, with a hint"
            `Quick
            (hints
               "`a` is a type variable of `inner`, so it can stand for any \
                type, but what it meets here has one type, decided outside \
                that function"
               "fun outer(y) = let fun inner(x : a) : a = y in inner(1)\n\
                main = outer(1)");
          test_case "belong to one fun among functions that call each other"
            `Quick
            (rejects
               "1:43: argument 1 of `g` must be a value of type `a`, but this \
                is a value of type `a2`"
               "fun f(x : a, n) = if n == 0 then x else g(x, n - 1)\n\
                fun g(y : a, n) = f(y, n)\n\
                main = g(1, 2)");
          test_case "of the same name in two funs get their own hint" `Quick
            (hints
               "each `fun` has its own `a`, and the two can stand for \
                different types; functions that call each other can only use \
                one another at any type when the signature of the one used is \
                complete"
               "fun f(x : a, n) = if n == 0 then x else g(x, n - 1)\n\
                fun g(y : a, n) = f(y, n)\n\
                main = g(1, 2)");
          test_case "are not introduced by a value" `Quick
            (rejects "2:9: there is no type variable named `a` in scope"
               (identity ^ "keep : (a) -> a = identity\nmain = 1"));
          test_case "are not introduced by a value, with a hint" `Quick
            (hints
               "a value has one type, so its annotation cannot introduce a \
                type variable; only the signature of a `fun` can"
               (identity ^ "keep : (a) -> a = identity\nmain = 1"));
          test_case "are not introduced by a local value" `Quick
            (rejects "1:28: there is no type variable named `b` in scope"
               "fun f(x : a) : a = let y : b = x in y\nmain = 1");
          test_case "are not introduced by an fn" `Quick
            (rejects "1:17: there is no type variable named `a` in scope"
               "main = (fn (x : a) -> x)(1)");
          test_case "are not introduced by an fn, with a hint" `Quick
            (hints
               "only the signature of a `fun` introduces a type variable; \
                write a type such as `Int`, or leave the annotation out"
               "main = (fn (x : a) -> x)(1)");
          test_case "cannot be spelled like a type" `Quick
            (rejects "1:11: expected a type, but found the name `int`"
               "fun f(x : int) : Int = x\nmain = 1");
          test_case "spelled like a type are pointed to it" `Quick
            (hints "type names start with an uppercase letter, like `Int`"
               "fun f(x : int) : Int = x\nmain = 1");
          test_case "spelled like another type are pointed to that one" `Quick
            (hints "type names start with an uppercase letter, like `Float`"
               "fun f(x : (float) -> bool) = x\nmain = 1");
          test_case "spelled like a type on a value" `Quick
            (rejects "1:8: expected a type, but found the name `bool`"
               "main : bool = True");
        ] );
      ( "comparisons",
        [
          test_case "of something a literal settles" `Quick
            (has_type "is_zero" "(Int) -> Bool"
               "fun is_zero(n) = n == 0\nmain = is_zero(1)");
          test_case "of something an annotation settles" `Quick
            (has_type "max" "(Int, Int) -> Int"
               "fun max(a : Int, b) = if a > b then a else b\nmain = max(1, 2)");
          test_case "of floats that an annotation settles" `Quick
            (has_type "max" "(Float, Float) -> Float"
               "fun max(a, b : Float) = if a > b then a else b\n\
                main = max(1.0, 2.0)");
          test_case "of something an operator settles" `Quick
            (has_type "f" "(Int, Int) -> Bool"
               "fun f(x, y) = -x < -y\nmain = f(1, 2)");
          test_case "of something the other side settles" `Quick
            (has_type "f" "(Float, Float) -> Bool"
               "fun f(x, y) = x <= y +. 1.0\nmain = f(1.0, 2.0)");
          test_case "of something settled later in the declaration" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x < x, 2)"));
          test_case "of something the surrounding function settles" `Quick
            (has_type "outer" "(Int) -> Bool"
               "fun outer(n) = let fun below(b) = n < b in below(1)\n\
                main = outer(0)");
          test_case "equality of bools settled later" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x /= x, True)"));
          test_case "ordering that nothing settles" `Quick
            (rejects
               "1:20: `>` compares two Ints or two Floats, but nothing in \
                `max` says which these are"
               "fun max(a, b) = if a > b then a else b\nmain = max(1, 2)");
          test_case "ordering that nothing settles says what to write" `Quick
            (hints
               "how `max` is called does not count; write `a : Int`, for \
                example"
               "fun max(a, b) = if a > b then a else b\nmain = max(1, 2)");
          test_case "equality that nothing settles" `Quick
            (rejects
               "1:18: `==` needs to know the type of what it compares, but \
                nothing in `same` says what these are"
               "fun same(a, b) = a == b\nmain = same(1, 2)");
          test_case "equality that nothing settles says what to write" `Quick
            (hints
               "how `same` is called does not count; write `a : Int`, for \
                example"
               "fun same(a, b) = a == b\nmain = same(1, 2)");
          test_case "the name can be on the right" `Quick
            (hints
               "how `f` is called does not count; write `b : Int`, for example"
               "fun f(g, b) = g(b) <= b\nmain = 1");
          test_case "with no name to annotate" `Quick
            (hints
               "how `f` is called does not count; an annotation has to say, as \
                in `x : Int` on a parameter"
               "fun f(g) = g(1) < g(2)\nmain = 1");
          test_case "in a local fun, the surrounding function does not count"
            `Quick
            (rejects
               "1:41: `<` compares two Ints or two Floats, but nothing in `lt` \
                says which these are"
               "fun outer(n : Int) = let fun lt(a, b) = a < b in lt(n, 1)\n\
                main = outer(0)");
          test_case "in a value" `Quick
            (rejects
               "2:37: `<` compares two Ints or two Floats, but nothing in \
                `main` says which these are"
               "main =\n\
               \  let f = if True then fn (a, b) -> a < b else fn (c, d) -> c \
                > d in 1");
          test_case "in a value, the hint leaves the callers out" `Quick
            (hints "write `a : Int`, for example"
               "main =\n\
               \  let f = if True then fn (a, b) -> a < b else fn (c, d) -> c \
                > d in 1");
          test_case "ordering of a type variable" `Quick
            (rejects
               "1:32: `>` compares two Ints or two Floats, but this is a value \
                of type `t`"
               "fun max(a : t, b : t) : t = if a > b then a else b\nmain = 1");
          test_case "ordering of a type variable says what to write" `Quick
            (hints
               "`t` is a type variable of `max`, so it can stand for any type; \
                write `Int` or `Float` instead of `t`"
               "fun max(a : t, b : t) : t = if a > b then a else b\nmain = 1");
          test_case "equality of a type variable" `Quick
            (rejects
               "1:33: `==` needs to know the type of what it compares, but \
                this is a value of type `t`"
               "fun same(a : t, b : t) : Bool = a == b\nmain = 1");
          test_case "equality of a type variable says what to write" `Quick
            (hints
               "`t` is a type variable of `same`, so it can stand for any \
                type, even a function; write a type such as `Int` instead of \
                `t`"
               "fun same(a : t, b : t) : Bool = a == b\nmain = 1");
          test_case "a type variable on the right" `Quick
            (rejects
               "1:30: `<` compares two Ints or two Floats, but this is a value \
                of type `t`"
               "fun f(a : t, b) : Bool = b < a\nmain = 1");
          test_case "ordering settled later as something that has no order"
            `Quick
            (rejects "2:24: `<` compares numbers, but this is a Bool"
               (apply ^ "main = apply(fn (x) -> x < x, True)"));
          test_case "ordering against something that has no order" `Quick
            (rejects "1:16: `<` compares numbers, but this is a Bool"
               "fun f(x) = x < True\nmain = 1");
          test_case "equality settled later as a function" `Quick
            (rejects
               "1:15: `==` cannot compare functions, but this is a function of \
                type `(Int) -> Int`"
               "fun f(g) = if g == g then g(1) else 0\nmain = 1");
          test_case "equality of a generic function's result" `Quick
            (rejects
               "3:8: `==` cannot compare functions, but this is a function of \
                type `(Int) -> Int`"
               (identity ^ square
              ^ "main = identity(square) == identity(square)"));
          test_case "the two sides still have to agree" `Quick
            (rejects
               "1:23: `==` compares two values of the same type, but the left \
                side is a Bool and the right side is an Int"
               "fun f(x) = (not x) == 1\nmain = 1");
        ] );
      ( "values are not generic",
        [
          test_case "a value that holds a function" `Quick
            (has_type "inc_twice" "(Int) -> Int"
               (compose ^ "fun inc(n) = n + 1\n"
              ^ "inc_twice = compose(inc, inc)\nmain = inc_twice(1)"));
          test_case "a value that a generic function leaves open" `Quick
            (rejects
               "3:1: `id_twice` is a function of type `(a) -> a`, but nothing \
                says what `a` is"
               (identity ^ compose
              ^ "id_twice = compose(identity, identity)\nmain = id_twice(1)"));
          test_case "is told to annotate or to use fun" `Quick
            (hints
               "a value has one type: annotate it, as in `id_twice : (Int) -> \
                Int = …`, or declare it with `fun`, which can work for any \
                type"
               (identity ^ compose
              ^ "id_twice = compose(identity, identity)\nmain = id_twice(1)"));
          test_case "how the value is used does not count" `Quick
            (rejects
               "2:1: `keep` is a function of type `(a) -> a`, but nothing says \
                what `a` is"
               (identity ^ "keep = identity\nmain = keep(1)"));
          test_case "several things left open" `Quick
            (rejects
               "2:1: `k` is a function of type `(a, b, c) -> b`, but nothing \
                says what `a`, `b` and `c` are"
               "fun pick(x, y, z) = y\nk = pick\nmain = 1");
          test_case "two things left open" `Quick
            (rejects
               "2:1: `k` is a function of type `(a, b) -> a`, but nothing says \
                what `a` and `b` are"
               "fun first(x, y) = x\nk = first\nmain = 1");
          test_case "a value that is not a function" `Quick
            (rejects
               "2:1: `x` is a value of type `a`, but nothing says what `a` is"
               (loop ^ "x = loop()\nmain = 1"));
          test_case "a value that is not a function is told to annotate" `Quick
            (hints "a value has one type: annotate it, as in `x : Int = …`"
               (loop ^ "x = loop()\nmain = 1"));
          test_case "an annotation settles it" `Quick
            (has_type "keep" "(Int) -> Int"
               (identity ^ "keep : (Int) -> Int = identity\nmain = keep(1)"));
          test_case "a local value is settled by its use" `Quick
            (accepts "Int" (identity ^ "main = let id = identity in id(1)"));
          test_case "a local value that is never settled" `Quick
            (accepts "Int" (identity ^ "main = let id = identity in 1"));
          test_case "a local value has one type" `Quick
            (rejects
               "2:49: argument 1 of `id` must be a Bool, but this is an Int"
               (identity
              ^ "main = let id = identity in if id(True) then id(1) else 0"));
          test_case "a local value with one type is pointed to fun" `Quick
            (hints
               "`id` is a value, so it has one type, and an earlier use made \
                it a function of type `(Bool) -> Bool`; only a `fun` can work \
                for more than one type"
               (identity
              ^ "main = let id = identity in if id(True) then id(1) else 0"));
        ] );
      ( "types that contain themselves",
        [
          test_case "a function passed to itself" `Quick
            (rejects
               "1:14: this would need a type that contains itself: `a` would \
                have to be `(a) -> b`"
               "fun f(x) = x(x)\nmain = 1");
          test_case "a function that returns itself" `Quick
            (rejects
               "1:12: this would need a type that contains itself: `a` would \
                have to be `(b) -> a`"
               "fun f(x) = f\nmain = 1");
          test_case "a recursive call without its arguments" `Quick
            (rejects
               "1:40: this would need a type that contains itself: `a` would \
                have to be `(Int) -> a`"
               "fun loop(n) = if n == 0 then loop else loop(n - 1)\nmain = 1");
          test_case "gets a hint" `Quick
            (hints
               "no type contains itself; this usually comes from a function \
                that is passed to itself or returned from itself, so look for \
                a call that is missing its arguments"
               "fun f(x) = x(x)\nmain = 1");
        ] );
      ( "types settled by an earlier use",
        [
          test_case "a parameter used as two types" `Quick
            (rejects "1:22: `+` needs an Int on each side, but this is a Bool"
               "fun f(x) = if x then x + 1 else 0\nmain = 1");
          test_case "a parameter used as two types gets a hint" `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a Bool"
               "fun f(x) = if x then x + 1 else 0\nmain = 1");
          test_case "the left operand is settled before the right one" `Quick
            (rejects
               "1:16: `x` is an Int, not a function, so it cannot be called"
               "fun f(x) = x + x(1)\nmain = 1");
          test_case "a parameter called in two ways" `Quick
            (hints
               "`f` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a function of type `(Bool) -> Bool`"
               "fun both(f) = if f(True) then f(1) else 0\nmain = 1");
          test_case "a parameter called with two numbers of arguments" `Quick
            (rejects "1:19: `g` takes 1 argument, but this call passes 2"
               "fun f(g) = g(1) + g(1, 2)\nmain = 1");
          test_case
            "a parameter called with two numbers of arguments gets a hint"
            `Quick
            (hints
               "`g` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a function of type `(Int) -> Int`"
               "fun f(g) = g(1) + g(1, 2)\nmain = 1");
          test_case "an fn parameter used as two types" `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a Bool"
               (apply ^ "main = apply(fn (x) -> if x then x + 1 else 2, 5)"));
          test_case "an fn parameter whose type the context states gets none"
            `Quick
            (has_no_hint
               (twice ^ "main = twice(fn (x) -> if x then 1 else 2, 5)"));
          test_case "an annotated parameter gets none" `Quick
            (has_no_hint
               "fun f(x : Bool) = if x then x and 1 else False\nmain = 1");
          test_case "a more specific hint wins" `Quick
            (hints "`+` works on Ints; use `+.` for Floats"
               "fun f(x) = x +. 1.0 + x\nmain = 1");
          test_case "a return type settled by a recursive call" `Quick
            (rejects
               "1:12: `f` is used as if it returned an Int, but its body is a \
                Bool"
               "fun f(n) = let k = f(n) + 1 in True\nmain = 1");
          test_case "a return type settled by a recursive call gets a hint"
            `Quick
            (hints
               "`f` has no return type, so until its body is checked the type \
                comes from how it is used; write `fun f(…) : Bool = …`, and \
                the use that disagrees is reported instead"
               "fun f(n) = let k = f(n) + 1 in True\nmain = 1");
          test_case "with the return type written, the use is reported" `Quick
            (rejects "1:27: `+` needs an Int on each side, but this is a Bool"
               "fun f(n) : Bool = let k = f(n) + 1 in True\nmain = 1");
        ] );
      ( "order of checking",
        [
          test_case "a function can be used above its definition" `Quick
            (accepts "Int" "main = double(2)\nfun double(x) = x * 2");
          test_case "a function's own mistake comes before its misuse" `Quick
            (rejects "2:16: `+` needs an Int on each side, but this is a Float"
               "main = f(True)\nfun f(x) = x + 1.5");
          test_case "a misuse is reported where the function is used" `Quick
            (rejects
               "1:10: argument 1 of `f` must be an Int, but this is a Bool"
               "main = f(True)\nfun f(x) = x + 1");
          test_case "a function that uses a value defined below it" `Quick
            (has_type "next" "() -> Float"
               "fun next() = base +. 1.0\nmain = next()\nbase = 2.0");
          test_case "a chain of functions in reverse order" `Quick
            (has_type "a" "(Int) -> Bool"
               "main = a(1)\nfun a(x) = b(x)\nfun b(x) = c(x)\nfun c(x) = x > 0");
          test_case "a generic function below its uses" `Quick
            (accepts "Int" "main = if id(True) then id(1) else 0\nfun id(x) = x");
          test_case "an annotated function in a cycle with an inferred one"
            `Quick
            (has_type "down" "(Int) -> Int"
               "fun step(x : Int) : Int = down(x)\n\
                fun down(x) = if x == 0 then 0 else step(x - 1)\n\
                main = down(3)");
          test_case "values keep their order" `Quick
            (orders
               [ "base"; "total"; "main" ]
               "total = force(get)\n\
                fun force(f) = f()\n\
                fun get() = base\n\
                main = total\n\
                base = 7");
          test_case "a value defined with itself through an inferred function"
            `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = f()\nfun f() = a\nmain = a");
        ] );
      ( "signatures",
        [
          test_case "are written the way annotations are" `Quick
            (signatures
               [
                 "fun identity(x : a) : a";
                 "fun compose(f : (a) -> b, g : (c) -> a) : (c) -> b";
                 "fun twice(f : (a) -> a, x : a) : a";
                 "fun apply(f : (a) -> b, x : a) : b";
                 "main : Int";
               ]
               example);
          test_case "come in source order, values included" `Quick
            (signatures
               [
                 "main : Float"; "fun half(x : Float) : Float"; "limit : Float";
               ]
               "main = half(limit)\nfun half(x) = x /. 2.0\nlimit = 3.0");
          test_case "keep the names of type variables" `Quick
            (signatures
               [ "fun first(x : left, y : a) : left"; "main : Int" ]
               "fun first(x : left, y) = x\nmain = first(1, True)");
          test_case "a function without parameters" `Quick
            (signatures
               [ "fun one() : Int"; "main : Int" ]
               "fun one() = 1\nmain = one()");
          test_case "a value that holds a function" `Quick
            (signatures
               [ "fun inc(n : Int) : Int"; "next : (Int) -> Int"; "main : Int" ]
               "fun inc(n) = n + 1\nnext = inc\nmain = next(1)");
          test_case "can be checked as they are printed" `Quick
            (signatures
               [
                 "fun compose(f : (a) -> b, g : (c) -> a) : (c) -> b";
                 "main : Int";
               ]
               "fun compose(f : (a) -> b, g : (c) -> a) : (c) -> b =\n\
               \  fn (x) -> f(g(x))\n\
                main : Int = 1");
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
            (rejects "3:18: `y` is already defined"
               (twice ^ "y = 1\nmain = twice(fn (y) -> y, 2)"));
          test_case "unannotated parameter named like a top-level value" `Quick
            (rejects "2:7: `x` is already defined"
               "x = 1\nfun f(x) = x\nmain = f(x)");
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
          test_case "needs no annotation" `Quick
            (accepts "Float" "fun half(x) = x /. 2.0\nmain = half(3.0)");
          test_case "cannot be a generic function" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               (identity ^ "main = identity"));
          test_case "that is a generic function is told to call it" `Quick
            (hints
               "this `main` is a function of type `(a) -> a`; call the \
                function, so that `main` is what it returns"
               (identity ^ "main = identity"));
          test_case "cannot be declared with fun, annotated or not" `Quick
            (rejects "1:5: `main` must be a value, not a function"
               "fun main(x) = x");
          test_case "of a type that nothing settles" `Quick
            (rejects
               "2:1: `main` is a value of type `a`, but nothing says what `a` \
                is"
               (loop ^ "main = loop()"));
          test_case "of a type that nothing settles is told to annotate" `Quick
            (hints "a value has one type: annotate it, as in `main : Int = …`"
               (loop ^ "main = loop()"));
        ] );
    ]
