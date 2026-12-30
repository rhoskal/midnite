An Int can be written in hexadecimal, as the number of a character is
everywhere else, and it is a pattern like any other Int. Nothing writes a
number that way, and a text in hexadecimal is not read as a number.

  $ midnite run hexadecimal.nite
  Report(sum = 541, negative = -16, face = Some('😀'), capital = True, described = ["a line break", "a space", "nothing", "beyond the first plane", "something else"], written = "255", read = None)
  $ midnite check hexadecimal.nite
  type Report = Report(sum : Int, negative : Int, face : Option<Char>, capital : Bool, described : List<String>, written : String, read : Option<Int>)
  # derives Eq
  fun capital?(char : Char) : Bool
  fun describe(code : Int) : String
  main : Report

A binary or octal pattern matches the same Int in any base. A zero alone
in front of a number does not make it octal.

  $ cat > bases.nite << EOF
  > fun label(n) =
  >   match n with
  >   | 0b1111_0000 -> "mask"
  >   | 0o755 -> "mode"
  >   | _ -> Int.to_string(n)
  >   end
  > main = List.map([0xF0, 493, -0b101, 0o17, 010], label)
  > EOF
  $ midnite check bases.nite
  fun label(n : Int) : String
  main : List<String>
  $ midnite run bases.nite
  ["mask", "mode", "-5", "15", "10"]

The prefix is lowercase, and the digits have to belong to its base.

  $ cat > bases.nite << EOF
  > main = 0X1F
  > EOF
  $ midnite run bases.nite
  bases.nite:1:8: error: `0X1F` is not a valid number: a hexadecimal number starts with `0x`, in lowercase; write `0x1F`
  
   1 | main = 0X1F
     |        ^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > mask = 0B1111_0000
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0B1111_0000` is not a valid number: a binary number starts with `0b`, in lowercase; write `0b1111_0000`
  
   1 | mask = 0B1111_0000
     |        ^^^^^^^^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > mode = 0o758
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0o758` is not a valid number: `8` is not an octal digit; those are `0` to `7`
  
   1 | mode = 0o758
     |        ^^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > half = 0x1.8
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0x1.8` is not a valid number: a hexadecimal number is an Int and has no point; a Float64 is written in decimal
  
   1 | half = 0x1.8
     |        ^^^^^
  
  midnite: could not compile bases.nite
  [123]

A pattern, a generic comparison and a list all distinguish adjacent Ints
that a Float64 would round to the same value.

  $ cat > bases.nite << EOF
  > fun label(n) =
  >   match n with
  >   | 0x20_0000_0000_0000 -> "even"
  >   | 0x20_0000_0000_0001 -> "odd"
  >   | _ -> "outside"
  >   end
  > fun before?(a, b) = a < b
  > a1 = 2 ^ 53
  > a2 = a1 + 1
  > main = Pair(Pair([a1, a2], List.map([a1, a2], label)),
  >             Pair(before?(a1, a2), [a1] == [a2]))
  > EOF
  $ midnite run bases.nite
  Pair(Pair([9007199254740992, 9007199254740993], ["even", "odd"]), Pair(True, False))

A wide integer keeps its order and prints as digits even in a client
that doesn't import `Int.Wide` and has its own type called `Wide`.

  $ cat > Balance.nite << EOF
  > module Balance exposing (debit, credit)
  > import Int.Wide as W exposing (Wide)
  > debit : Wide = W.from_int(Int.min_value)
  > credit = W.negate(debit)
  > EOF
  $ cat > balance_list.nite << EOF
  > import Balance
  > type Wide = Local
  > main = Pair(Local, List.sort([Balance.credit, Balance.debit]))
  > EOF
  $ midnite run balance_list.nite
  Pair(Local, [-9223372036854775808, 9223372036854775808])

Decimals and fractions print as numbers, including inside another module's
result. A local type with the same name still prints its constructor.

  $ cat > Quote.nite <<'EOF'
  > module Quote exposing (amount, share)
  > import Decimal as D
  > import Rational as Q
  > amount = D.from_string("-0.050")
  > share = Q.fraction(6, ~over = -8)
  > EOF
  $ cat > quote_values.nite <<'EOF'
  > import Quote
  > type Decimal = Local(Int)
  > main = Pair(Local(1), Pair(Quote.amount, Quote.share))
  > EOF
  $ midnite run quote_values.nite
  Pair(Local(1), Pair(Ok(-0.05), Ok(-3/4)))

Exact literals need no import, don't go through Float64, and don't change
which names are in scope.

  $ cat > decimals.nite <<'EOF'
  > type Decimal = Local(Int)
  > amounts = [1.025, -0.000, 9007199254740993.1, -1.0e-3]
  > main = Pair(amounts, Pair(1.00 == 1.0, 1.00000000000000001 > 1.0))
  > EOF
  $ midnite run decimals.nite
  Pair([1.025, 0, 9007199254740993.1, -0.001], Pair(True, True))

Qualified formulas give a Result. Dotted arithmetic gives a measurement
that we round for display.

  $ midnite run arithmetic.nite
  Report(cents = Ok(333), mean = Ok(5/3), points = Ok(15999999999999999991), reserved_pages = Ok(30), millimetres = Some(4794), db = Some(-20), millivolts = Some(675), whole_periods = Some(15))

An Int formula checks both sides of a power. A Rational exponent is an
ordinary Int expression: even when the base is one, a failing multiplication
stops the computation before the power runs.

  $ cat > count.nite << EOF
  > fun grow(x, a, b) = Int.(x ^ (a * b))
  > main = grow(1, Int.max_value, 2)
  > EOF
  $ midnite run count.nite
  Err(Int.Overflow)

  $ cat > count.nite << EOF
  > import Rational as Q
  > fun grow(x, a, b) = Q.(x ^ (a * b))
  > main = grow(Q.from_int(1), Int.max_value, 2)
  > EOF
  $ midnite run count.nite
  runtime error: integer overflow
  midnite: the program exited with code 1
  [123]

An Int formula doesn't catch failures in functions it calls.

  $ cat > area.nite << EOF
  > fun area(width, height) = width * height
  > main = Int.(8 + area(Int.max_value, 2))
  > EOF
  $ midnite run area.nite
  runtime error: integer overflow
  midnite: the program exited with code 1
  [123]

The smallest Int is the same in every base, in a pattern too. Parentheses
around the whole number put the minus inside a power.

  $ cat > minimum.nite << EOF
  > fun smallest?(n) =
  >   match n with
  >   | - 0o1_000_000_000_000_000_000_000 -> True
  >   | _ -> False
  >   end
  > low = -0x8000_0000_0000_0000
  > bits = -0b10000000_00000000_00000000_00000000_00000000_00000000_00000000_00000000
  > main = Pair([low, (-9223372036854775808) ^ 0], List.map([low, bits, (-2) ^ 63, low + 1], smallest?))
  > EOF
  $ midnite run minimum.nite
  Pair([-9223372036854775808, 1], [True, True, True, False])
  $ cat > minimum.nite << EOF
  > main = -9223372036854775808 ^ 0
  > EOF
  $ midnite check minimum.nite
  minimum.nite:1:9: error: the integer `9223372036854775808` is too large; the largest Int is 9223372036854775807
  
   1 | main = -9223372036854775808 ^ 0
     |         ^^^^^^^^^^^^^^^^^^^
  
  hint: a power binds more tightly than `-`; write `(-9223372036854775808) ^ …` to use the smallest Int as the base
  
  midnite: could not compile minimum.nite
  [123]
  $ cat > minimum.nite << EOF
  > main = -(-9223372036854775808)
  > EOF
  $ midnite run minimum.nite
  runtime error: integer overflow
  midnite: the program exited with code 1
  [123]

Combine masks with a function passed to `List.fold`, toggle one bit and
move the four bits to the top of the Int. Shifting them back copies the
sign bit or fills with zeros.

  $ cat > flags.nite << EOF
  > import Bitwise as Bits exposing (bor)
  > high =
  >   [0b0011, 0b1000]
  >   |> List.fold(bor, ~initial = 0)
  >   |> Bits.bxor(~mask = 0b0010)
  >   |> Bits.shift_left(~by = 60)
  > main = Pair(Bits.shift_right(high, ~by = 60), Bits.shift_right_logical(high, ~by = 60))
  > EOF
  $ midnite run flags.nite
  Pair(-7, 9)

Unlike `and`, `band` always evaluates both arguments. The count is checked
before shifting, even though the mask will not change the answer.

  $ cat > flags.nite << EOF
  > import Bitwise
  > main = Bitwise.band(0, ~mask = Bitwise.shift_left(1, ~by = 64))
  > EOF
  $ midnite run flags.nite
  runtime error: shift count must be between 0 and 63
  midnite: the program exited with code 1
  [123]

A Float64 can have an exponent before the suffix. `Float64.to_string`
writes a number for `Float64.from_string`, not a source literal.

  $ midnite run exponents.nite
  Report(thousand = 1000.0, thousandth = 0.0025, negative = -1000500.0, avogadro = 6.02214076e+23, written = ["1e+21", "1e-7"], read = [Some(1000.0), Some(1000.0)], same = True)
  $ midnite check exponents.nite
  type Report = Report(thousand : Float64, thousandth : Float64, negative : Float64, avogadro : Float64, written : List<String>, read : List<Option<Float64>>, same : Bool)
  main : Report

An exponent that the language does not take is an error that writes the
number as it does.

  $ cat > exponent.nite << EOF
  > main = 1e3
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:8: error: `1e3` is not a valid number: a number with an exponent needs a point, with a digit on each side; write `1.0e3`
  
   1 | main = 1e3
     |        ^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > large = 1E+21
  > EOF
  $ midnite check exponent.nite
  exponent.nite:1:9: error: `1E+21` is not a valid number: a number with an exponent needs a point, with a digit on each side; write `1.0e21`
  
   1 | large = 1E+21
     |         ^^^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > small = 1.0e
  > EOF
  $ midnite check exponent.nite
  exponent.nite:1:9: error: `1.0e` is not a valid number: an exponent has at least one digit after its `e`, as in `1.0e3f64`
  
   1 | small = 1.0e
     |         ^^^^
  
  midnite: could not compile exponent.nite
  [123]

A Float64 literal cannot overflow to infinity or round a nonzero value to zero.

  $ cat > exponent.nite << EOF
  > main = 1.0e400f64
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:8: error: the Float64 `1.0e400f64` is too large; the largest Float64 is 1.7976931348623157e308f64
  
   1 | main = 1.0e400f64
     |        ^^^^^^^^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > main = -1.0e-400f64
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:9: error: the Float64 `1.0e-400f64` is too small to tell from zero; the smallest Float64 above zero is 5.0e-324f64
  
   1 | main = -1.0e-400f64
     |         ^^^^^^^^^^^
  
  midnite: could not compile exponent.nite
  [123]

Functions are values. They can be passed, returned and written in place with
`fn`, and the module exports them as JavaScript functions.

  $ midnite run functions.nite
  52
  $ midnite build functions.nite
  Compiled functions.nite to functions.mjs
  $ node --input-type=module -e '
  > import { adder, twice } from "./functions.mjs";
  > console.log(adder(1n)(2n), twice((x) => x * 3n, 2n));
  > console.log(twice((x) => x + 1n, 9007199254740993n));
  > '
  3n 18n
  9007199254740995n

Type annotations are optional, and a function can work for more than one
type. In JavaScript it is an ordinary function.

  $ midnite run generic.nite
  26
  $ midnite build generic.nite
  Compiled generic.nite to generic.mjs
  $ node --input-type=module -e 'import { identity, twice, compose } from "./generic.mjs"; console.log(identity("any"), twice((x) => x + "!", "hi"), compose((x) => x + 1n, (x) => x * 2n)(5n));'
  any hi!! 11n

Checking a program prints what was inferred, written the way annotations are.
Nothing is compiled.

  $ rm generic.mjs
  $ midnite check generic.nite
  fun identity(x : a) : a
  fun compose(f : (a) uses e -> b, g : (c) uses e -> a) : (c) uses e -> b
  fun twice(f : (a) uses e -> a, x : a) uses e : a
  fun apply(f : (a) -> b, x : a) : b
  main : Int
  $ test -e generic.mjs
  [1]

A program can declare types of its own, build their values with constructors
and take them apart with `match`.

  $ midnite run shapes.nite
  10

Checking a program lists its types as well. A type with more than one
constructor has a line for each, the way a file is laid out, whether the
file has a `|` in front of the first one, as this one has, or not.

  $ midnite check shapes.nite
  type Shape =
    | Circle(Int)
    | Rectangle(Int, Int)
  # derives Eq
  type Tree<a> =
    | Leaf
    | Node(Tree<a>, a, Tree<a>)
  # derives Eq where a : Eq
  fun area(shape : Shape) : Int
  fun insert(tree : Tree<Int>, value : Int) : Tree<Int>
  fun smallest(tree : Tree<a>) : Option<a>
  fun with_default(option : Option<a>, fallback : a) : a
  main : Int

A constructor is exported like any other declaration. One that carries data
is a JavaScript function, and one that carries none is a value. `Some` and
`None` are not declared here: they are the standard library's, and a value
built with them is the same wherever it comes from.

  $ midnite build shapes.nite
  Compiled shapes.nite to shapes.mjs
  $ node --input-type=module -e '
  > import { Circle, Rectangle, Leaf, area, insert, smallest, with_default } from "./shapes.mjs";
  > console.log(area(Circle(2n)), area(Rectangle(2n, 3n)));
  > const some = smallest(insert(insert(Leaf, 5n), 3n));
  > console.log(some.$, some.$0);
  > console.log(with_default(smallest(Leaf), "empty"));
  > '
  12n 6n
  Some 3n
  empty

A `main` of a declared type is printed the way it is written. A function
inside it is not written out.

  $ midnite run show.nite
  Report(Some(Rectangle(2.0, 3.5)), -2, True, <function>)

The data of a constructor can have names. A value is then built and matched
by name, in the order the type declares the names, and a variable with the
name of a field stands for both. It is printed with the names.

  $ midnite run records.nite
  Report(shapes = [Circle(centre = Point(x = 0.0, y = 0.0), radius = 1.5), Box(from = Point(x = 0.0, y = 0.0), to = Point(x = 4.0, y = 0.0))], widths = [3.0, 4.0])
  $ midnite check records.nite
  type Point = Point(x : Float64, y : Float64)
  type Shape =
    | Circle(centre : Point, radius : Float64)
    | Box(from : Point, to : Point)
  fun moved(point : Point, dx : Float64) : Point
  fun width(shape : Shape) : Float64
  origin : Point
  shapes : List<Shape>
  main : Report
  type Report = Report(shapes : List<Shape>, widths : List<Float64>)

Without the names it is an error.

  $ midnite run unnamed.nite
  unnamed.nite:3:14: error: the data of `Point` is given by name
  
   3 | main = Point(0, 0)
     |              ^
  
  hint: write `Point(x = …, y = …)`
  
  midnite: could not compile unnamed.nite
  [123]

In JavaScript the names are gone: the value is the object it would be without
them, and its constructor takes the data in order.

  $ midnite build records.nite
  Compiled records.nite to records.mjs
  $ node --input-type=module -e '
  > import { Point, Box, moved, width } from "./records.mjs";
  > console.log(JSON.stringify(moved(Point(1, 2), 3)), width(Box(Point(0, 0), Point(4, 1))));
  > '
  {"$":"Point","$0":4,"$1":2} 4

A dot reads a field of a type with one constructor, and `..` copies a value
with some of its fields changed. What `label` reads from `user` is all that
says what a `user` is.

  $ midnite run fields.nite
  Report(place = Point(x = 3.5, y = 2.0), boss = "Ada", labels = ["(gone)", "Ada"], count = 3)
  $ midnite check fields.nite
  type Point = Point(x : Float64, y : Float64)
  type User = User(name : String, active : Bool, visits : Int)
  # derives Eq
  type Company = Company(name : String, owner : User)
  # derives Eq
  fun moved(point : Point, dx : Float64) : Point
  fun label(user : User) : String
  fun owner_of(company : Company) : String
  fun visited(user : User) : User
  ada : User
  acme : Company
  main : Report
  type Report = Report(place : Point, boss : String, labels : List<String>, count : Int)

When two records share a field name, the annotation goes in the definition,
not at the call site.

  $ midnite run shared.nite
  shared.nite:5:19: error: the `name` field could belong to `Company` or `User`
  
   5 | fun name_of(it) = it.name
     |                   ^^^^^^^
  
  hint: give `it` a type in `name_of`, for example `it : Company`
  
  midnite: could not compile shared.nite
  [123]

In JavaScript a field is read by its place, and an update is a new object:
the old one is as it was.

  $ midnite build fields.nite
  Compiled fields.nite to fields.mjs
  $ node --input-type=module -e '
  > import { Point, moved } from "./fields.mjs";
  > const point = Point(1, 2);
  > console.log(JSON.stringify(moved(point, 3)), JSON.stringify(point));
  > '
  {"$":"Point","$0":4,"$1":2} {"$":"Point","$0":1,"$1":2}

A `~` in front of a parameter gives it a name that every direct call must use,
and a variable with that name is passed with the `~` alone.

  $ midnite run padding.nite
  ["007", "...total"]
  $ midnite check padding.nite
  fun pad(text : String, ~width : Int, ~fill : String) : String
  fun column(text : String, ~width : Int) : String
  main : List<String>

A call that leaves the names out is an error.

  $ midnite run positional.nite
  positional.nite:4:17: error: the argument `width` of `pad` is passed by name
  
   4 | main = pad("7", 2, "0")
     |                 ^
  
  hint: write `pad("7", ~width = 2, ~fill = "0")`
  
  midnite: could not compile positional.nite
  [123]

The names are a check on the call and no more: in JavaScript the function
takes its arguments in order.

  $ midnite build padding.nite
  Compiled padding.nite to padding.mjs
  $ node --input-type=module -e '
  > import { pad } from "./padding.mjs";
  > console.log(pad("7", 2n, "0"));
  > '
  007

Two values of a declared type are equal when they were built by the same
constructor from equal parts. The same rule applies to opaque keys: two
NaNs give equal Float64 keys.

  $ midnite run equality.nite
  Answers(True, False, False, True, True)
  $ midnite build equality.nite
  Compiled equality.nite to equality.mjs
  $ node --input-type=module -e '
  > import { same, Rectangle } from "./equality.mjs";
  > import { Some, None } from "./midnite/Option.mjs";
  > const shape = Some(Rectangle(1n, 2n));
  > console.log(same(shape, shape), same(shape, Some(Rectangle(1n, 2n))), same(shape, Some(Rectangle(2n, 1n))), same(None, None));
  > '
  true true false true

A binary result prints its size and a short preview, not text or raw output.
Passing it through a JavaScript caller doesn't expose writable storage.

  $ cat > bytes.nite <<'EOF'
  > fun first(bytes) = Bytes.at(bytes, ~index = 0)
  > fun prefix(bytes) = Bytes.take(bytes, ~count = 2)
  > fun compact(part) = Bytes.concat([part])
  > main = Bytes.from_string(String.repeat("é", ~times = 32768))
  > EOF
  $ midnite check bytes.nite
  fun first(bytes : Bytes) : Option<Int>
  fun prefix(bytes : Bytes) : Bytes
  fun compact(part : Bytes) : Bytes
  main : Bytes
  $ midnite run bytes.nite
  <65536 bytes: C3 A9 C3 A9 C3 A9 C3 A9 C3 A9 C3 A9 C3 A9 C3 A9 …>
  $ midnite build bytes.nite
  Compiled bytes.nite to bytes.mjs
  $ node --input-type=module -e '
  > import { main, first, prefix } from "./bytes.mjs";
  > const part = prefix(main);
  > const exposed = Reflect.ownKeys(part).some(key =>
  >   ArrayBuffer.isView(part[key]) || part[key] instanceof ArrayBuffer);
  > console.log(exposed, Reflect.set(part, 0, 0), first(part).$0, first(main).$0);
  > '
  false false 195n 195n

A slice shares storage, but concatenating it on its own keeps just its bytes.
Measure the buffer at the decoder rather than depending on when Node runs GC.

  $ node --input-type=module -e '
  > globalThis.TextDecoder = class extends TextDecoder {
  >   decode(view) {
  >     console.log(view.byteLength, view.buffer.byteLength);
  >     return super.decode(view);
  >   }
  > };
  > const { main, prefix, compact } = await import("./bytes.mjs");
  > const { to_string } = await import("./midnite/Bytes.mjs");
  > const part = prefix(main);
  > to_string(part);
  > to_string(compact(part));
  > '
  2 65536
  2 2

A function can compare values of a type that it leaves open. What it needs of
that type is a constraint, written in a `where` clause or inferred, and
`check` prints it either way.

  $ midnite run constraints.nite
  14
  $ midnite check constraints.nite
  type Tree<a> =
    | Leaf
    | Node(Tree<a>, a, Tree<a>)
  # derives Eq where a : Eq
  fun max(a : t, b : t) : t where t : Comparable
  fun insert(tree : Tree<a>, value : a) : Tree<a> where a : Comparable
  fun contains(tree : Tree<a>, value : a) : Bool where a : Eq
  fun max_int(a : Int, b : Int) : Int
  fun max_float(a : Float64, b : Float64) : Float64
  fun max_string(a : String, b : String) : String
  fun insert_int(tree : Tree<Int>, value : Int) : Tree<Int>
  fun contains_int(tree : Tree<Int>, value : Int) : Bool
  main : Int

What a type is applied to stands between angle brackets, where it is declared
and where it is used, and `check` prints it that way. The `>` that closes
them can touch the `=` after it. Parentheses there, as other languages write
them, are an error that says what to write.

  $ cat > angles.nite << EOF
  > type Box<a>= Box(a)
  > fun unbox(box : Box<List<a>>) : List<a>=
  >   match box with | Box(inside) -> inside end
  > main : List<Int>= unbox(Box([1, 2]))
  > EOF
  $ midnite run angles.nite
  [1, 2]
  $ midnite check angles.nite
  type Box<a> = Box(a)
  # derives Eq where a : Eq
  fun unbox(box : Box<List<a>>) : List<a>
  main : List<Int>
  $ cat > round.nite << EOF
  > fun first(pairs : List(Pair(a, b))) : Option(a) = None
  > main = 1
  > EOF
  $ midnite check round.nite
  round.nite:1:23: error: the arguments of a type go in angle brackets
  
   1 | fun first(pairs : List(Pair(a, b))) : Option(a) = None
     |                       ^
  
  hint: write `List<Pair<a, b>>`
  
  midnite: could not compile round.nite
  [123]
  $ cat > names.nite << EOF
  > type Names = List<String>
  > main = 1
  > EOF
  $ midnite check names.nite
  names.nite:1:18: error: angle brackets apply a type, and what stands here is a constructor
  
   1 | type Names = List<String>
     |                  ^
  
  hint: if `List` is a constructor, its data goes in parentheses: `List(String)`; if `List<String>` is meant as a type, there are no type aliases, and a constructor gives it a name of its own: `Names(List<String>)`
  
  midnite: could not compile names.nite
  [123]

The caller supplies evidence even for numbers and strings. From JavaScript,
call a Midnite wrapper that fixes the constrained types.

  $ midnite build constraints.nite
  Compiled constraints.nite to constraints.mjs
  $ node --input-type=module -e '
  > import * as api from "./constraints.mjs";
  > console.log("max" in api, "insert" in api, "contains" in api);
  > const { max_int, max_float, max_string, insert_int, contains_int, Leaf } = api;
  > const tree = insert_int(Leaf, 3n);
  > console.log(max_int(1n, 2n), max_float(2.5, 1.5), max_string("b", "a"), contains_int(insert_int(tree, 1n), 1n), contains_int(tree, 4n));
  > '
  false false false
  2n 2.5 b true false

A use that does not meet a constraint is a type error.

  $ midnite run unmet.nite 2> unmet.txt
  [123]
  $ grep . unmet.txt
  unmet.nite:4:12: error: argument 1 of `max` must be a value whose type implements `Comparable`, but this is a Bool
   4 | main = max(True, False)
     |            ^^^^
  hint: there is no implementation of `Comparable` for `Bool`
  midnite: could not compile unmet.nite

A constructor can have the name of a JavaScript global, such as `Error`. The
module exports it under its own name, and JavaScript keeps its global.

  $ midnite run globals.nite
  Error(7)
  $ midnite build globals.nite
  Compiled globals.nite to globals.mjs
  $ node --input-type=module -e '
  > import { Error as Failure, Fine, halve } from "./globals.mjs";
  > for (const value of [halve(8n), halve(7n), Failure(1n), Fine(2n)]) {
  >   console.log(value.$, value.$0);
  > }
  > console.log(new Error("still the global").message);
  > '
  Fine 4n
  Error 7n
  Error 1n
  Fine 2n
  still the global

The conversions of `Float64` can be passed like any other functions.

  $ midnite run conversions.nite
  [Some(3), Some(-2), Some(0), None]

A program can work with text and with lists. A String is joined to another
with `<>`, a list is taken apart with `match`, and a function over a list works
for a list of anything.

  $ midnite run greetings.nite
  hello, Ada; hello, stranger; hello, Grace!
  $ midnite check greetings.nite
  fun length(list : List<a>) : Int
  fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
  fun contains?(list : List<a>, wanted : a) : Bool where a : Eq
  fun join(words : List<String>, separator : String) : String
  fun greeting(name : String) : String
  main : String

A `main` that is a String is printed as the text it is.

  $ midnite run text.nite
  café 😀
    a second line, with a "quote", a \ and a tab:	.

A String inside another value is printed the way it is written, and so is a
list.

  $ midnite run quoted.nite
  [Some("a \"quoted\" word"), Some("two\nlines, café"), Some(""), None]
  $ midnite run lists.nite
  Summary([1, 2, 3, 4], [[1.0, 2.5], []], ["7 and 2.0", "-1 and 0.30000000000000004"], True)
  $ midnite check lists.nite
  type Summary = Summary(List<Int>, List<List<Float64>>, List<String>, Bool)
  fun push(list : List<a>, element : a) : List<a>
  fun append(a : List<a>, b : List<a>) : List<a>
  fun same(a : a, b : a) : Bool where a : Eq
  fun same_int_lists(a : List<Int>, b : List<Int>) : Bool
  fun first(list : List<a>, otherwise : a) : a
  fun describe(n : Int, x : Float64) : String
  main : Summary

In JavaScript a String is a string, and a list is a chain of cells, each built
like a value of a declared type: `::` carries the first element and the rest,
and `[]` carries nothing. Appending, comparing and printing go along a list in
a loop, so a long list is no deeper than a short one.

  $ midnite build lists.nite
  Compiled lists.nite to lists.mjs
  $ node --input-type=module -e '
  > import { push, append, same_int_lists as same, first, describe } from "./lists.mjs";
  > const empty = { $: "[]" };
  > const digits = (_, value) => typeof value === "bigint" ? String(value) : value;
  > console.log(JSON.stringify(push(push(empty, 2n), 1n), digits), describe(3n, 4));
  > let long = empty;
  > for (let n = 0n; n < 200000n; n++) long = push(long, n);
  > console.log(first(append(long, long), -1n), same(append(long, long), append(long, long)), same(long, push(long, 0n)));
  > '
  {"$":"::","$0":"1","$1":{"$":"::","$0":"2","$1":{"$":"[]"}}} 3 and 4.0
  199999n true false
  $ midnite run long.nite
  True
