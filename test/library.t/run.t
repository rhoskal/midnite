Every file has `List` and `String`. A function that may have no answer
gives an `Option`.

  $ midnite run library/lists.nite
  Report([[1, 4, 9, 16, 25, 36, 49, 64, 81, 100], [2, 4, 6, 8, 10], [10, 9, 8, 7, 6, 5, 4, 3, 2, 1], [1, 2, 3], [8, 9, 10], [], [], [1, 2, 3], [], [-1, 0, 1]], [Some(1), Some(10), Some(2), Some(1), Some(10), None, None, Some(5), None, None], [False, True, True, False, True, False, False, True], [10, 0, 55], ["1, 2, 3, 4, 5, 6, 7, 8, 9, 10", "only", "", ">abc"])
  $ midnite check library/lists.nite
  type Report = Report(List<List<Int>>, List<Option<Int>>, List<Bool>, List<Int>, List<String>)
  numbers : List<Int>
  fun even?(n : Int) : Bool
  fun squares(list : List<Int>) : List<Int>
  fun second(list : List<a>) : Option<a>
  fun has_both?(list : List<a>, one : a, other : a) : Bool where a : Eq
  main : Report
  $ midnite run library/strings.nite
  yes no yes yes yes no yes no yes no yes yes
  =-=-=-=-=

What a function of the library works on comes first, and every other value
is given by name, so a call says what each of them is.

  $ cat > range.nite << EOF
  > main = List.range(1, 5)
  > EOF
  $ midnite run range.nite
  range.nite:1:22: error: the argument `through` of `List.range` is passed by name
  
   1 | main = List.range(1, 5)
     |                      ^
  
  hint: write `~through = …`
  
  midnite: could not compile range.nite
  [123]

A `|>` passes the value before it to the call after it, as the first argument
of that call, so a chain of calls reads from the top down. An argument with a
name keeps its name.

  $ midnite run library/pipes.nite
  2, 4, 6; 13; 1000000; two
  $ midnite check library/pipes.nite
  fun even?(n : Int) : Bool
  fun adder(n : Int) : (Int) -> Int
  fun evens(numbers : List<Int>) : String
  fun count(list : List<a>, so_far : Int) : Int
  main : String

The JavaScript is that of the calls, one inside the next, and a function that
calls itself through a pipe as the last thing it does goes round a loop.

  $ midnite build library/pipes.nite -o pipes/pipes.mjs
  Compiled library/pipes.nite to pipes/pipes.mjs
  $ grep -A 2 "^function evens" pipes/pipes.mjs
  function evens(numbers) {
    return $List.join($List.map($List.take($List.filter(numbers, even$q), 3n), (x) => String(x)), ", ");
  }
  $ grep -A 11 "^function count" pipes/pipes.mjs
  function count(list, so_far) {
    while (true) {
      if (list.$ === "[]") {
        return so_far;
      } else {
        const rest = list.$1;
        list = rest;
        so_far = $checked(so_far + 1n);
        continue;
      }
    }
  }

The call after `|>` needs parentheses, even with no other arguments.

  $ cat > bare.nite << EOF
  > main = [1, 2, 3] |> List.length
  > EOF
  $ midnite run bare.nite
  bare.nite:1:21: error: `List.length` needs parentheses after `|>`
  
   1 | main = [1, 2, 3] |> List.length
     |                     ^^^^^^^^^^^
  
  hint: write `[1, 2, 3] |> List.length()`; the pipe supplies the first argument
  
  midnite: could not compile bare.nite
  [123]

Show how to put the pipeline in parentheses before adding to its result.

  $ cat > after.nite << EOF
  > main = [1, 2, 3] |> List.length() + 1
  > EOF
  $ midnite run after.nite
  after.nite:1:21: error: `|>` needs a call on the right, not `List.length() + 1`
  
   1 | main = [1, 2, 3] |> List.length() + 1
     |                     ^^^^^^^^^^^^^^^^^
  
  hint: put the pipeline in parentheses before `+`: `([1, 2, 3] |> List.length()) + 1`
  
  midnite: could not compile after.nite
  [123]

A message counts the value before the `|>` among the arguments, and says that
it is there.

  $ cat > passes.nite << EOF
  > main = [1, 2, 3] |> List.length(1)
  > EOF
  $ midnite run passes.nite
  passes.nite:1:21: error: `List.length` takes 1 argument, but this call passes 2: the value before the `|>` and 1 between the parentheses
  
   1 | main = [1, 2, 3] |> List.length(1)
     |                     ^^^^^^^^^^^^^^
  
  midnite: could not compile passes.nite
  [123]

What other languages write for a pipe is an error that says what to write
here: a `|` on its own, a method, a function applied with an operator, and
two functions made into one.

  $ cat > bar.nite << EOF
  > main = [1, 2, 3] | List.length()
  > EOF
  $ midnite run bar.nite
  bar.nite:1:18: error: `|` is not an operator in Midnite; write `|>` to pass a value to a function, or `or` between two Bools
  
   1 | main = [1, 2, 3] | List.length()
     |                  ^
  
  midnite: could not compile bar.nite
  [123]
  $ cat > method.nite << EOF
  > numbers = [1, 2, 3]
  > 
  > main = numbers.take(2)
  > EOF
  $ midnite run method.nite
  method.nite:3:16: error: `numbers` is a List<Int>, not a record
  
   3 | main = numbers.take(2)
     |                ^^^^
  
  hint: write `List.take(numbers, ~count = 2)` or `numbers |> List.take(~count = 2)`
  
  midnite: could not compile method.nite
  [123]
  $ cat > applied.nite << EOF
  > fun double(n) = n * 2
  > 
  > main = double <| 3
  > EOF
  $ midnite run applied.nite
  applied.nite:3:15: error: `<|` is not an operator in Midnite; write the call with its parentheses, as in `f(x)`
  
   3 | main = double <| 3
     |               ^^
  
  midnite: could not compile applied.nite
  [123]
  $ cat > composed.nite << EOF
  > fun double(n) = n * 2
  > 
  > fun negate(n) = 0 - n
  > 
  > main = List.map([1, 2, 3], double >> negate)
  > EOF
  $ midnite run composed.nite
  composed.nite:5:35: error: `>>` is not an operator in Midnite
  
   5 | main = List.map([1, 2, 3], double >> negate)
     |                                   ^^
  
  hint: no operator makes one function of two: for `f >> g`, write `fn (x) -> g(f(x))`, or pipe a value through both, `x |> f() |> g()`
  
  midnite: could not compile composed.nite
  [123]

The value before a `|>` is the first argument, and nothing moves it.

  $ cat > mark.nite << EOF
  > main = 2 |> List.take([1, 2, 3], ~count = _)
  > EOF
  $ midnite run mark.nite
  mark.nite:1:43: error: `|>` passes the first argument, not the one marked `_`
  
   1 | main = 2 |> List.take([1, 2, 3], ~count = _)
     |                                           ^
  
  hint: call the function directly: `List.take([1, 2, 3], ~count = 2)`
  
  midnite: could not compile mark.nite
  [123]

`Option` and `Result` have functions too: a default for a value that is not
there, and a function over the one that is. For a `Result` that goes for the
error as well.

  $ midnite run library/options.nite
  Report([7, 0, 16, 4, -1], [Some("7"), None], [Ok("4"), Err("7 is odd"), Ok("4"), Err("no: 7 is odd")])
  $ midnite check library/options.nite
  type Report = Report(List<Int>, List<Option<String>>, List<Result<String, String>>)
  fun half(n : Int) : Result<Int, String>
  fun or_zero(option : Option<Int>) : Int
  fun explained(result : Result<a, String>) : Result<a, String>
  main : Report

`and_then` is for a next step that can fail in its turn: each module has
one, and a chain of them stops at the first step that has no answer.

  $ midnite run library/chains.nite
  Pair([Ok(5), Err("3 is odd"), Err("7 is odd")], ["bob", "nobody", "nobody"])
  $ midnite check library/chains.nite
  fun half(n : Int) : Result<Int, String>
  fun eighth(n : Int) : Result<Int, String>
  fun chosen(places : List<Int>, names : List<String>) : String
  main : Pair<List<Result<Int, String>>, List<String>>

What another language calls it is told the name here.

  $ cat > flat.nite << EOF
  > main = Some(1) |> Option.flat_map(fn (n) -> Some(n + 1))
  > EOF
  $ midnite run flat.nite
  flat.nite:1:26: error: the module `Option` has no value named `flat_map`
  
   1 | main = Some(1) |> Option.flat_map(fn (n) -> Some(n + 1))
     |                          ^^^^^^^^
  
  hint: the function is `Option.and_then`
  
  midnite: could not compile flat.nite
  [123]

A `Pair` is two values together, for a function that has two things to
return and for a `match` on two values at once. Every file has it.

  $ midnite run library/pairs.nite
  Pair([1, 2, 3, 4, 9, 10], Pair(1, 8))
  $ midnite check library/pairs.nite
  fun merge(left : List<a>, right : List<a>) : List<a> where a : Comparable
  fun bounds(first : a, rest : List<a>) : Pair<a, a> where a : Comparable
  main : Pair<List<Int>, Pair<Int, Int>>

Two values in parentheses are not a pair.

  $ cat > tuple.nite << EOF
  > main = (1, "one")
  > EOF
  $ midnite run tuple.nite
  tuple.nite:1:10: error: expected `)` to close this `(`, but found `,`
  
   1 | main = (1, "one")
     |          ^
  
  hint: parentheses around a value only group; two values together are a pair, written `Pair(first, second)`, and three or more belong in a type that names each one
  
  midnite: could not compile tuple.nite
  [123]

`List` has the functions with two things to return, and they return a pair:
`List.partition`, and `List.zip` with its opposite. A `zip` goes as far as the
shorter list.

  $ midnite run library/zipped.nite
  Report(halves = Pair([2, 4, 6], [1, 3, 5, 7]), none = Pair([], []), zipped = [Pair("a", 0), Pair("b", 1), Pair("c", 2)], shorter = [Pair(1, "a"), Pair(2, "b"), Pair(3, "c")], empty = [], unzipped = Pair(["a", "b", "c"], [0, 1, 2]))
  $ midnite check library/zipped.nite
  type Report = Report(halves : Pair<List<Int>, List<Int>>, none : Pair<List<Int>, List<Int>>, zipped : List<Pair<String, Int>>, shorter : List<Pair<Int, String>>, empty : List<Pair<Int, Int>>, unzipped : Pair<List<String>, List<Int>>)
  names : List<String>
  fun even?(n : Int) : Bool
  fun numbered(list : List<a>) : List<Pair<a, Int>>
  main : Report

A binding in a `let` block takes a value apart with the pattern on its left,
where that pattern matches every value: a pair, or a value of any type with
one constructor.

  $ midnite run library/apart.nite
  Pair("3 even, 4 odd", 25.0)
  $ midnite check library/apart.nite
  type Point = Point(x : Float, y : Float)
  fun even?(n : Int) : Bool
  fun describe(numbers : List<Int>) : String
  fun norm(point : Point) : Float
  main : Pair<String, Float>

`Unit` names no part, but each call still happens, once and in order. The
last call in the block can still go round a loop.

  $ midnite check library/unit.nite
  fun count_down(n : Int, step : (Int) uses e -> Unit) uses e : Unit
  main : Unit
  $ midnite run library/unit.nite
  Unit
  $ midnite build library/unit.nite -o unit/unit.mjs
  Compiled library/unit.nite to unit/unit.mjs
  $ node --input-type=module -e '
  > import { count_down, main } from "./unit/unit.mjs";
  > count_down(3n, n => { console.log(n); return main; });
  > '
  3n
  2n
  1n

With `=` the pattern must cover the whole answer, not just a success.

  $ midnite run library/some.nite
  library/some.nite:2:7: error: this pattern does not match every value: it leaves out `None`
  
   2 |   let Some(n) = List.first(numbers) in n
     |       ^^^^^^^
  
  hint: write `Some(value) <- …` to pass on `None` from this `let`, or use a `match` to handle both cases
  
  midnite: could not compile library/some.nite
  [123]

The names are constants in JavaScript, and nothing is tested.

  $ midnite build library/apart.nite -o apart/apart.mjs
  Compiled library/apart.nite to apart/apart.mjs
  $ grep -A 4 "^function norm" apart/apart.mjs
  function norm(point) {
    const x = point.$0;
    const y = point.$1;
    return x * x + y * y;
  }

`<-` binds a success. The first `None` or `Err` gives that `let` its answer.
The successes can all be different types. The errors cannot.

  $ midnite check library/fallible.nite
  fun dimensions(width : String, height : String) : Option<Pair<Int, Int>>
  type Problem =
    | First
    | Second
  fun pair_results(first : Result<a, b>, second : Result<c, b>) : Result<Pair<a, c>, b>
  fun divide(read : () uses e -> Result<String, a>, divisor : Int, note : (Option<Int>) uses e -> Unit) uses e : Result<Int, a>
  fun count_down(n : Int, step : (Int) uses e -> Result<Unit, a>) uses e : Result<Unit, a>
  main : Pair<List<Option<Pair<Int, Int>>>, List<Result<Pair<Int, String>, Problem>>>
  $ midnite run library/fallible.nite
  Pair([Some(Pair(3, 4)), None, None], [Ok(Pair(1, "a")), Err(First), Err(Second)])

A failed parse skips the division by zero, not the rest of the outer block.
A failed read skips both, and gives back the very same error.

  $ midnite build library/fallible.nite -o fallible/fallible.mjs
  Compiled library/fallible.nite to fallible/fallible.mjs
  $ node --input-type=module -e '
  > import { divide, First } from "./fallible/fallible.mjs";
  > import { Ok, Err } from "./fallible/midnite/Result.mjs";
  > import { Unit } from "./fallible/midnite/Unit.mjs";
  > const note = n => { console.log("note", n.$); return Unit; };
  > const missing = divide(() => { console.log("read"); return Ok("?"); }, 0n, note);
  > console.log(missing.$, missing.$0);
  > const error = Err(First);
  > console.log(divide(() => error, 0n, note) === error);
  > '
  read
  note None
  Ok 0n
  true

A final call after `Ok(Unit) <- …` is still a loop, and the first failure
stops it.

  $ node --input-type=module -e '
  > import { count_down, Second } from "./fallible/fallible.mjs";
  > import { Ok, Err } from "./fallible/midnite/Result.mjs";
  > import { Unit } from "./fallible/midnite/Unit.mjs";
  > let calls = 0;
  > const counted = count_down(100000n, n => { calls++; return Ok(Unit); });
  > console.log(counted.$, calls);
  > const stopped = count_down(3n, n => { console.log(n); return n === 2n ? Err(Second) : Ok(Unit); });
  > console.log(stopped.$, stopped.$0.$);
  > '
  Ok 100000
  3n
  2n
  Err Second

Where the error type changes, the arrow is where a choice has to be made.

  $ midnite check library/different_errors.nite 2> different_errors.txt
  [123]
  $ grep . different_errors.txt
  library/different_errors.nite:7:14: error: this step has error type `Problem`, but the rest of this `let` has error type `Invalid`
   7 |     Ok(text) <- input
     |              ^^
  hint: `<-` passes the error on unchanged; use `Result.map_error` to change it, or handle it with a `match`
  midnite: could not compile library/different_errors.nite

The library functions are written in Midnite, so a program that calls one
gets its module. `List` uses `Function.identity`, `Option` and `Pair`, so
it brings their modules. A search in a `String` is compiled where it is
called.

  $ mkdir lists strings
  $ midnite build library/lists.nite -o lists/lists.mjs
  Compiled library/lists.nite to lists/lists.mjs
  $ midnite build library/strings.nite -o strings/strings.mjs
  Compiled library/strings.nite to strings/strings.mjs
  $ find lists strings -type f | LC_ALL=C sort
  lists/lists.mjs
  lists/midnite/Function.mjs
  lists/midnite/List.mjs
  lists/midnite/Option.mjs
  lists/midnite/Order.mjs
  lists/midnite/Pair.mjs
  strings/midnite/Function.mjs
  strings/midnite/List.mjs
  strings/midnite/Option.mjs
  strings/midnite/Order.mjs
  strings/midnite/Pair.mjs
  strings/midnite/String.mjs
  strings/strings.mjs
  $ grep -e '^import' lists/lists.mjs lists/midnite/List.mjs strings/strings.mjs
  lists/lists.mjs:import * as $List from "./midnite/List.mjs";
  lists/midnite/List.mjs:import * as $Function from "./Function.mjs";
  lists/midnite/List.mjs:import * as $Option from "./Option.mjs";
  lists/midnite/List.mjs:import * as $Order from "./Order.mjs";
  lists/midnite/List.mjs:import * as $Pair from "./Pair.mjs";
  strings/strings.mjs:import * as $String from "./midnite/String.mjs";
  strings/strings.mjs:import * as $List from "./midnite/List.mjs";
  $ grep -A 2 'function framed' strings/strings.mjs
  function framed$q(text) {
    return text.startsWith("<") && text.endsWith(">");
  }

A function that returns a `Bool` can end its name in `?`, as the ones of the
library do and as `framed?` does here. No JavaScript name holds a `?`, so the
module exports it as `framed$q`.

  $ node --input-type=module -e '
  > import { framed$q } from "./strings/strings.mjs";
  > import { empty$q } from "./strings/midnite/List.mjs";
  > console.log(framed$q("<p>"), framed$q("p"), empty$q({ $: "[]" }));
  > '
  true false true

The `?` says that the function returns a `Bool`, and only a function has such
a name.

  $ midnite run library/longest.nite
  library/longest.nite:1:23: error: `longest?` ends in `?`, so it returns a Bool, but its body is an Int
  
   1 | fun longest?(words) = List.length(words)
     |                       ^^^^^^^^^^^^^^^^^^
  
  hint: a function whose name ends in `?` answers with `True` or `False`; leave the `?` out of the name if `longest?` is meant to return something else
  
  midnite: could not compile library/longest.nite
  [123]
  $ midnite run library/named.nite
  library/named.nite:1:1: error: `empty?` is a value, and only the name of a function can end in `?`
  
   1 | empty? = List.empty?([1])
     | ^^^^^^
  
  hint: a `?` says that a function returns a Bool, as in `fun empty?(…) = …`; name this one `empty`
  
  midnite: could not compile library/named.nite
  [123]

A name that another language has for one of them is told the function, a
function without its module is told the module, and brackets after a list are
told `List.at`.

  $ midnite run library/head.nite
  library/head.nite:1:13: error: the module `List` has no value named `head`
  
   1 | main = List.head([1, 2, 3])
     |             ^^^^
  
  hint: the function is `List.first`
  
  midnite: could not compile library/head.nite
  [123]
  $ midnite run library/length.nite
  library/length.nite:1:8: error: there is no function named `length` in scope
  
   1 | main = length([1, 2, 3])
     |        ^^^^^^
  
  hint: `List` and `String` each expose a `length`: write `List.length` or `String.length`
  
  midnite: could not compile library/length.nite
  [123]
  $ midnite run library/position.nite
  library/position.nite:3:15: error: Midnite doesn't support indexing with brackets
  
   3 | main = letters[1]
     |               ^
  
  hint: use `List.at(letters, ~index = 1)` for a list or `String.at` for text. The first index is 0; an invalid index gives `None`
  
  midnite: could not compile library/position.nite
  [123]

Only the standard library declares a function that the compiler supplies.

  $ midnite run library/foreign.nite
  library/foreign.nite:1:1: error: only the standard library can declare a foreign function
  
   1 | foreign fun sqrt(x : Float) : Float
     | ^^^^^^^
  
  hint: a foreign function is one that each backend of the compiler supplies; define `sqrt` in Midnite, with `fun sqrt(…) = …`
  
  midnite: could not compile library/foreign.nite
  [123]

Run the same regressions under different host zones. Reading an instant
requires an offset, never the host's time zone. Named zones use the
selected snapshot, not the host's rules.

  $ TZ=America/New_York midnite test ../Library/TimestampTest.nite > new_york
  $ TZ=Asia/Kathmandu midnite test ../Library/TimestampTest.nite > kathmandu
  $ diff new_york kathmandu
  $ TZ=UTC midnite test ../Library/TimeZoneTest.nite > utc
  $ TZ=Pacific/Apia midnite test ../Library/TimeZoneTest.nite > apia
  $ diff utc apia
