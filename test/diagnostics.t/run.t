Two definitions can share a line. The new one is underlined first.

  $ cat > shadow.nite <<'EOF'
  > fun process(items, count) = let count = List.length(items) in count
  > EOF
  $ midnite check shadow.nite 2> shadow.txt
  [123]
  $ grep . shadow.txt
  shadow.nite:1:33: error: `count` is already defined
   1 | fun process(items, count) = let count = List.length(items) in count
     |                                 ^^^^^
     |                    ^^^^^ defined here
  hint: give this definition a different name
  midnite: could not compile shadow.nite

A conflicting import points back to the name the first import brought in.

  $ cat > clash.nite <<'EOF'
  > import Int exposing (to_string)
  > import Float exposing (to_string)
  > main = 0
  > EOF
  $ midnite check clash.nite 2> clash.txt
  [123]
  $ grep . clash.txt
  clash.nite:2:24: error: `to_string` is already imported
   2 | import Float exposing (to_string)
     |                        ^^^^^^^^^
   1 | import Int exposing (to_string)
     |                      ^^^^^^^^^ imports `to_string` from `Int`
  hint: leave it out of this list and write `Float.to_string` for this one
  midnite: could not compile clash.nite

If the signature promises any type, show the constraint the comparison needs.

  $ cat > same.nite <<'EOF'
  > fun same(left : a, right : a) = left == right
  > EOF
  $ midnite check same.nite 2> same.txt
  [123]
  $ grep . same.txt
  same.nite:1:33: error: `a` can be any type, but `==` needs `Eq`
   1 | fun same(left : a, right : a) = left == right
     |                                 ^^^^
  hint: add `where a : Eq` to the signature of `same`
  midnite: could not compile same.nite

If the type is unknown, show an annotation for one side instead.

  $ midnite run compare.nite
  compare.nite:1:11: error: `==` needs a type for `a` in `Option<a>`
  
   1 | main = if None == None then 1 else 0
     |           ^^^^
  
  hint: give one side a type, for example `x : Option<Int> = None`, or use `match` instead
  
  midnite: could not compile compare.nite
  [123]

A `match` that leaves a case out is rejected, with a value that would get
past it.

  $ midnite run missing_case.nite
  missing_case.nite:4:3: error: this `match` does not cover every case: nothing matches `Dot`
  
   4 |   match shape with
     |   ^^^^^
  
  hint: add a branch for it, or finish with `| _ -> …` to match whatever is left
  
  midnite: could not compile missing_case.nite
  [123]

Brackets match a list of one length, so a `match` on a list needs a branch
with `::` or with a name to cover the longer ones.

  $ midnite run rest.nite
  rest.nite:2:3: error: this `match` does not cover every case: nothing matches `_ :: _ :: _`
  
   2 |   match list with
     |   ^^^^^
  
  hint: add a branch for it, or finish with `| _ -> …` to match whatever is left
  
  midnite: could not compile rest.nite
  [123]

An empty list at the top level needs an element type.

  $ midnite run empty.nite
  empty.nite:1:1: error: the empty list `empty` needs an element type
  
   1 | empty = []
     | ^^^^^
  
  hint: try `empty : List<Int> = []`, or write `[]` where you need it
  
  midnite: could not compile empty.nite
  [123]

Equality is unavailable even if only one constructor can hold a function.

  $ midnite run handlers.nite
  handlers.nite:3:45: error: `==` can't compare values of type `Handler`
  
   3 | fun same(a : Handler, b : Handler) : Bool = a == b
     |                                             ^
  
  hint: the `Handler` constructor can hold functions; compare their results instead
  
  midnite: could not compile handlers.nite
  [123]

A parse error can carry a hint.

  $ midnite build parse_error.nite
  parse_error.nite:3:13: error: expected `=` after `b`, but found `in`
  
   3 |     sum = a b
     |             ^
  
  hint: if `b` was meant to continue the expression before it, an operator or `,` is missing
  
  midnite: could not compile parse_error.nite
  [123]
  $ test -e parse_error.mjs
  [1]

Point at the Int the hint suggests converting, not the price on the right.

  $ cat > total.nite <<'EOF'
  > quantity = 3
  > price = 19.99
  > main = quantity * price
  > EOF
  $ midnite check total.nite 2> total.txt
  [123]
  $ grep . total.txt
  total.nite:3:8: error: `*` needs two numbers of the same type, but the left side is an Int and the right side is a Rational
   3 | main = quantity * price
     |        ^^^^^^^^
  hint: convert this Int with `Int.to_rational(…)`
  midnite: could not compile total.nite

A result annotation cannot turn exact division into approximate division.

  $ midnite run slash.nite 2> slash.txt
  [123]
  $ grep . slash.txt
  slash.nite:1:16: error: `main` is annotated as a Float, but its definition is a Rational
   1 | main : Float = 7 / 2
     |                ^^^^^
  hint: `/` gives a Rational; use `/.` for a Float
  midnite: could not compile slash.nite

A call with a safe input doesn't justify an unguarded definition. Point to
its divisor, and distinguish an unknown value from a known zero.

  $ echo 'fun divide(x : Int, y : Int) = x / y' > unsafe.nite
  $ echo 'main = divide(7, 2)' >> unsafe.nite
  $ midnite check unsafe.nite 2> unsafe.txt
  [123]
  $ grep . unsafe.txt
  unsafe.nite:1:36: error: the divisor of `/` might be zero
   1 | fun divide(x : Int, y : Int) = x / y
     |                                    ^
  hint: check `y /= 0` or use `Rational.divide(…)` to handle zero; use `assert` only for an internal invariant
  midnite: could not compile unsafe.nite
  $ echo 'main = 10 mod (3 - 3)' > zero.nite
  $ midnite build zero.nite 2> zero.txt
  [123]
  $ grep . zero.txt
  zero.nite:1:15: error: the divisor of `mod` is zero
   1 | main = 10 mod (3 - 3)
     |               ^^^^^^^
  hint: use a nonzero divisor or handle `None` from `Int.modulo(…)`
  midnite: could not compile zero.nite
  $ test ! -e zero.mjs

Point out strings and lists written the way another language writes them:
single quotes, a value put into a string, `+` to join two strings, semicolons
between the elements of a list and one colon in front of a list. A column
counts characters, so text that is not ASCII does not move the marker.

  $ midnite run quotes.nite
  quotes.nite:1:8: error: `'hello'` is not a string in Midnite; write `"hello"`, with double quotes
  
   1 | main = 'hello'
     |        ^^^^^^^
  
  midnite: could not compile quotes.nite
  [123]
  $ midnite run interpolation.nite
  interpolation.nite:3:16: error: `${` does not put a value into a string; join the parts with `<>`, as in `"hello, " <> name`, or write `\u{24}{` for the two characters themselves
  
   3 | main = "héllo, ${name}"
     |                ^^
  
  midnite: could not compile interpolation.nite
  [123]
  $ midnite run plus.nite
  plus.nite:3:8: error: `+` needs a number, but this is a String
  
   3 | main = "hello, " + name
     |        ^^^^^^^^^
  
  hint: `+` works on numbers; use `<>` to join Strings
  
  midnite: could not compile plus.nite
  [123]
  $ midnite run semicolons.nite
  semicolons.nite:1:10: error: the elements of a list are separated by `,`, not `;`
  
   1 | main = [1; 2; 3]
     |          ^
  
  hint: write a comma, as in `[1, 2, 3]`
  
  midnite: could not compile semicolons.nite
  [123]
  $ midnite run colon.nite
  colon.nite:4:22: error: `:` is not an operator in Midnite; write `::` to put an element in front of a list
  
   4 |   | x :: xs -> x * 2 : double(xs)
     |                      ^
  
  midnite: could not compile colon.nite
  [123]

So is a match written the way another language writes it.

  $ midnite run case_of.nite
  case_of.nite:2:3: error: `case` is not a keyword in Midnite; a match is written `match … with | pattern -> … end`
  
   2 |   case Some(1) of
     |   ^^^^
  
  midnite: could not compile case_of.nite
  [123]
