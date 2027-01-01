A program can be several files. A file that starts with a header is a module,
and a file reaches the names of a module it imports. A type that the import
lists is printed by its own name, and any other with its module in front.

  $ midnite run geometry/report.nite
  Report(UserId.UserId(7), [Circle(1.0), Rectangle(2.0, 3.0)], ["a circle", "a rectangle"], 9.0, True)
  $ midnite check geometry/report.nite
  type Report = Report(UserId.UserId, List<Shape>, List<String>, Float, Bool)
  # derives Eq
  owner : UserId.UserId
  shapes : List<Shape>
  drawing : Drawing.Drawing
  fun names(remaining : List<Shape>) : List<String>
  main : Report

A module is found beside the file that the command names, wherever the
command runs.

  $ (cd geometry && midnite run report.nite)
  Report(UserId.UserId(7), [Circle(1.0), Rectangle(2.0, 3.0)], ["a circle", "a rectangle"], 9.0, True)

Building writes a JavaScript module for each file. One module imports another
by the name of its file, and exports what its header exposes, including
implicit implementations for other Midnite modules.

  $ mkdir out
  $ midnite build geometry/report.nite -o out/app.mjs
  Compiled geometry/report.nite to out/app.mjs
  $ ls out | LC_ALL=C sort
  Drawing.mjs
  Shape.mjs
  UserId.mjs
  app.mjs
  $ node --input-type=module -e '
  > import * as app from "./out/app.mjs";
  > import * as Drawing from "./out/Drawing.mjs";
  > import * as Shape from "./out/Shape.mjs";
  > import * as UserId from "./out/UserId.mjs";
  > for (const mod of [app, Drawing, Shape, UserId]) console.log(Object.keys(mod).join(" "));
  > console.log(Shape.area(Shape.Circle(2)), app.main.$);
  > '
  Report drawing main names owner shapes
  by main of_shapes total_area
  $eq$Shape Circle Rectangle area describe
  $impl$1 from_int to_int
  12 Report

The module of the entry cannot take the place of another module's.

  $ midnite build geometry/report.nite -o out/shape.mjs
  midnite: out/shape.mjs is where the module `Shape` of this program goes; choose another name with -o
  [123]

A module can be checked, built and run on its own. `midnite check` lists what
it keeps private too, and `midnite run` prints the `main` that it exposes.

  $ midnite check geometry/Drawing.nite
  type Drawing = Drawing(UserId, List<Shape.Shape>)
  fun by(owner : UserId, shapes : List<Shape.Shape>) : Drawing
  fun of_shapes(drawing : Drawing) : List<Shape.Shape>
  fun total_area(drawing : Drawing) : Float
  fun sum(shapes : List<Shape.Shape>, total : Float) : Float
  main : Drawing
  $ midnite run geometry/Drawing.nite
  Drawing(UserId.UserId(1), [Shape.Circle(1.0)])
  $ midnite build geometry/Shape.nite -o out/alone.mjs
  Compiled geometry/Shape.nite to out/alone.mjs
  $ midnite run geometry/UserId.nite
  geometry/UserId.nite:13:1: error: this file has no `main`
  
   13 | 
      | ^
  
  hint: add an entry point, for example `main : Int = 42`, and list `main` in the header: `midnite run` uses the `main` that a module exposes
  
  midnite: could not compile geometry/UserId.nite
  [123]

What a module does not expose stays inside it: a value it keeps private, and
the constructors of a type it exposes by name only.

  $ midnite run geometry/private.nite
  geometry/private.nite:3:14: error: `Shape` does not expose `three`
  
   3 | main = Shape.three
     |              ^^^^^
  
  hint: `three` is private to `Shape`; to use it in another file, add it to the list in `module Shape exposing (…)`
  
  midnite: could not compile geometry/private.nite
  [123]
  $ midnite run geometry/opaque.nite
  geometry/opaque.nite:3:15: error: the constructor `UserId` is private to `UserId`
  
   3 | main = UserId.UserId(7)
     |               ^^^^^^
  
  hint: `UserId` exposes the type `UserId` without its constructors, so only `UserId` can build a value of it or take one apart; use the functions that `UserId` exposes for that
  
  midnite: could not compile geometry/opaque.nite
  [123]

An error in a module is reported with the source of its own file.

  $ midnite run broken/main.nite
  broken/Wrong.nite:5:16: error: argument 1 of `double` must be a number, but this is a String
  
   5 | limit = double("ten")
     |                ^^^^^
  
  midnite: could not compile broken/main.nite
  [123]
  $ test -e broken/main.mjs
  [1]

A module that is not there is reported with where it would be, and so is a
file whose name differs only in its capitals.

  $ midnite run geometry/missing.nite
  geometry/missing.nite:1:8: error: there is no module named `Colour`
  
   1 | import Colour
     |        ^^^^^^
  
  hint: it would be the file `geometry/Colour.nite`: a module is looked for in the directory of the file that the command names
  
  midnite: could not compile geometry/missing.nite
  [123]
  $ midnite run casing/main.nite
  casing/main.nite:1:8: error: there is no module named `Shape`
  
   1 | import Shape
     |        ^^^^^
  
  hint: there is a file `casing/shape.nite`, but a module has the name of its file letter for letter: rename the file to `Shape.nite`
  
  midnite: could not compile casing/main.nite
  [123]

A file with no header cannot be imported, a header has to name its file, and
two modules cannot import each other.

  $ midnite run broken/uses_plain.nite
  broken/uses_plain.nite:1:8: error: `broken/Plain.nite` has no header, so it cannot be imported
  
   1 | import Plain
     |        ^^^^^
  
  hint: a file that others import starts with what it exposes: add `module Plain exposing (…)` as its first line
  
  midnite: could not compile broken/uses_plain.nite
  [123]
  $ midnite run broken/misnamed.nite
  broken/Named.nite:1:8: error: this header names the module `Name`, but the file is `Named.nite`
  
   1 | module Name exposing (name)
     |        ^^^^
  
  hint: a module has the name of its file: write `module Named`, or rename the file to `Name.nite`
  
  midnite: could not compile broken/misnamed.nite
  [123]
  $ midnite run broken/cycle.nite
  broken/Pong.nite:3:8: error: this import closes a cycle: `Ping` imports `Pong` and `Pong` imports `Ping`
  
   3 | import Ping
     |        ^^^^
  
  hint: modules cannot import each other: declare what needs each other in one module, or move what both need into a module that both import
  
  midnite: could not compile broken/cycle.nite
  [123]

The standard library comes with the compiler. `Option` and `Result` are in
every file without an import, and a function of `Int` or `Float` is written
with its module in front.

  $ midnite run library/halves.nite
  Summary(Ok(4), Err("7 is odd"), Some(3.0), None)
  $ midnite check library/halves.nite
  type Summary = Summary(Result<Int, String>, Result<Int, String>, Option<Float>, Option<Float>)
  # derives Eq
  fun half(n : Int) : Result<Int, String>
  fun first(list : List<a>) : Option<a>
  fun or_zero(result : Result<Int, a>) : Int
  main : Summary

An import of one of those modules adds names that are then written on their
own. Without one, a program is free to use such a name for something else.

  $ midnite run library/listed.nite
  33.0
  $ midnite run library/rounding.nite
  3.0

Building writes the modules of the standard library that the program builds
values with into `midnite`, beside the output. A function that the compiler
supplies is compiled where it is called, so `Int` has no file.

  $ mkdir halves
  $ midnite build library/halves.nite -o halves/halves.mjs
  Compiled library/halves.nite to halves/halves.mjs
  $ find halves -type f | LC_ALL=C sort
  halves/halves.mjs
  halves/midnite/Option.mjs
  halves/midnite/Result.mjs
  $ node --input-type=module -e '
  > import { half, first, or_zero } from "./halves/halves.mjs";
  > import { Ok, Err } from "./halves/midnite/Result.mjs";
  > const digits = (_, value) => typeof value === "bigint" ? String(value) : value;
  > console.log(JSON.stringify([half(8n), half(7n), first(Err("no")), or_zero(Ok(5n))], digits));
  > '
  [{"$":"Ok","$0":"4"},{"$":"Err","$0":"7 is odd"},{"$":"Some","$0":"no"},"5"]

A program that builds no value of those types is still one file.

  $ mkdir listed
  $ midnite build library/listed.nite -o listed/listed.mjs
  Compiled library/listed.nite to listed/listed.mjs
  $ find listed -type f | LC_ALL=C sort
  listed/listed.mjs

The output cannot have the name of that directory.

  $ midnite build library/halves.nite -o halves/midnite
  midnite: halves/midnite is where the modules of the standard library go; choose another name with -o
  [123]

A function of the standard library is not in scope without its module, an
import that adds nothing is left out, and a name that every file has cannot be
declared again.

  $ midnite run library/flat.nite
  library/flat.nite:1:8: error: there is no function named `round` in scope
  
   1 | main = round(2.5)
     |        ^^^^^
  
  hint: `Float` and `Rational` each expose a `round`: write `Float.round` or `Rational.round`
  
  midnite: could not compile library/flat.nite
  [123]
  $ midnite run library/redundant.nite
  library/redundant.nite:1:8: error: `Float` is imported in every file
  
   1 | import Float
     |        ^^^^^
  
  hint: leave this line out; to use a name of `Float` without the module in front, list it, as in `import Float exposing (acos)`
  
  midnite: could not compile library/redundant.nite
  [123]
  $ midnite run library/taken.nite
  library/taken.nite:1:19: error: the constructor `Ok` is already defined
  
   1 | type Validation = Ok | Invalid(String)
     |                   ^^
  
  hint: `Ok` is a constructor of `Result`, a type of the standard library that every file has without an import; give this one another name
  
  midnite: could not compile library/taken.nite
  [123]

A dot in the name of a module is a directory, from the directory of the file
that the command names. An import can give a module another name, and the
file then writes that one in front of the module's names.

  $ midnite run nested/solids.nite
  Report(Some(Circle(1.0)), [3.0, 4.0, 3.0], Geometry.Solid.Cube.Cube(2.0))
  $ midnite check nested/solids.nite
  type Report = Report(Option<Shape>, List<Float>, Geometry.Solid.Cube.Cube)
  # derives Eq
  box : Geometry.Solid.Cube.Cube
  shapes : List<Shape>
  main : Report

Building writes each module where its name puts it, and a module in a
directory goes back up for what it imports.

  $ midnite build nested/solids.nite -o nested_out/app.mjs
  Compiled nested/solids.nite to nested_out/app.mjs
  $ find nested_out -type f | LC_ALL=C sort
  nested_out/Geometry/Shape.mjs
  nested_out/Geometry/Solid/Cube.mjs
  nested_out/app.mjs
  nested_out/midnite/Function.mjs
  nested_out/midnite/Int.mjs
  nested_out/midnite/List.mjs
  nested_out/midnite/Option.mjs
  nested_out/midnite/Order.mjs
  nested_out/midnite/Pair.mjs
  nested_out/midnite/Rational.mjs
  $ node --input-type=module -e '
  > import { main } from "./nested_out/app.mjs";
  > import { volume, Cube } from "./nested_out/Geometry/Solid/Cube.mjs";
  > console.log(main.$, volume(Cube(3)));
  > '
  Report 27

The output cannot have the name of a directory of the program.

  $ midnite build nested/solids.nite -o nested_out/Geometry
  midnite: nested_out/Geometry is the directory that the module `Geometry.Shape` of this program goes into; choose another name with -o
  [123]

Nor can a module of the program go where a module of the standard library
does, which a file system that ignores case would make one file of.

  $ midnite run nested/same_file.nite
  midnite: midnite/Option.mjs and Midnite/Option.mjs would be one file where a file system ignores case; give the module `Midnite.Option` another name
  [123]

The entry itself can clash with a standard module. Reject the build before
writing any files. With `-o` the two files can keep their names in different
directories.

  $ mkdir -p clash/Midnite
  $ printf 'module Midnite.Option exposing (main)\nmain = Some(1)\n' > clash/Midnite/Option.nite
  $ midnite build clash/Midnite/Option.nite
  midnite: clash/Midnite/Option.mjs is where the standard module `Option` goes; choose another name with -o
  [123]
  $ find clash -name '*.mjs'
  $ midnite build clash/Midnite/Option.nite -o clash/out/Option.mjs
  Compiled clash/Midnite/Option.nite to clash/out/Option.mjs
  $ node --input-type=module -e '
  > import { main } from "./clash/out/Option.mjs";
  > console.log(main.$, main.$0);
  > '
  Some 1n

The entry can be in a directory too. Its name says how far down it is, so
its path ends the way its name does, and the other modules are found from
the directory above.

  $ midnite run nested/Geometry/Demo.nite
  8.0
  $ (cd nested && midnite run ./Geometry/Demo.nite)
  8.0
  $ (cd nested/Geometry && midnite run Demo.nite)
  Demo.nite:1:8: error: this header names the module `Geometry.Demo`, but the file is `Demo.nite`
  
   1 | module Geometry.Demo exposing (main)
     |        ^^^^^^^^^^^^^
  
  hint: `Geometry.Demo` is the file `Geometry/Demo.nite` from the directory that holds the program: give the command the file as `Geometry/Demo.nite`, from that directory, or write `module Demo`
  
  midnite: could not compile Demo.nite
  [123]

Without `-o`, the JavaScript module of every file goes beside the file.

  $ midnite build nested/Geometry/Demo.nite
  Compiled nested/Geometry/Demo.nite to nested/Geometry/Demo.mjs
  $ find nested -name '*.mjs' | LC_ALL=C sort
  nested/Geometry/Demo.mjs
  nested/Geometry/Shape.mjs
  nested/Geometry/Solid/Cube.mjs
  $ node --input-type=module -e '
  > import { main } from "./nested/Geometry/Demo.mjs";
  > console.log(main);
  > '
  8

It is the whole path from the root that counts. `Local/Midnite/Option.mjs`
is distinct from `midnite/Option.mjs`, even when building from inside `Local`.

  $ mkdir -p deep/Local/Midnite
  $ printf 'module Local.Midnite.Option exposing (main)\nmain = Some(2)\n' > deep/Local/Midnite/Option.nite
  $ (cd deep/Local && midnite build ../Local/Midnite/Option.nite)
  Compiled ../Local/Midnite/Option.nite to ../Local/Midnite/Option.mjs
  $ node --input-type=module -e '
  > import { main } from "./deep/Local/Midnite/Option.mjs";
  > console.log(main.$, main.$0);
  > '
  Some 2n

The name that an import gives a module is its only name in the file, and the
last part of a name is not a name for the module without one.

  $ midnite run nested/full_name.nite
  nested/full_name.nite:3:8: error: `Geometry.Shape` is called `Shape` in this file
  
   3 | main = Geometry.Shape.area(Shape.unit)
     |        ^^^^^^^^^^^^^^
  
  hint: write `Shape.area`: the import gives the module that name, and it is its only name in this file
  
  midnite: could not compile nested/full_name.nite
  [123]
  $ midnite run nested/last_name.nite
  nested/last_name.nite:3:8: error: the module `Shape` is not imported
  
   3 | main = Shape.area(Geometry.Shape.unit)
     |        ^^^^^
  
  hint: this file imports `Geometry.Shape` under its whole name: write `Geometry.Shape.area`, or call the module `Shape` with `import Geometry.Shape as Shape`
  
  midnite: could not compile nested/last_name.nite
  [123]

A module that every file has keeps its name.

  $ midnite run nested/renamed.nite
  nested/renamed.nite:1:17: error: `Float` cannot be given another name
  
   1 | import Float as F
     |                 ^
  
  hint: every file has `Float` without an import, and it would still be there beside `F`; leave this line out, and write `Float.name` for a name of the module
  
  midnite: could not compile nested/renamed.nite
  [123]

A module that is not there is reported with the directory it would be in.

  $ midnite run nested/absent.nite
  nested/absent.nite:1:8: error: there is no module named `Geometry.Circle`
  
   1 | import Geometry.Circle
     |        ^^^^^^^^^^^^^^^
  
  hint: it would be the file `nested/Geometry/Circle.nite`: the dots in the name of a module are directories, from the directory of the file that the command names
  
  midnite: could not compile nested/absent.nite
  [123]

A module without doc comments has its declarations, and a type that keeps
its constructors to itself is shown without them.

  $ midnite docs geometry/Drawing.nite -o reference/geometry --format markdown
  Documented geometry/Drawing.nite in reference/geometry
  $ ls reference/geometry | LC_ALL=C sort
  Drawing.md
  Shape.md
  UserId.md
  index.md
  $ cat reference/geometry/UserId.md
  # UserId
  
  - `UserId`
  - `from_int`
  - `to_int`
  
  ## `UserId`
  
  ```midnite
  type UserId
  implement Eq for UserId
  ```
  
  ## `from_int`
  
  ```midnite
  fun from_int(number : Int) : UserId
  ```
  
  ## `to_int`
  
  ```midnite
  fun to_int(id : UserId) : Int
  ```
