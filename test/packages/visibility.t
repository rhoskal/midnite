Two publishers share a source, a package name and a module name. The consumer
selects just the modules it wants. One supplier starts with an internal Table.

  $ mkdir -p client/src client/first/src client/second/src
  $ cd client
  $ cat > first/midnite.toml <<'EOF'
  > [package]
  > name = "garden/rows"
  > workspace = ".."
  > exposes = ["Table"]
  > EOF
  $ cat > first/src/Table.nite <<'EOF'
  > module Table exposing (Row, row, read)
  > type Row = Row(Int)
  > fun row(n) = Row(n)
  > fun read(item) = let Row(n) = item in n
  > EOF
  $ cat > second/src/Table.nite <<'EOF'
  > module Table exposing (Row, row, read)
  > type Row = Row(Int)
  > fun row(n) = Row(n + 10)
  > fun read(item) = let Row(n) = item in n
  > EOF
  $ cat > second/src/Codec.nite <<'EOF'
  > module Codec exposing (encode)
  > import Table
  > fun encode(n) = Table.read(Table.row(n))
  > EOF
  $ supplier() {
  >   cat > second/midnite.toml <<EOF
  > [package]
  > name = "work-shop/rows"
  > workspace = ".."
  > exposes = [$1]
  > EOF
  > }
  $ consumer() {
  >   cat > midnite.toml <<EOF
  > [package]
  > name = "local/client"
  > exposes = []
  > [workspace]
  > "garden/rows" = "first"
  > "work-shop/rows" = "second"
  > [dependencies]
  > "garden/rows" = { $1 }
  > "work-shop/rows" = { $2 }
  > EOF
  > }
  $ supplier '"Codec"'
  $ consumer 'modules = ["Table"]' 'modules = ["Codec"]'
  $ cat > src/main.nite <<'EOF'
  > import Table
  > import Codec
  > main = Pair(Table.read(Table.row(1)), Codec.encode(2))
  > EOF
  $ midnite run src/main.nite
  Pair(1, 12)

An unchanged import still resolves after the supplier adds an export. Only
selecting both modules under the same spelling should fail.

  $ mkdir previous
  $ cp -R second/src previous/
  $ printf '[package]\nname = "work-shop/rows"\nexposes = ["Codec"]\n' > previous/midnite.toml
  $ supplier '"Codec", "Table"'
  $ midnite package diff previous second
  work-shop/rows: additions only (minor candidate)
    addition: added module `Table`
  $ midnite run src/main.nite
  Pair(1, 12)
  $ consumer 'modules = ["Table"]' 'modules = ["Codec", "Table"]'
  $ midnite check src/main.nite
  $TESTCASE_ROOT/client/midnite.toml:9:42: error: both `garden/rows` and `work-shop/rows` supply `Table`
  
   9 | "work-shop/rows" = { modules = ["Codec", "Table"] }
     |                                          ^^^^^^^
  
   8 | "garden/rows" = { modules = ["Table"] }
     |                              ^^^^^^^ first selection here
  
  hint: set `prefix` on one dependency and import its modules with that prefix
  
  midnite: could not compile src/main.nite
  [123]

Model qualifying every import instead. Give each supplier a prefix and
make its entire export list visible, updating the selection along with the
supplier to simulate automatic visibility. The source survives the upgrade,
but now even Codec, which never collided, needs a qualified import.

  $ qualified() {
  >   supplier "$1"
  >   consumer 'modules = ["Table"], prefix = "Garden"' "modules = [$1], prefix = \"Other\""
  > }
  $ cat > src/qualified.nite <<'EOF'
  > import Garden.Table as Table
  > import Other.Codec as Codec
  > main = Pair(Table.read(Table.row(1)), Codec.encode(2))
  > EOF
  $ qualified '"Codec"'
  $ midnite run src/qualified.nite
  Pair(1, 12)
  $ qualified '"Codec", "Table"'
  $ midnite run src/qualified.nite
  Pair(1, 12)

With explicit selection the consumer can qualify just one dependency.
The two identical-looking types are nominal, and diagnostics use local aliases.

  $ consumer 'modules = ["Table"]' 'modules = ["Codec", "Table"], prefix = "Other"'
  $ cat > src/main.nite <<'EOF'
  > import Table
  > import Other.Table as T
  > import Other.Codec as Codec
  > main = Pair(Table.read(Table.row(1)), T.read(T.row(2)) + Codec.encode(3))
  > EOF
  $ midnite run src/main.nite
  Pair(1, 25)
  $ cat > src/wrong.nite <<'EOF'
  > import Table
  > import Other.Table as T
  > main = Table.read(T.row(1))
  > EOF
  $ midnite check src/wrong.nite
  src/wrong.nite:3:19: error: argument 1 of `Table.read` must be a Table.Row, but this is a T.Row
  
   3 | main = Table.read(T.row(1))
     |                   ^^^^^^^^
  
  hint: `garden/rows` and `work-shop/rows` each define their own `Table.Row`; use the same package on both sides or convert between the types
  
  midnite: could not compile src/wrong.nite
  [123]

Even under a list and two local aliases, the hint names both suppliers.

  $ cat > src/nested.nite <<'EOF'
  > import Table as Left
  > import Other.Table as Right
  > fun read(rows) = List.map(rows, Left.read)
  > main = read([Right.row(1)])
  > EOF
  $ midnite check src/nested.nite
  src/nested.nite:4:13: error: argument 1 of `read` must be a List<Left.Row>, but this is a List<Right.Row>
  
   4 | main = read([Right.row(1)])
     |             ^^^^^^^^^^^^^^
  
  hint: `garden/rows` and `work-shop/rows` each define their own `Table.Row`; use the same package on both sides or convert between the types
  
  midnite: could not compile src/nested.nite
  [123]

Neither a prefix nor a dependency on the same workspace grants access to a
module that its supplier hasn't exposed.

  $ supplier '"Codec"'
  $ midnite check src/main.nite
  $TESTCASE_ROOT/client/midnite.toml:9:42: error: package `work-shop/rows` does not expose `Table`
  
   9 | "work-shop/rows" = { modules = ["Codec", "Table"], prefix = "Other" }
     |                                          ^^^^^^^
  
  midnite: could not compile src/main.nite
  [123]

Manifest-directed reads cannot follow a linked file out of the dependency.

  $ supplier '"Codec", "Table"'
  $ mv second/src/Table.nite outside.nite
  $ ln -s ../../outside.nite second/src/Table.nite
  $ midnite check src/main.nite
  src/main.nite:2:8: error: could not read the module `Other.Table`: expected a physical path to a singly linked regular file
  
   2 | import Other.Table as T
     |        ^^^^^^^^^^^
  
  midnite: could not compile src/main.nite
  [123]
  $ midnite package check second
  $TESTCASE_ROOT/client/second/src/Codec.nite:2:8: error: could not read the module `Table`: expected a physical path to a singly linked regular file
  
   2 | import Table
     |        ^^^^^
  
  midnite: could not check package in second
  [123]
