The two catalogued copies have the same scoped name, signatures and storage.
The entry directory decides which package is being checked, not which one
was encountered first. They are not releases of one another.

  $ midnite package check transfer/legacy
  Checked company:garden/stack: Stack
  $ midnite package check transfer/upstream
  Checked public:garden/stack: Stack
  $ midnite package diff transfer/legacy transfer/upstream
  midnite: cannot compare different packages: `company:garden/stack` and `public:garden/stack`
  [123]
  $ midnite package check transfer
  Checked shop/transfer: Main, Transfer
  $ midnite check transfer/src/Transfer.nite
  fun migrate(previous : Old.Stack<a>) : Stack.Stack<a>

The old package lists items in arrival order; the new one in pop order.
Substituting either implementation for the other changes the result.

  $ midnite run transfer/src/Main.nite
  Pair([1, 2, 3], [3, 2, 1])
  $ midnite test transfer/src/Main.nite --verbose
  PASS  TransferTest  1 test
  1 test passed
  1 documentation example passed
  $ midnite docs transfer/src/Main.nite --format markdown -o reference
  Documented transfer/src/Main.nite in reference
  $ ls reference | LC_ALL=C sort
  Main.md
  Transfer.md
  index.md
  $ midnite build transfer/src/Main.nite -o out/main.mjs
  Compiled transfer/src/Main.nite to out/main.mjs
  $ find out -type f ! -path 'out/midnite/*' | LC_ALL=C sort
  out/Transfer.mjs
  out/main.mjs
  out/midnite-packages/from/company/garden/stack/Stack.mjs
  out/midnite-packages/from/public/garden/stack/Stack.mjs
  $ midnite build transfer/src/Main.nite -o out/midnite-packages
  midnite: out/midnite-packages is where package dependencies go; choose another name with -o
  [123]

Model relocating one source without changing any package bytes. The checked
identities and generated files stay the same. This does not test authentication.

  $ cp -R transfer moved
  $ mv moved/legacy moved/mirror
  $ awk '{ sub(/"legacy"/, "\"mirror\""); print }' transfer/midnite.toml > moved/midnite.toml
  $ midnite package diff transfer/legacy moved/mirror
  company:garden/stack: no checked API changes (patch candidate)
  $ midnite package diff transfer moved
  shop/transfer: no checked API changes (patch candidate)
  $ midnite build moved/src/Main.nite -o other/main.mjs
  Compiled moved/src/Main.nite to other/main.mjs
  $ diff -r out other

Changing which authority supplies each import, even with identical local
spellings, changes the public argument and return types of migrate.

  $ mv moved/midnite.toml previous
  $ awk '/^\[dependencies\]/ { deps = 1 } deps { if (!sub(/company:/, "public:")) sub(/public:/, "company:") } { print }' previous > moved/midnite.toml
  $ midnite package diff transfer moved
  shop/transfer: review required
    review: `Transfer.migrate` changed its type

An in-place build used to overwrite this dependency with the entry on a
case-insensitive file system. Build from inside the module directory and
execute the built module, not the temporary layout used by `run`.

  $ entry=transfer/src/Sources/Company/Garden/Stack/Stack
  $ mkdir -p "$(dirname "$entry")"
  $ cat > "$entry.nite" <<'EOF'
  > module Sources.Company.Garden.Stack.Stack exposing (main)
  > import Legacy.Stack as Old
  > main = Old.to_list(Old.push(Old.empty(), 1)) == [1]
  > EOF
  $ (cd "$(dirname "$entry")" && midnite build Stack.nite)
  Compiled Stack.nite to Stack.mjs
  $ find transfer/src -name Stack.mjs | LC_ALL=C sort
  transfer/src/Sources/Company/Garden/Stack/Stack.mjs
  transfer/src/midnite-packages/from/company/garden/stack/Stack.mjs
  $ node --input-type=module -e "import { main } from './$entry.mjs'; console.log(main)"
  true

Passing a value across that boundary without migrating it is not a conversion.

  $ cat > transfer/src/client.nite <<'EOF'
  > import Legacy.Stack as Old
  > import Stack
  > main = Stack.push(Old.empty(), 1)
  > EOF
  $ midnite check transfer/src/client.nite 2> mismatch
  [123]
  $ grep . mismatch
  transfer/src/client.nite:3:19: error: argument 1 of `Stack.push` must be a Stack.Stack<a>, but this is an Old.Stack<b>
   3 | main = Stack.push(Old.empty(), 1)
     |                   ^^^^^^^^^^^
  hint: `public:garden/stack` and `company:garden/stack` each define their own `Stack.Stack`; use the same package on both sides or convert between the types
  midnite: could not compile transfer/src/client.nite

The definition in the entry file also has a package owner.

  $ cat > transfer/src/Stack.nite <<'EOF'
  > module Stack exposing (bad)
  > import Legacy.Stack as Old
  > type Stack<a> = Stack(List<a>)
  > bad : Stack<Int> = Old.empty()
  > EOF
  $ midnite check transfer/src/Stack.nite 2> local
  [123]
  $ grep 'hint:' local
  hint: `shop/transfer` and `company:garden/stack` each define their own `Stack.Stack`; use the same package on both sides or convert between the types
  $ rm transfer/src/Stack.nite

A second entry file cannot claim the same module identity beside src/. A
script there has no such identity and still sees the package's real modules.

  $ printf 'module Stack exposing (empty)\nempty = 1\n' > transfer/legacy/Stack.nite
  $ midnite check transfer/legacy/Stack.nite 2> misplaced
  [123]
  $ grep . misplaced
  transfer/legacy/Stack.nite:1:8: error: package `company:garden/stack` keeps its modules under `src/`
   1 | module Stack exposing (empty)
     |        ^^^^^
  hint: keep the module in `src/Stack.nite` or use a script without a header
  midnite: could not compile transfer/legacy/Stack.nite
  $ printf 'import Stack\nmain = Stack.push(Stack.empty(), 1)\n' > transfer/legacy/Stack.nite
  $ midnite check transfer/legacy/Stack.nite
  main : Stack.Stack<Int>

Even a script named like a dependency, or like a local module reached
through another import, does not occupy that module's place.

  $ cp transfer/legacy/Stack.nite transfer/Stack.nite
  $ midnite check transfer/Stack.nite
  main : Stack.Stack<Int>
  $ printf 'import Main\nmain = Main.orders([1, 2])\n' > transfer/Transfer.nite
  $ midnite run transfer/Transfer.nite
  Pair([1, 2], [2, 1])

Effect dispatch and constraint implementations both need the defining owner.
In particular, an implicit call to a provider is not an import by spelling.

  $ service() {
  >   cat > "transfer/$1/src/Service.nite" <<EOF
  > module Service exposing (Settings(..), Tag(..))
  > effect Settings = fun seed() : Int end
  > constraint Tag<a> = fun tag(item : a) : String end
  > implement Tag for Int = identify
  > fun identify(n) = "$1:" <> Int.to_string(n)
  > EOF
  > }
  $ service legacy
  $ service upstream
  $ for path in transfer/legacy/midnite.toml transfer/upstream/midnite.toml transfer/midnite.toml; do
  >   awk '{ sub(/\["Stack"\]/, "[\"Stack\", \"Service\"]"); print }' "$path" > updated && mv -f updated "$path"
  > done
  $ cat > transfer/src/client.nite <<'EOF'
  > import Legacy.Service as Old
  > import Service
  > fun combine() = Pair(Old.tag(Old.seed()), Service.tag(Service.seed()))
  > main = handle combine() with
  >   | Old.seed() -> 3
  >   | Service.seed() -> 5
  > end
  > EOF
  $ midnite run transfer/src/client.nite
  Pair("legacy:3", "upstream:5")
