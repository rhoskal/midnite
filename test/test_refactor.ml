open Alcotest
open Frontend
open Editor
open Refactor

let main = "/project/src/Main.nite"
let api = "/project/src/Geometry/Shape.nite"
let library = Standard_library.modules
let files = Loader.empty

let project root =
  check string "project" "/project" root;
  Ok []

let isolated _ = fail "no project scan for a local name"

(* Remove the cursor marker, then independently apply just the returned
   replacements. Every byte not covered by an edit must be left alone. *)
let inspect ?(path = main) ?(unsaved = []) ?(files = files)
    ?(project = isolated) marked run =
  let offset = String.index marked '$' in
  let original =
    String.sub marked 0 offset
    ^ String.sub marked (offset + 1) (String.length marked - offset - 1)
  in
  let unsaved = (path, original) :: unsaved in
  let cancelled () = false in
  match
    Analysis.refactor ~sources:None ~library ~files ~unsaved ~path ~project
      ~cancelled (fun t -> Some (run t offset))
  with
  | Some r -> r
  | None -> (
      match (Analysis.check ~library ~files ~unsaved ~entry:path).result with
      | Error (Diagnostic d) ->
          failf "%s: %s" (Common.Location.to_string d.location) d.message
      | _ -> fail "no analysis")

let apply t edits path =
  let text = Option.get (source t path) in
  List.fold_right
    (fun ({ at; text } : edit) original ->
      let { Common.Location.start; stop } = at.span in
      if at.filename <> path then original
      else
        String.sub original 0 start
        ^ text
        ^ String.sub original stop (String.length original - stop))
    edits text

let renamed t offset name =
  match rename t ~offset ~name with
  | Some (Ok edits) -> apply t edits
  | Some (Error e) -> fail e
  | None -> fail "no name here"

let change marked name expected =
  inspect marked (fun t offset ->
      check string name expected (renamed t offset name main))

let rejected t offset name =
  match rename t ~offset ~name with
  | Some (Error message) -> check bool "explained" true (message <> "")
  | _ -> failf "expected refusal for %s" name

let test_locals () =
  change
    {|fun resolve(item) = match item with
| Ok((value)) -> (v$alue)
| Err(value) -> value
end
main = resolve(Ok(42))|}
    "answer"
    {|fun resolve(item) = match item with
| Ok((answer)) -> (answer)
| Err(value) -> value
end
main = resolve(Ok(42))|};
  change
    "fun sum(x) = let fun lo$op(n) = if n == 0 then x else loop(n - 1) in \
     loop(x)\n\
     main = sum(1)"
    "go"
    "fun sum(x) = let fun go(n) = if n == 0 then x else go(n - 1) in go(x)\n\
     main = sum(1)";
  change
    "fun use(items) = List.map(items, fn ($n) -> fn (x) -> x + n)\nmain = 0"
    "delta"
    "fun use(items) = List.map(items, fn (delta) -> fn (x) -> x + delta)\n\
     main = 0";
  change "fun change(x) = let Some($n) <- x in Some(n + 1)\nmain = 0" "amount"
    "fun change(x) = let Some(amount) <- x in Some(amount + 1)\nmain = 0"

let test_capture () =
  (* These type variable captures pass type checking: a successful second
     check alone would still allow an unintended change to the signature. *)
  inspect "fun pair(x : $a, y : b) : Pair<a, b> = Pair(x, y)\nmain = pair(1, 2)"
    (fun t offset ->
      rejected t offset "b";
      check string "type variable"
        "fun pair(x : item, y : b) : Pair<item, b> = Pair(x, y)\n\
         main = pair(1, 2)"
        (renamed t offset "item" main));
  inspect "fun pair(x : a, y : $b) = Pair(x, y)\nmain = 0" (fun t offset ->
      rejected t offset "a");
  inspect "fun add($x) = let y = 0 in x + y\nmain = 0" (fun t offset ->
      rejected t offset "y");
  inspect "fun f(x) = x\nfun add($n) = f(n)\nmain = 42" (fun t offset ->
      rejected t offset "f")

let test_predicate () =
  (* A trailing ? declares a Bool result, even on an otherwise generic function. *)
  inspect "fun $id(x) = x\nmain = id(True)" (fun t offset ->
      rejected t offset "identity?");
  inspect "fun $id?(x) = x\nmain = id?(True)" (fun t offset ->
      rejected t offset "identity");
  (* The captured type is decided after checking the local helper. *)
  inspect "fun get(x) = let fun $read() = x in read()\nmain = get(True)"
    (fun t offset -> rejected t offset "read?");
  change "fun get(x) = let fun $read() = x in not read()\nmain = get(True)"
    "read?" "fun get(x) = let fun read?() = x in not read?()\nmain = get(True)";
  change "fun good?($n) = n > 0\nmain = good?(1)" "number"
    "fun good?(number) = number > 0\nmain = good?(1)";
  change "fun go$od?(n) = n > 0\nmain = good?(1)" "good"
    "fun good(n) = n > 0\nmain = good(1)"

let test_fixes () =
  let code =
    {|fun keep(x, _) =
  let
    fun $above(n, extra : Int) = n > x
  in List.map([x], fn (unused) -> above(x, 0))
main = keep(42, 0)|}
  in
  inspect code (fun t _ ->
      let selection =
        Common.Location.{ start = 0; stop = String.length code - 1 }
      in
      let actions = fixes t selection in
      check (list string) "current findings"
        [ "predicate-suffix"; "unused-parameter"; "unused-parameter" ]
        (List.map (fun a -> Semantics.Lint.id a.finding.rule) actions);
      let edits =
        List.concat_map (fun a -> a.edits) actions |> List.sort compare
      in
      check string "all affected references"
        {|fun keep(x, _) =
  let
    fun above?(n, _ : Int) = n > x
  in List.map([x], fn (_) -> above?(x, 0))
main = keep(42, 0)|}
        (apply t edits main));
  inspect "fun $ok(n) = n > 0\nfun ok?(n) = n == 0\nmain = 0" (fun t offset ->
      check int "no conflicting rename" 0
        (List.length (fixes t { start = offset; stop = offset })))

let test_fields () =
  let shape =
    "module Geometry.Shape exposing (Box(..))\n\
     type Box = Box(value : Int, size : Int)"
  in
  let other =
    ( "/project/src/Other.nite",
      "module Other exposing (Box(..))\ntype Box = Box(value : Int)" )
  in
  let client =
    {|import Geometry.Shape as S exposing (Box(..))
import Other as O
fun box(value) = S.Box(value, size = 1)
fun copy(b : Box, value) = Box(..b, value)
fun get(b) = let S.Box(value, _) = b in value
fun different(b : O.Box) = b.value
main = box(1).va$lue|}
  in
  inspect ~project
    ~unsaved:[ (api, shape); other ]
    client
    (fun t offset ->
      let updated = renamed t offset "item" in
      check string "field"
        "module Geometry.Shape exposing (Box(..))\n\
         type Box = Box(item : Int, size : Int)"
        (updated api);
      check string "unrelated field" (snd other) (updated (fst other));
      check string "the label, not its variable"
        {|import Geometry.Shape as S exposing (Box(..))
import Other as O
fun box(value) = S.Box(item = value, size = 1)
fun copy(b : Box, value) = Box(..b, item = value)
fun get(b) = let S.Box(item = value, _) = b in value
fun different(b : O.Box) = b.value
main = box(1).item|}
        (updated main));
  change
    "type Box = Box(value : Int)\n\
     fun get(b) = let Box(v$alue) = b in value\n\
     main = 0"
    "n"
    "type Box = Box(value : Int)\n\
     fun get(b) = let Box(value = n) = b in n\n\
     main = 0";
  change "fun sum(~n) = if n == 0 then n else sum(~$n)\nmain = 0" "count"
    "fun sum(~count) = if count == 0 then count else sum(~count)\nmain = 0"

let test_namespaces () =
  let header =
    "module Geometry.Shape exposing (Box(..))\ntype Box = Box(Int)"
  in
  let run source name typ ctor =
    inspect ~project
      ~unsaved:[ (api, header) ]
      source
      (fun t offset ->
        let updated = renamed t offset name in
        check string "declaration"
          (Printf.sprintf
             "module Geometry.Shape exposing (%s(..))\ntype %s = %s(Int)" typ
             typ ctor)
          (updated api);
        check string "import and uses"
          (Printf.sprintf
             "import Geometry.Shape as S exposing (%s(..))\n\
              main : S.%s = S.%s(1)"
             typ typ ctor)
          (updated main))
  in
  run "import Geometry.Shape as S exposing ($Box(..))\nmain : S.Box = S.Box(1)"
    "Container" "Container" "Box";
  run "import Geometry.Shape as S exposing (Box(..))\nmain : S.Box = S.$Box(1)"
    "Make" "Box" "Make";
  change
    "effect Clock = fun $now() : Int end\n\
     main = handle now() with | now() -> 42 end"
    "read"
    "effect Clock = fun read() : Int end\n\
     main = handle read() with | read() -> 42 end"

let test_clients () =
  let shape = "module Geometry.Shape exposing (zero)\nzero = 0" in
  let middle = "/project/src/Middle.nite" in
  let user =
    "module Middle exposing (value)\n\
     import Geometry.Shape as $S\n\
     value = S.zero"
  in
  let bridge =
    ( "/project/src/Bridge.nite",
      "module Bridge exposing (value)\nimport Middle\nvalue = Middle.value" )
  in
  let client =
    "import Bridge\nimport Original\nmain = Bridge.value + Original.zero"
  in
  let original =
    ("/project/src/Original.nite", "module Original exposing (zero)\nzero = 0")
  in
  inspect ~path:middle ~project
    ~unsaved:[ (api, shape); (main, client); bridge; original ]
    user
    (fun t offset ->
      rejected t offset "Original";
      check string "only this alias"
        "module Middle exposing (value)\n\
         import Geometry.Shape as G\n\
         value = G.zero"
        (renamed t offset "G" middle));
  let project _ = Error "incomplete search" in
  inspect ~project
    ~unsaved:[ (api, shape) ]
    "import Geometry.Shape\nmain = Geometry.Shape.$zero"
    (fun t offset ->
      rejected t offset "origin";
      check int "known references" 3
        (List.length
           (Option.get (references t ~offset ~include_declaration:true))));
  inspect ~path:api
    "module Geometry.Shape exposing (zero)\nzero = private\n$private = 42"
    (fun t offset ->
      check string "private needs no search"
        "module Geometry.Shape exposing (zero)\nzero = inner\ninner = 42"
        (renamed t offset "inner" api))

let test_project_scope () =
  (* A loose module can check as an entry beside src/, but a project scan
     would select src/ instead and could miss a script beside the module. *)
  let path = "/project/Loose.nite" in
  let unsaved = [ (main, "main = 1") ] in
  inspect ~path ~unsaved ~project "module Loose exposing (x)\n$x = 42"
    (fun t offset -> rejected t offset "y");
  (* Unrelated broken bodies don't prevent a complete import search. *)
  inspect ~path:api ~project
    ~unsaved:[ (main, "main = (") ]
    "module Geometry.Shape exposing ($x)\nx = 1"
    (fun t offset ->
      check string "no reference" "module Geometry.Shape exposing (y)\ny = 1"
        (renamed t offset "y" api));
  inspect ~path:api ~project
    ~unsaved:[ (main, "import Geometry.") ]
    "module Geometry.Shape exposing ($x)\nx = 1"
    (fun t offset -> rejected t offset "y");
  inspect ~path:api ~project
    "module Geometry.Shape exposing ($x)\n\
     ## ```\n\
     ## Geometry.Shape.x(\n\
     ## ```\n\
     x = 1" (fun t offset -> rejected t offset "y")

let test_package_api () =
  let workspace = Loader.{ locate = (fun _ -> None); files = empty } in
  let files = { files with workspace = Some workspace } in
  let manifest exposes =
    [
      ("/project/midnite.toml", "[package]\nname='team/lib'\nexposes=" ^ exposes);
    ]
  in
  let public = manifest "['Geometry.Shape']" in
  let test ~unsaved marked run =
    inspect ~files ~unsaved ~path:api ~project marked run
  in
  let predicate =
    "module Geometry.Shape exposing (valid)\nfun $valid(n) = n > 0"
  in
  test ~unsaved:public predicate (fun t offset ->
      rejected t offset "valid?";
      check int "no partial suffix fix" 0
        (List.length (fixes t { start = offset; stop = offset })));
  test ~unsaved:public
    "module Geometry.Shape exposing (box)\nfun box(~$size) = size"
    (fun t offset -> rejected t offset "width");
  test ~unsaved:(manifest "[]") predicate (fun t offset ->
      check string "exposed only to this package"
        "module Geometry.Shape exposing (valid?)\nfun valid?(n) = n > 0"
        (renamed t offset "valid?" api))

let test_implicit () =
  let source =
    "fun smaller(x : a, y : a) : a where a : Comparable = if x < y then x else y\n\
     main = 0"
  in
  let other = "/project/src/Other.nite" in
  inspect ~project
    ~unsaved:[ (other, source) ]
    "fun bigger(x : a, y : a) : a where a : $Comparable = if x > y then x else y\n\
     main = 0"
    (fun t offset ->
      check (list string) "no fabricated library URI, no explicit import needed"
        [ main; other ]
        (Option.get (references t ~offset ~include_declaration:true)
        |> List.map (fun (at : Common.Location.t) -> at.filename));
      rejected t offset "Ordered")

let test_inputs () =
  let reads = ref [] in
  let read path =
    if List.mem path !reads then failf "reread %s" path;
    reads := path :: !reads;
    if path = api then
      Ok "module Geometry.Shape exposing (double)\nfun double(n) = n + n"
    else Error "not found"
  in
  let list = function
    | "/project/src" -> [ "Geometry" ]
    | "/project/src/Geometry" -> [ "Shape.nite" ]
    | _ -> []
  in
  inspect ~files:{ files with read; list }
    "import Geometry.Shape as S\nfun wrap($arg) = S.double(arg)\nmain = wrap(0)"
    (fun t offset ->
      check string "captured"
        "import Geometry.Shape as S\n\
         fun wrap(value) = S.double(value)\n\
         main = wrap(0)"
        (renamed t offset "value" main));
  check (Alcotest.list string) "read once" [ api ] !reads

let () =
  let test name f = test_case name `Quick f in
  run "refactoring"
    [
      ( "checked edits",
        [
          test "local, recursive and pattern scopes" test_locals;
          test "no capture, even if types still check" test_capture;
          test "predicate suffix preserves the result type" test_predicate;
          test "lint fixes" test_fixes;
          test "both bindings at a shorthand" test_fields;
          test "types, constructors and operations" test_namespaces;
          test "aliases and completeness" test_clients;
          test "project coverage and invalid inputs" test_project_scope;
          test "package API and internal modules" test_package_api;
          test "implicit constraint references" test_implicit;
          test "captured sources" test_inputs;
        ] );
    ]
