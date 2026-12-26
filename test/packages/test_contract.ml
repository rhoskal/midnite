open Alcotest
open Frontend
open Semantics

(* Keep the consumer outside the package. It only selects Api unless it
   explicitly needs the shared supplier too, e.g. to handle an effect. *)
let release ?(exposes = [ "Api" ]) ?(others = []) ?supplier ?(direct = false)
    api =
  let client =
    {|[package]
name = "client/example"
exposes = []
[workspace]
"garden/lib" = "lib"
"garden/values" = "values"
[dependencies]
"garden/lib" = { modules = ["Api"] }|}
    ^ if direct then "\n'garden/values' = { modules = ['Values'] }" else ""
  in
  let manifest =
    Printf.sprintf
      "[package]\nname = 'garden/lib'\nworkspace = '..'\nexposes = [%s]"
      (String.concat ", " (List.map (Printf.sprintf "%S") exposes))
  in
  let manifest, dependencies =
    match supplier with
    | None -> (manifest, [])
    | Some text ->
        ( manifest
          ^ "\n[dependencies]\n'garden/values' = { modules = ['Values'] }",
          [
            ( "/work/values/midnite.toml",
              "[package]\n\
               name = 'garden/values'\n\
               workspace = '..'\n\
               exposes = ['Values']" );
            ("/work/values/Values.nite", text);
          ] )
  in
  let inputs =
    ("/work/midnite.toml", client)
    :: ("/work/lib/midnite.toml", manifest)
    :: dependencies
    @ List.map
        (fun (name, text) -> ("/work/lib/" ^ name ^ ".nite", text))
        (("Api", api) :: others)
  in
  let read path =
    List.assoc_opt path inputs |> Option.to_result ~none:"missing"
  in
  let list dir =
    List.filter_map
      (fun (path, _) ->
        if Filename.dirname path = dir then Some (Filename.basename path)
        else None)
      inputs
  in
  let files = Loader.{ read; list; workspace = None } in
  let locate path =
    if List.mem_assoc path inputs then Some (Filename.dirname path) else None
  in
  Loader.{ locate; files }

let contract workspace =
  Result.bind
    (Loader.load_package ~library:[] ~workspace ~directory:"/work/lib")
    (Type_checker.check_package ~library:[])

let client (workspace : Loader.workspace) body =
  let files = { workspace.files with workspace = Some workspace } in
  Result.bind
    (Loader.load ~library:[] ~files ~path:"/work/client.nite"
       ~source:("import Api\n" ^ body))
    (Type_checker.check_program ~library:[])

let ok = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) ->
      failf "%s: %s" d.location.filename d.message

let rejected text = function
  | Error (d : Common.Diagnostics.t) ->
      if not (String.includes ~affix:text d.message) then
        failf "expected %s, got %s" text d.message;
      d.location
  | Ok _ -> failf "expected %s" text

let compare_contracts previous current =
  match Contract.changes ~previous ~current with
  | Ok changes -> changes
  | Error message -> fail message

let changes old now = compare_contracts (ok (contract old)) (ok (contract now))

let unchanged old now =
  check (list string) "same checked surface" []
    (List.map (fun (c : Contract.change) -> c.message) (changes old now))

(* Require a concrete witness for a breaking change. A conservative review can
   have a witness too, without the tool deciding subtyping for every client. *)
let breaks ?(impact = Contract.Breaking) reason old now body =
  let findings = changes old now in
  if
    not
      (List.exists
         (fun (c : Contract.change) ->
           c.impact = impact && String.includes ~affix:reason c.message)
         findings)
  then
    failf "missing %s, got: %s" reason
      (String.concat "; "
         (List.map (fun (c : Contract.change) -> c.message) findings));
  ignore (ok (client old body));
  match client now body with
  | Error d ->
      check string "fails in the unchanged client" "/work/client.nite"
        d.location.filename
  | Ok _ -> fail "the unchanged client still checks"

let hidden =
  {|module Hidden exposing (Token, make, Read(..), Print(..))
type Token = Token(Int)
fun make() = Token(1)
effect Read = fun read() : Int end
constraint Print<a> = fun print(x : a) : String end|}

let inferred () =
  let relay =
    "module Relay exposing (get)\nimport Hidden as H\nfun get() = [H.make()]"
  in
  let library exposes =
    release ~exposes
      ~others:[ ("Hidden", hidden); ("Relay", relay) ]
      "module Api exposing (items)\nimport Relay\nfun items() = Relay.get()"
  in
  let check_leak result =
    let at = rejected "`Hidden.Token` from an internal module" result in
    check string "in the API, not the client" "/work/lib/Api.nite" at.filename;
    check int "declaration" 3 at.position.line;
    check int "function name" 5 at.position.column
  in
  let body = "main = Api.items()" in
  let bad = library [ "Api" ] in
  check_leak (contract bad);
  check_leak (client bad body);
  let good = library [ "Hidden"; "Api" ] in
  ignore (ok (client good body));
  check (list string) "no Relay" [ "Api"; "Hidden" ]
    (Contract.modules (ok (contract good)))

let visibility () =
  let leak what names body =
    let api =
      Printf.sprintf "module Api exposing (%s)\nimport Hidden as H\n%s" names
        body
    in
    let result = contract (release ~others:[ ("Hidden", hidden) ] api) in
    ignore (rejected ("`Hidden." ^ what ^ "` from an internal module") result)
  in
  leak "Token" "Box(..)" "type Box = Box(H.Token)";
  leak "Token" "Fetch(..)" "effect Fetch = fun fetch() : H.Token end";
  leak "Token" "use" "fun use(f : (H.Token) -> Int) = f(H.make())";
  leak "Print" "format" "fun format(x) = H.print(x)";
  leak "Print" "Show(..)"
    {|constraint Show<a> = fun show(x : a) : String end
implement Show for List<a> where a : H.Print = format
fun format(xs) = "list"|};
  leak "Read" "run" "fun run() = H.read()";
  leak "Read" "run"
    "fun run(job : () uses e -> Int) uses e : Int where e fits (H.Read) = job()";
  leak "Read" "run" "fun run(job) = handle job() with | H.read() -> 0 end"

let opaque () =
  let box representation =
    let inside =
      "module Hidden exposing (Token)\ntype Token = Token(" ^ representation
      ^ ")"
    in
    release
      ~others:[ ("Hidden", inside) ]
      {|module Api exposing (Box, empty)
import Hidden as H
type Box = Empty | Full(H.Token)
empty = Empty|}
  in
  let old = box "Int" in
  (match changes old (box "String") with
  | [ { impact = Review; message } ] ->
      check bool "do not reveal private storage" false
        (String.includes ~affix:"Hidden" message)
  | _ -> fail "changes behind structural equality need review");
  breaks "lost `Eq`" old (box "(Int) -> Int") "main = Api.empty == Api.empty"

let shared_type () =
  let library body payload =
    let supplier =
      Printf.sprintf
        {|module Values exposing (Token, empty)
type Token = Empty | Full(%s)
fun empty() = Empty|}
        payload
    in
    release ~supplier
      ("module Api exposing (items)\nimport Values as V\n" ^ body)
  in
  let batches = library "fun items() = [V.empty()]" in
  let old = batches "Int" and now = batches "(Int) -> Int" in
  check (list string) "not a re-export" [ "Api" ]
    (Contract.modules (ok (contract old)));
  breaks "garden/values:Values.Token` lost `Eq`" old now
    "main = Api.items() == Api.items()";
  let hidden = library "token = V.empty()\nfun items() = [1]" in
  unchanged (hidden "Int") (hidden "(Int) -> Int");
  (* A new private dependency is a change to the release requirements,
     not to the checked API. A release comparison must check both. *)
  unchanged
    (release "module Api exposing (items)\nfun items() = [1]")
    (hidden "Int")

(* The same source bytes, paths and import spellings in both snapshots. Only
   the identity supplied for Values changes, not the library under review. *)
let selected_owner () =
  let workspace =
    release
      ~supplier:
        "module Values exposing (Token, empty)\n\
         type Token = Empty\n\
         empty = Empty"
      "module Api exposing (items)\nimport Values\nfun items() = [Values.empty]"
  in
  let id name = Option.get (Common.Package_id.of_string name) in
  let owner = id "company:garden/lib" in
  let bind owner directory requires =
    let text =
      Result.get_ok
        (workspace.files.read (Filename.concat directory Workspace.manifest))
    in
    Workspace.bind ~owner ~directory ~requires text
  in
  let read path =
    if Filename.basename path = Workspace.manifest then
      fail "reopened a manifest";
    workspace.files.read path
  in
  let files = { workspace.files with read } in
  let snapshot supplier =
    let root = bind owner "/work/lib" [ supplier ] in
    let dependencies = [ bind supplier "/work/values" [] ] in
    let loaded =
      ok (Loader.load_selected ~library:[] ~files ~root ~dependencies)
    in
    let contract = ok (Type_checker.check_package ~library:[] loaded) in
    check bool "root owner retained" true (Contract.id contract = owner);
    contract
  in
  let old = snapshot (id "company:garden/values") in
  let now = snapshot (id "public:garden/values") in
  match compare_contracts old now with
  | [ { impact = Review; message } ] ->
      check string "inferred supplier type" "`Api.items` changed its type"
        message
  | _ -> fail "changing the selected supplier must change the inferred result"

let shared_field () =
  (* The box itself never has Eq. The field is readable without importing
     Values, so the client can still depend on the field type's Eq. *)
  let library payload =
    let supplier =
      Printf.sprintf
        {|module Values exposing (Token, Box(..), box)
type Token = Empty | Full(%s)
type Box = Box(token : Token, run : (Int) -> Int)
fun box() = Box(token = Empty, run = fn (n) -> n)|}
        payload
    in
    release ~supplier
      "module Api exposing (get)\nimport Values\nfun get() = Values.box()"
  in
  breaks "garden/values:Values.Token` lost `Eq`" (library "Int")
    (library "(Int) -> Int") "box = Api.get()\nmain = box.token == box.token"

let shared_need () =
  let library implementation =
    let supplier =
      {|module Values exposing (Show(..))
constraint Show<a> = fun show(x : a) : String end
|}
      ^ implementation
    in
    release ~supplier
      "module Api exposing (text)\n\
       import Values\n\
       fun text(xs) = Values.show(xs)"
  in
  let old =
    library
      {|implement Show for List<a> where a : Eq = show_list
fun show_list(xs) = "list"|}
  in
  breaks "removed `implement garden/values:Values.Show for List`" old
    (library "") "main = Api.text([True])"

let shared_effect () =
  let library extra =
    let supplier =
      "module Values exposing (Read(..))\neffect Read = fun read() : Int "
      ^ extra ^ " end"
    in
    release ~direct:true ~supplier
      "module Api exposing (fetch)\nimport Values\nfun fetch() = Values.read()"
  in
  breaks "garden/values:Values.Read` changed its operations" (library "")
    (library "fun peek() : Int")
    "import Values\nmain = handle Api.fetch() with | Values.read() -> 1 end"

let recursion () =
  let stack constructors =
    release ("module Api exposing (Stack)\ntype Stack<a> = " ^ constructors)
  in
  unchanged
    (stack "Empty | More(a, Stack<a>)")
    (stack "Push(a, Stack<a>) | Nil")

let private_names () =
  let old =
    release
      {|module Api exposing (Box)
type Box = Both(Left, Right) | Single(Right)
type Left = End | More(Int, Left)
type Right = Text(String)|}
  in
  let revised fields =
    release
      (Printf.sprintf
         {|module Api exposing (Box)
type Box = One(Alpha) | Pair(%s)
type Alpha = Word(String)
type Zed = Next(Int, Zed) | Stop|}
         fields)
  in
  unchanged old (revised "Zed, Alpha");
  (* The same declarations are reachable either way. Which field holds
     which type still matters, even though neither name does. *)
  match changes old (revised "Alpha, Zed") with
  | [ { impact = Review; message } ] ->
      check bool "changed storage" true
        (String.includes ~affix:"representation" message)
  | _ -> fail "lost the association between fields and private types"

let complete () =
  let api = "module Api exposing (one)\none = 1" in
  let public = [ "Api"; "Other" ] in
  let others = [ ("Other", "module Other exposing (n)\nn = 1 + False") ] in
  ignore (ok (contract (release ~others api)));
  (match contract (release ~exposes:public api) with
  | Error d ->
      check string "missing export" "/work/lib/midnite.toml" d.location.filename;
      check (option string) "don't suggest re-exporting a dependency"
        (Some
           "add `/work/lib/Other.nite` or remove `Other` from `exposes` in \
            `midnite.toml`")
        d.hint
  | Ok _ -> fail "missing file for an export");
  let broken = release ~exposes:public ~others api in
  ignore (ok (client broken "main = Api.one"));
  (match contract broken with
  | Error d ->
      check string "independent export" "/work/lib/Other.nite"
        d.location.filename
  | Ok _ -> fail "missed a broken export");
  let more =
    release ~exposes:public
      ~others:[ ("Other", "module Other exposing (n)\nn = 1") ]
      api
  in
  match changes (release api) more with
  | [ { impact = Addition; _ } ] -> ()
  | _ -> fail "adding a module should not break a client"

let renaming () =
  let lib =
    release ~exposes:[ "Api"; "Rows" ]
      ~others:
        [ ("Rows", "module Rows exposing (Row(..))\ntype Row<a> = Row(a)") ]
  in
  let before =
    lib
      {|module Api exposing (box, same?, call)
import Rows as R
fun box(x : a) = R.Row(x)
fun same?(x : t, y : t) : Bool where t : Eq = x == y
fun call(job : () uses e -> a) uses e : a = job()|}
  in
  let after =
    lib
      {|module Api exposing (call, same?, box)
import Rows exposing (Row(..))
fun private() = 1
fun same?(a, b) = a == b
fun call(f) = f()
fun box(item : element) = Row(item)|}
  in
  unchanged before after

let arguments () =
  let make arg =
    release ("module Api exposing (pick)\nfun pick(~" ^ arg ^ ") = " ^ arg)
  in
  breaks "named arguments" (make "value") (make "input")
    "main = Api.pick(~value = 1)";
  let field field =
    release
      ("module Api exposing (Box(..))\ntype Box = Box(" ^ field ^ " : Int)")
  in
  breaks "fields" (field "value") (field "input") "main = Api.Box(value = 1)"

let constructors () =
  let color variants =
    release ("module Api exposing (Color(..))\ntype Color = " ^ variants)
  in
  unchanged (color "Red | Blue") (color "Blue | Red");
  breaks "added constructor" (color "Red | Blue")
    (color "Red | Blue | Green")
    "main = match Api.Red with | Api.Red -> 1 | Api.Blue -> 2 end";
  let pair args =
    release
      ("module Api exposing (Tuple(..))\ntype Tuple<a, b> = Tuple(" ^ args ^ ")")
  in
  breaks ~impact:Review "changed its type" (pair "a, b") (pair "b, a")
    "main : Api.Tuple<Int, String> = Api.Tuple(1, \"a\")"

let effects () =
  let group ops =
    release
      ("module Api exposing (Time(..))\neffect Time = fun now() : Int " ^ ops
     ^ " end")
  in
  breaks "handlers" (group "") (group "fun zone() : Int")
    "main = handle Api.now() with | Api.now() -> 0 end";
  let run cap =
    release
      (Printf.sprintf
         {|module Api exposing (Time(..), Other(..), run)
effect Time = fun now() : Int end
effect Other = fun other() : Int end
fun run(job : () uses e -> Int) uses e : Int where e fits (%s) = job()|}
         cap)
  in
  breaks ~impact:Review "invocation requirements" (run "Time") (run "Other")
    "main = handle Api.run(Api.now) with | Api.now() -> 0 end"

let constraints () =
  let compare op =
    release
      ("module Api exposing (relation?)\nfun relation?(a, b) = a " ^ op ^ " b")
  in
  breaks ~impact:Review "constraints" (compare "==") (compare "<")
    "main = Api.relation?(True, False)";
  let interface implementation =
    release
      ("module Api exposing (Show(..))\n\
        constraint Show<a> = fun show(x : a) : String end\n" ^ implementation)
  in
  let show need provider =
    interface
      (Printf.sprintf
         "implement Show for List<a> where a : %s = %s\nfun %s(xs) = \"ok\""
         need provider provider)
  in
  let old = show "Eq" "format" in
  unchanged old (show "Eq" "renamed");
  let body = "main = Api.show([True])" in
  breaks "removed" old (interface "") body;
  breaks ~impact:Review "prerequisites" old (show "Comparable" "format") body

let () =
  run "Package contracts"
    [
      ( "visibility",
        [
          test_case "indirect inferred return" `Quick inferred;
          test_case "data, operations, needs and masks" `Quick visibility;
          test_case "all and only exposed roots" `Quick complete;
        ] );
      ( "clients",
        [
          test_case "private representation and transitive equality" `Quick
            opaque;
          test_case "recursive opaque storage ignores constructor names" `Quick
            recursion;
          test_case "private type names aren't storage" `Quick private_names;
          test_case "an inferred result shares a dependency type" `Quick
            shared_type;
          test_case "selected authority survives in a checked type" `Quick
            selected_owner;
          test_case "readable fields carry shared types" `Quick shared_field;
          test_case "shared constraint supplies an implementation" `Quick
            shared_need;
          test_case "a client handles a shared effect" `Quick shared_effect;
          test_case "aliases, binders and inferred effects" `Quick renaming;
          test_case "argument labels and fields" `Quick arguments;
          test_case "matches and constructor parameters" `Quick constructors;
          test_case "handlers and callback bounds" `Quick effects;
          test_case "needs and implementations" `Quick constraints;
        ] );
    ]
