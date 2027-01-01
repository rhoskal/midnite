open Alcotest
open Frontend
open Editor
open Assist

let files : Loader.files =
  { read = (fun _ -> Error "not found"); list = (fun _ -> []) }

let main = "/project/src/Main.nite"
let library = Standard_library.modules

(* $ is the cursor and isn't part of the source. *)
let inspect ?(path = main) ?sources ?(library = library) ?(files = files)
    ?(unsaved = []) marked =
  let offset = String.index marked '$' in
  let text =
    String.sub marked 0 offset
    ^ String.sub marked (offset + 1) (String.length marked - offset - 1)
  in
  Analysis.assist ~sources ~library ~files ~unsaved:((path, text) :: unsaved)
    ~path ~offset

let items result =
  match result with Some { completion = Some c; _ } -> c.items | _ -> []

let names result = List.map (fun (i : item) -> i.name) (items result)
let only expected result = check (list string) "offered" expected (names result)
let contains name result = check bool name true (List.mem name (names result))

let excludes name result =
  check bool ("not " ^ name) false (List.mem name (names result))

let item name result =
  match List.find_opt (fun (i : item) -> i.name = name) (items result) with
  | Some i -> i
  | None -> failf "missing %s among %s" name (String.concat ", " (names result))

let signature result =
  match result with
  | Some { signature = Some s; _ } -> s
  | _ -> fail "no signature"

let no_signature result =
  check bool "not in a call" true
    (Option.is_none (Option.bind result (fun r -> r.signature)))

let shape = "/project/src/Geometry/Shape.nite"

let api =
  {|module Geometry.Shape exposing (Shape(..), Token, Read(..), Show(..), draw, valid?, main)
type Shape = Circle(radius : Int) | Dot
type Token = Secret(Int)
effect Read = fun read(n : Int, ~size : Int) : Int end
constraint Show<a> = fun show(x : a) : String end
## Draw a shape.
fun draw(value, ~scale) = show(value) <> Int.to_string(scale)
fun valid?(input) = input == 1
fun internal() = 1
main = 42|}

let imported source =
  inspect ~unsaved:[ (shape, api) ] ("import Geometry.Shape as S\n" ^ source)

let test_members () =
  let all = imported "main = S.$" in
  only [ "Circle"; "Dot"; "draw"; "read"; "show"; "valid?" ] all;
  let draw = item "draw" all in
  check (option string) "documentation" (Some "Draw a shape.") draw.doc;
  check (option string) "caller vocabulary"
    (Some "fun draw(value : a, ~scale : Int) : String where a : S.Show")
    draw.detail;
  check (option string) "group"
    (Some "fun read(n : Int, ~size : Int) uses S.Read : Int")
    (item "read" all).detail;
  only [] (imported "main = Geometry.Shape.$");
  only [] (imported "main = Shape.$");
  only [ "Token" ] (imported "main : S.T$ = 0");
  only [ "valid?" ]
    (inspect
       ~unsaved:[ (shape, api) ]
       "import Geometry.Shape\nmain = Geometry.Shape.va$");
  only [ "Shape" ]
    (inspect
       ~unsaved:[ (shape, api) ]
       "import Geometry.Shape\nmain = Geometry.$");
  only [ "draw"; "read"; "show"; "valid?" ] (imported "main = 1 |> S.$");
  only [] (imported "main = S.inte$");
  no_signature (imported "main = S.internal($");
  only []
    (inspect
       ~unsaved:[ (shape, api ^ "\nbroken = 1 + True") ]
       "import Geometry.Shape\nmain = Geometry.Shape.$")

let test_imports () =
  let use exposing =
    inspect
      ~unsaved:[ (shape, api) ]
      ("import Geometry.Shape as S exposing (" ^ exposing ^ ")\nmain = $")
  in
  let bare = use "Shape, draw" in
  List.iter
    (fun name -> contains name bare)
    [
      "S"; "draw"; "Some"; "None"; "True"; "False"; "List"; "Ok"; "Unit"; "Pair";
    ];
  List.iter
    (fun name -> excludes name bare)
    [
      "Shape";
      "Circle";
      "read";
      "valid?";
      "main";
      "Secret";
      "Geometry.Shape";
      "map";
      "File";
      "internal";
    ];
  let all = use "Shape(..), Read(..), Show(..)" in
  List.iter (fun name -> contains name all) [ "Circle"; "Dot"; "read"; "show" ];
  excludes "draw" all;
  only [ "map" ] (inspect "import List exposing (map)\nmain = ma$");
  only [] (inspect "main = Map.$");
  only [] (inspect "main = List .$");
  only [] (inspect "main = List. $");
  only [] (inspect "main = object.$")

let test_constraints () =
  let first = inspect "fun f(x : a) : a where a : $ = x" in
  List.iter
    (fun n -> contains n first)
    [ "Eq"; "Comparable"; "Numeric"; "Exact"; "Fractional" ];
  excludes "Bool" first;
  only [ "Fractional" ] (inspect "fun f(x : a) : a where a : Eq, a : Fr$ = x");
  only [ "Show" ] (imported "fun f(x : a) : a where a : S.$ = x");
  excludes "Numeric" (inspect "fun f(x : Nu$) = x");
  only [ "abs"; "power" ] (inspect "main = Numeric.$");
  excludes "add" (inspect "main = Rational.$");
  only [ "from"; "value" ] (inspect "main = NonZero.$");
  let divisor = inspect "fun f(x : NonZ$) = x" in
  only [ "NonZero" ] divisor;
  check bool "the type, not just its module" true
    ((item "NonZero" divisor).kind = Type)

let test_numbers () =
  let divide = item "divide" (inspect "main = Rational.div$") in
  check (option string) "independent exact operands"
    (Some
       "fun divide(left : a, right : b) : Option<Rational> where a : Exact, b \
        : Exact")
    divide.detail;
  let price = "main = 19.99 / 3 |> Rational.format(~places = 2, " in
  let mode = inspect (price ^ "$") in
  only [ "~mode" ] mode;
  check string "formatting requires an explicit policy"
    "fun format(value : Rational, ~places : Int, ~mode : Rounding.Mode) : \
     String"
    (signature mode).label;
  only
    [ "NearestAway"; "NearestEven"; "NearestTiesPositive" ]
    (inspect (price ^ "~mode = Rounding.Ne$"))

let test_scopes () =
  let block =
    {|fun outer(arg, _) =
    let
        Pair(first, second) = arg
        Some(success) <- first
        fun helper(x) = List.map(x, fn (y) -> $)
        later = second
    in Some(later)
fun sibling(not_here) = 0
main = 1|}
  in
  let local = inspect block in
  List.iter
    (fun n -> contains n local)
    [
      "arg";
      "first";
      "second";
      "helper";
      "x";
      "y";
      "success";
      "outer";
      "sibling";
    ];
  List.iter (fun n -> excludes n local) [ "_"; "later"; "not_here"; "missing" ];
  let rhs = inspect "main = let before = 0 own = $ after = 1 in after" in
  contains "before" rhs;
  List.iter (fun n -> excludes n rhs) [ "own"; "after"; "main" ];
  let condition =
    inspect "main = let Some(x) <- Some(1) assert $ later = 2 in Some(later)"
  in
  contains "x" condition;
  excludes "later" condition;
  let after = inspect "main = let assert let hidden = True in hidden in $" in
  excludes "hidden" after;
  excludes "assert" after;
  let matched =
    inspect
      "fun pick(a) = match a with | Some(Pair(left, right)) -> $ | None -> 0 \
       end"
  in
  List.iter (fun n -> contains n matched) [ "a"; "left"; "right" ];
  let other =
    inspect "fun pick(a) = match a with | Some(hidden) -> hidden | None -> $"
  in
  excludes "hidden" other;
  let handled =
    inspect
      "effect Log = fun put(n : Int) : Int end\n\
       main = handle put(2) with state = 0 | put(arg) -> $ end"
  in
  contains "state" handled;
  contains "arg" handled;
  let target =
    inspect
      "effect Log = fun put(n : Int) : Int end\n\
       main = handle $ with state = 0 | put(arg) -> Pair(arg, state) end"
  in
  excludes "state" target;
  excludes "arg" target

let test_cursor () =
  let text = "main = Pair(\"#😀\", List." in
  let result = inspect (text ^ "em$pty?([]))\r\n") in
  only [ "empty?" ] result;
  let start = String.length text in
  (match result with
  | Some { completion = Some { replace; _ }; _ } ->
      check (pair int int) "whole predicate, not the qualifier"
        (start, start + 6)
        (replace.start, replace.stop)
  | _ -> fail "missing edit");
  only [ "empty?" ] (inspect "main = List.empty?$");
  List.iter
    (fun text -> only [] (inspect text))
    [
      "# List.$\nmain = 1";
      "main = 1 # List.$";
      "## List.$    \r\nmain = 1";
      "main = \"List.$\"";
      "main = \"List.$";
      "main = \"\"\"\nList.$\n\"\"\"";
      "main = '$x'";
    ];
  contains "map" (inspect "oops = (\nmain = List.$");
  let recursive = inspect "missing = 42\nfun inspect(n) = $\nmain = 0" in
  check (option string) "no type from the recovery placeholder"
    (Some "fun inspect(n)") (item "inspect" recursive).detail;
  check (option string) "an earlier completed group still has its type"
    (Some "missing : Int") (item "missing" recursive).detail

let test_library () =
  let directory = "/work/standard" in
  let lists = directory ^ "/List.nite"
  and decode = directory ^ "/Json.Decode.nite" in
  let library =
    [
      ("List", "module List exposing (version)\nversion = 1");
      ("Json.Decode", "module Json.Decode exposing (probe)\nprobe = 0");
      ("Int", "module Int exposing (zero)\nzero = 0");
    ]
  in
  let files =
    {
      files with
      list =
        (fun dir ->
          if dir = directory then
            [ "List.nite"; "Json.Decode.nite"; "Int.nite" ]
          else []);
    }
  in
  let sources =
    Result.get_ok (Analysis.library_sources ~library ~files ~directory)
  in
  let unsaved =
    [
      (lists, "module List exposing (new?)\nfun new?(n) = n == 1");
      (decode, "module Json.Decode exposing (probe)\nimport List as L");
      (directory ^ "/Int.nite", "module Int exposing (broken)\nbroken = (");
    ]
  in
  (* Int is not an import of the decoder, even by default. *)
  let lookup = inspect ~sources ~files ~library ~unsaved in
  only [ "new?" ] (lookup ~path:(decode ^ ".inc") "probe = L.$");
  only [] (lookup ~path:(decode ^ ".inc") "probe = List.$");
  only [ "version" ] (lookup "main = List.$")

let test_calls () =
  let help source name index =
    let s = signature (inspect source) in
    check bool s.label true
      (String.starts_with ~prefix:("fun " ^ name ^ "(") s.label);
    check (option int) "argument" (Some index) s.active
  in
  help "main = List.map($" "map" 0;
  help "main = match List.first($" "first" 0;
  help "main = match List.first([1]) |> Option.and_then($" "and_then" 1;
  help "effect Clock = fun now() : Int end\nmain = handle Int.to_string($"
    "to_string" 0;
  let step = signature (inspect "fun run(step : () uses e -> Int) = step($") in
  check string "callback annotation" "step : () uses e -> Int" step.label;
  let generic =
    signature
      (inspect "fun pair(x,y) = Pair(x, y)\nmissing = True\nmain = pair(0, $)")
  in
  check string "a missing argument has no invented type"
    "fun pair(x : a, y : b) : Pair<a, b>" generic.label;
  help "main = List.map([1, 2], $)" "map" 1;
  help "main = [1] |> List.map($" "map" 1;
  help "main = List.map([1], fn (x) -> List.contains?([x], ~$))" "contains?" 1;
  help "main = List.fold([1, 2], fn (x, y) -> x + y, $" "fold" 2;
  help "main = String.replace(\",)\", # ,\r\n ~each = \"(,\", ~by = \"$\")"
    "replace" 2;
  help "main = String.replace(Int.to_string(42)$" "replace" 0;
  help "main = Int.to_string(42$" "to_string" 0;
  help "main = (List.empty?)($)" "empty?" 0;
  no_signature (inspect "main = List.map([1], fn (x) -> x)$");
  no_signature (inspect "fun f($x) = x\nmain = f(0)");
  no_signature (inspect "main = \"List.map($\"");
  no_signature (inspect "main = List.empty? # ($");
  no_signature (inspect "main = Unknown.f($");
  let s = signature (inspect "main = [1] |> List.length($)") in
  check (option int) "the pipe supplies the only parameter" None s.active

let test_library_labels () =
  let range = inspect "main = List.range($" in
  only [ "~from" ] range;
  check string "both endpoints in the signature"
    "fun range(~from : Int, ~through : Int) : List<Int>" (signature range).label;
  only [ "~through" ] (inspect "main = List.range(~from = 1, $");
  let piped = inspect "main = [1] |> List.$" in
  contains "map" piped;
  excludes "range" piped;
  only [ "~milliseconds" ] (inspect "import Task\nfun wait() = Task.sleep($");
  only [ "~cleanup" ]
    (inspect "import Task\nfun run(job) = job |> Task.ensure($");
  only [ "~key" ]
    (inspect
       "import Json.Decode as D\nfun id(fields) = fields |> D.required(D.int, $");
  only [ "~method" ] (inspect "import Http\nmain = Http.request($");
  only [ "~path" ]
    (inspect "import Http\nmain = Http.request(~method = Http.Get, $")

let test_labels () =
  let prelude =
    "fun clamp(n, ~low, ~high) = if n < low then low else high\nmain = "
  in
  let clamp s = inspect (prelude ^ s) in
  only [ "~low" ] (clamp "clamp(1, $");
  only [ "~low" ] (clamp "1 |> clamp(~$");
  let pun = item "~low" (clamp "let low = 0 in 1 |> clamp(~$") in
  check string "shorthand when the variable exists" "~low" pun.insert;
  let count = item "~count" (inspect "count = 2\nmain = [1] |> List.take(~$") in
  check string "a top-level value works too" "~count" count.insert;
  only [] (inspect "main = [1] |> List.length($)");
  only [] (inspect "main = List.empty?([1])$");
  only [ "~high" ] (clamp "clamp(1, ~low = 0, ~h$)");
  let replace = item "~high" (clamp "1 |> clamp(~low = 0, ~hi$ = 1)") in
  check string "keep existing assignment" "~high" replace.insert;
  only [] (clamp "clamp(~$");
  let high = signature (clamp "clamp(1, ~low = 2, $") in
  check string "inferred constraints"
    "fun clamp(n : a, ~low : a, ~high : a) : a where a : Comparable" high.label;
  let full = signature (clamp "clamp(1, ~low = 2, ~high = $3)") in
  check string "specialized call"
    "fun clamp(n : Int, ~low : Int, ~high : Int) : Int" full.label;
  only [ "~size" ] (imported "main = 1 |> S.read(~$");
  let circle = imported "main = S.Circle($" in
  only [ "radius" ] circle;
  check string "constructor fields have no tilde" "radius = "
    (item "radius" circle).insert;
  let local = imported "main = let radius = 2 in S.Circle($" in
  check string "field shorthand" "radius" (item "radius" local).insert;
  let json = inspect "import Json as J\nmain = J.$" in
  check (option string) "constructor in the caller's vocabulary"
    (Some "Array(List<J.Value>)") (item "Array" json).detail;
  excludes "Decimal" json;
  let array =
    signature
      (inspect "import Json as J exposing (Value(..))\nmain = J.Array($")
  in
  check string "also when the constructor has a bare name" "Array(List<Value>)"
    array.label;
  only [ "~fallback" ]
    (inspect
       "main = let fun choose(n, ~fallback) = if n == 0 then fallback else n \
        in choose(1, ~$");
  only [] (inspect "fun test(~x) = x\nmain = 1 |> test(~$");
  only [] (inspect "fun apply(f) = f(1, ~$)\nmain = 0");
  only [] (clamp "let f = clamp in f(1, ~$")

let () =
  run "Cursor assistance"
    [
      ( "completion",
        [
          test_case "public terms under their actual module names" `Quick
            test_members;
          test_case "imports, defaults and exposing" `Quick test_imports;
          test_case "constraints in a where clause" `Quick test_constraints;
          test_case "exact division and rounding modes" `Quick test_numbers;
          test_case "lexical scopes in unfinished code" `Quick test_scopes;
          test_case "token ranges, comments and literals" `Quick test_cursor;
          test_case "only the imports of the library module" `Quick test_library;
        ] );
      ( "calls",
        [
          test_case "direct, nested and piped" `Quick test_calls;
          test_case "standard library labels in call order" `Quick
            test_library_labels;
          test_case "labels and inferred types" `Quick test_labels;
        ] );
    ]
