open Alcotest
open Common
open Frontend
open Semantics
open Editor

let main = "src/Main.nite"
let shape = "src/Geometry/Shape.nite"
let caller = "import Geometry.Shape as Shape\nmain = 1 + Shape.area\n"
let area value = "module Geometry.Shape exposing (area)\narea = " ^ value ^ "\n"

let empty : Loader.files =
  { read = (fun _ -> Error "No such file or directory"); list = (fun _ -> []) }

let backing : Loader.files =
  {
    read =
      (fun path ->
        if path = main then Ok caller
        else if path = shape then Ok (area "41")
        else failf "unexpected read of %s" path);
    list =
      (function
      | "." -> [ "src" ]
      | "src" -> [ "Main.nite"; "Geometry"; "Broken.nite" ]
      | "src/Geometry" -> [ "Shape.nite" ]
      | _ -> []);
  }

let analyze ?(library = Standard_library.modules) ?(files = backing)
    ?(unsaved = []) entry =
  Analysis.check ~library ~files ~unsaved ~entry

let program (snapshot : Analysis.t) =
  match snapshot.result with
  | Ok program -> program
  | Error (Diagnostic d) -> fail d.message
  | Error (Input { message; _ }) -> fail message

let diagnostic (snapshot : Analysis.t) =
  match snapshot.result with
  | Error (Diagnostic d) -> d
  | Error (Input { message; _ }) -> fail message
  | Ok _ -> fail "expected a diagnostic"

let check_main snapshot =
  let entry = List.hd (List.rev (program snapshot).modules) in
  check (option string) "main" (Some "Int")
    (Option.map Type_checker.string_of_ty entry.main_type)

let check_location (snapshot : Analysis.t) position text (at : Location.t) =
  check string "location" position (Location.to_string at);
  match snapshot.source at.filename with
  | None -> failf "no source for %s" at.filename
  | Some source ->
      check string "span" text
        (String.sub source at.span.start (at.span.stop - at.span.start))

let test_unsaved_dependency () =
  let reads = ref [] in
  let read path =
    reads := path :: !reads;
    backing.read path
  in
  let analyze = analyze ~files:{ backing with read } in
  let before = analyze main in
  check_main before;
  let changed = area "\"x\"" in
  let during = analyze ~unsaved:[ (shape, changed) ] main in
  let d = diagnostic during in
  check_location during "src/Main.nite:2:12" "Shape.area" d.location;
  check string "type error"
    "`+` needs an Int on each side, but this is a String" d.message;
  check (option string) "hint"
    (Some "`+` works on Ints; use `<>` to join Strings") d.hint;
  let after = analyze main in
  check_main after;
  check (option string) "before" (Some (area "41")) (before.source shape);
  check (option string) "during" (Some changed) (during.source shape);
  check (option string) "after" (Some (area "41")) (after.source shape);
  check (list string) "backing reads"
    [ main; shape; main; main; shape ]
    (List.rev !reads)

let test_new_module () =
  let entry =
    "import Geometry.Shape as Shape\n\
     import Geometry.Solid.Cube as Cube\n\
     main = Shape.area + Cube.side"
  in
  let cube = "src/Geometry/Solid/Cube.nite" in
  let missing = analyze ~unsaved:[ (main, entry) ] main in
  let d = diagnostic missing in
  check_location missing "src/Main.nite:2:8" "Geometry.Solid.Cube" d.location;
  check (list string) "attempts" [ main; shape ] missing.reads;
  check (list string) "search stopped at the missing directory"
    [ "src"; "src/Geometry" ] missing.listings;
  let unsaved =
    [
      (main, entry);
      (cube, "module Geometry.Solid.Cube exposing (side)\nside = 1");
      ("src/Broken.nite", "not a program");
    ]
  in
  let added = analyze ~unsaved main in
  check_main added;
  check (list string) "only imports" [ main; shape; cube ] added.reads;
  check (list string) "through the new directory"
    [ "src"; "src/Geometry"; "src/Geometry/Solid" ]
    added.listings;
  check (option string) "unrelated source" None (added.source "src/Broken.nite");
  check (option string) "not yet created" None (missing.source cube)

let test_module_entry () =
  let entry = "/work/src/Geometry/Shape.nite" in
  let unsaved =
    [
      ( entry,
        "module Geometry.Shape exposing (area)\n\
         import Size\n\
         area = Some(Size.unit)" );
      ("/work/src/Size.nite", "module Size exposing (unit)\nunit = 1");
    ]
  in
  let snapshot = analyze ~files:empty ~unsaved entry in
  let application (file : Type_checker.checked) =
    if file.standard then None else file.name
  in
  check (list string) "checked modules"
    [ "Size"; "Geometry.Shape" ]
    (List.filter_map application (program snapshot).modules)

let test_case_mismatch () =
  let unsaved = [ (main, caller); ("src/geometry/Shape.nite", area "41") ] in
  let snapshot = analyze ~files:empty ~unsaved main in
  let d = diagnostic snapshot in
  check_location snapshot "src/Main.nite:1:8" "Geometry.Shape" d.location;
  check (option string) "spelling"
    (Some
       "there is a directory `src/geometry`, but a module has the names of its \
        directories letter for letter: rename the directory to `Geometry`")
    d.hint;
  check (list string) "no read for a near miss" [ main ] snapshot.reads

(* On a case-insensitive file system the entry can be opened as GEOMETRY.
   The loader recovers its spelling only if Geometry is listed just once. *)
let test_shared_directory () =
  let files : Loader.files =
    {
      read = (fun _ -> Ok (area "41"));
      list =
        (function
        | "src" -> [ "Geometry" ]
        | "src/GEOMETRY" -> [ "Shape.nite" ]
        | _ -> []);
    }
  in
  let unsaved = [ ("src/Geometry/Other.nite", "") ] in
  ignore (program (analyze ~files ~unsaved "src/GEOMETRY/Shape.nite"))

let test_roots () =
  let entry = "test/run.nite" in
  let with_shape source =
    let unsaved =
      [
        (entry, "import Fixture\nimport Shape\nmain = Fixture.side + Shape.area");
        ("test/Fixture.nite", "module Fixture exposing (side)\nside = 1");
        ("src/Shape.nite", source);
      ]
    in
    analyze ~files:empty ~unsaved entry
  in
  check_main (with_shape "module Shape exposing (area)\narea = 41");
  let snapshot =
    with_shape
      "module Shape exposing (area)\nimport Fixture\narea = Fixture.side"
  in
  let d = diagnostic snapshot in
  check_location snapshot "src/Shape.nite:2:8" "Fixture" d.location;
  check string "test helper not in scope" "there is no module named `Fixture`"
    d.message

let test_empty_entry () =
  let snapshot = analyze ~unsaved:[ (main, "") ] main in
  check_location snapshot "src/Main.nite:1:1" "" (diagnostic snapshot).location;
  check (option string) "empty override" (Some "") (snapshot.source main);
  check (list string) "no imports" [ main ] snapshot.reads

let test_syntax_error () =
  let text = "# π\r\nmodule Geometry.Shape exposing (area)\r\narea = )\r\n" in
  let snapshot = analyze ~unsaved:[ (shape, text) ] main in
  check_location snapshot "src/Geometry/Shape.nite:3:8" ")"
    (diagnostic snapshot).location;
  check (option string) "entry retained" (Some caller) (snapshot.source main)

let test_related () =
  let unsaved =
    [
      ( shape,
        "module Geometry.Shape exposing (area)\nimport Shape\narea = Shape.area"
      );
      ("src/Shape.nite", "module Shape exposing (area)\narea = 1");
    ]
  in
  let snapshot = analyze ~unsaved main in
  let d = diagnostic snapshot in
  check_location snapshot "src/Main.nite:1:26" "Shape" d.location;
  match d.related with
  | [ other ] ->
      check string "label" "module declared here" other.message;
      check_location snapshot "src/Shape.nite:1:8" "Shape" other.location
  | _ -> fail "expected the module declaration that conflicts with the alias"

let test_lint_entry () =
  let unsaved =
    [
      (shape, area "41" ^ "fun ignored(n) = True\n");
      (main, caller ^ "fun positive(n) = n > 0\n");
    ]
  in
  let snapshot = analyze ~unsaved main in
  match Analysis.lint snapshot with
  | Ok [ { rule = Predicate_suffix; diagnostic } ] ->
      check_location snapshot "src/Main.nite:3:5" "positive" diagnostic.location
  | _ -> fail "expected only the entry's predicate warning"

(* The same three spellings refer to different types, constructors and
   fields. The first read even precedes the pattern that settles its type. *)
let test_binding_identity () =
  let other = "src/Other.nite" in
  let boxes =
    "module Geometry.Shape exposing (Box(..), choose)\n\
     ## A box.\n\
     type Box<a> = Box(value : a, size : Int)\n\
     fun choose(x, ~fallback) = if True then x else fallback"
  in
  let others =
    "module Other exposing (Box(..), choose)\n\
     type Box<a> = Box(value : a)\n\
     fun choose(x, ~fallback) = if False then x else fallback"
  in
  let lines =
    [
      "import Geometry.Shape as S exposing (Box(..), choose)";
      "import Other as O";
      "fun read(box) = let early = box.value in";
      "match box with | S.Box(value = n, _) -> early + n end";
      "fun other(box : O.Box<String>) = box.value";
      "fun use(value) = let fallback = 42 in choose(value, ~fallback)";
      "fun custom(x) = x |> O.choose(~fallback = 2)";
      "fun copy(b : Box<Int>) = Box(..b, value = b.value + 1)";
      "main = Pair(Box(value = 2, size = 1), O.Box(value = \"x\"))";
    ]
  in
  let unsaved =
    [ (shape, boxes); (other, others); (main, String.concat "\n" lines) ]
  in
  let snapshot = analyze ~unsaved main in
  let checked = (program snapshot).modules in
  List.iter
    (fun (file : Type_checker.checked) ->
      check bool "only collect uses in the requested file" (file.name = None)
        (file.occurrences <> []))
    checked;
  let items = Analysis.occurrences snapshot in
  let jump line column name target =
    let preceding = List.take (line - 1) lines in
    let offset =
      List.fold_left
        (fun start text -> start + String.length text + 1)
        (column - 1) preceding
    in
    let position = Printf.sprintf "%s:%d:%d" main line column in
    match Analysis.resolve items ~path:main ~offset with
    | Some item ->
        check_location snapshot position name item.location;
        check_location snapshot target name item.definition;
        item
    | None -> failf "no binding for %s at %s" name position
  in
  let field = jump 3 33 "value" "src/Geometry/Shape.nite:3:19" in
  check string "settled read" "value : Int" field.declaration;
  check (option string) "field docs" (Some "A box.") field.doc;
  let other_field = jump 5 38 "value" "src/Other.nite:2:19" in
  check string "other field" "value : String" other_field.declaration;
  let target line col name at = ignore (jump line col name at) in
  target 1 38 "Box" "src/Geometry/Shape.nite:3:6";
  target 4 20 "Box" "src/Geometry/Shape.nite:3:15";
  target 4 24 "value" "src/Geometry/Shape.nite:3:19";
  target 5 19 "Box" "src/Other.nite:2:6";
  target 6 39 "choose" "src/Geometry/Shape.nite:4:5";
  target 6 54 "fallback" "src/Main.nite:6:22";
  target 7 24 "choose" "src/Other.nite:3:5";
  target 7 32 "fallback" "src/Other.nite:3:16";
  target 8 14 "Box" "src/Geometry/Shape.nite:3:6";
  target 8 26 "Box" "src/Geometry/Shape.nite:3:15";
  target 8 35 "value" "src/Geometry/Shape.nite:3:19";
  target 9 13 "Box" "src/Geometry/Shape.nite:3:15";
  target 9 41 "Box" "src/Other.nite:2:15"

(* Check coverage independently of the syntax traversal. A dotted module
   name has one occurrence spanning several lexer tokens. *)
let check_identifiers (snapshot : Analysis.t) paths =
  let sites = Analysis.occurrences snapshot in
  let builtins =
    ("Eq" :: Type_checker.builtin_type_names)
    @ Type_checker.builtin_constructor_names
  in
  let scan path =
    let source = Option.get (snapshot.source path) in
    let covered = Bytes.make (String.length source) ' ' in
    List.iter
      (fun (site : Analysis.occurrence) ->
        let { Location.filename; span; _ } = site.location in
        if filename = path then
          Bytes.fill covered span.start (span.stop - span.start) '+')
      sites;
    let lexer = Lexer.create source path in
    let rec next () =
      let token = Lexer.next_token lexer in
      match token.kind with
      | EOF -> ()
      | Error message -> fail message
      | LowerIdent
          ( "_" | "uses" | "for" | "implement" | "constraint" | "effect"
          | "foreign" | "fits" ) ->
          next ()
      | UpperIdent name
        when List.mem name builtins
             && (Lexer.next_token (Lexer.copy lexer)).kind <> Dot ->
          (* [List] has no declaration as a built-in type, but does in [List.map]. *)
          next ()
      | LowerIdent name | UpperIdent name ->
          let span = token.location.span in
          for i = span.start to span.stop - 1 do
            if Bytes.get covered i = ' ' then
              failf "%s: no occurrence for `%s`"
                (Location.to_string token.location)
                name
          done;
          next ()
      | _ -> next ()
    in
    next ()
  in
  List.iter scan paths

let test_occurrences () =
  let library = Standard_library.modules in
  let files : Loader.files =
    {
      read =
        (fun path -> Ok (In_channel.with_open_bin path In_channel.input_all));
      list =
        (fun dir ->
          try Array.to_list (Sys.readdir dir) with Sys_error _ -> []);
    }
  in
  let sources =
    Result.get_ok (Analysis.library_sources ~library ~files ~directory:"stdlib")
  in
  let stdlib = Analysis.check_library ~sources ~files ~unsaved:[] in
  ignore (program stdlib);
  check_identifiers stdlib stdlib.reads;
  (* Some CLI fixtures deliberately fail. Collecting uses must change neither
     the signatures of a valid program nor the diagnostic of an invalid one. *)
  let signatures (p : Type_checker.program) =
    List.map Type_checker.signatures p.modules
  in
  let rec fixture path =
    if Sys.is_directory path then
      Array.iter
        (fun file -> fixture (Filename.concat path file))
        (Sys.readdir path)
    else if Filename.check_suffix path Loader.extension then begin
      let snapshot = analyze ~files path in
      let source = Option.get (snapshot.source path) in
      let normal =
        Result.bind
          (Loader.load ~library ~files ~path ~source)
          (Type_checker.check_program ~library)
        |> Result.map_error (fun d -> Analysis.Diagnostic d)
      in
      if Result.map signatures normal <> Result.map signatures snapshot.result
      then failf "%s: recording occurrences changed the check" path;
      if Result.is_ok normal then check_identifiers snapshot [ path ]
    end
  in
  fixture "test"

let test_standard_source () =
  let library = [ ("Int", "module Int exposing (zero)\nzero = 1 + \"é\"") ] in
  let snapshot = analyze ~library main in
  check_location snapshot "midnite/Int.nite:2:12" "\"é\""
    (diagnostic snapshot).location;
  check (list string) "library files need no read" [ main; shape ]
    snapshot.reads

let library_root = "/work/stdlib"
let list_path = library_root ^ "/List.nite"
let decode_path = library_root ^ "/Json.Decode.nite"

let library_files =
  let list = "# π😀\r\nmodule List exposing (one)\r\n" in
  let decode =
    "module Json.Decode exposing (two)\nimport List\ntwo = 1 + List.one"
  in
  let library = [ ("List", list ^ "\none = 1"); ("Json.Decode", decode) ] in
  let files : Loader.files =
    {
      list =
        (fun dir ->
          if dir = library_root then
            [ "List.nite"; "List.nite.inc"; "Json.Decode.nite" ]
          else []);
      read =
        (fun path ->
          if path = list_path then Ok list
          else if path = list_path ^ ".inc" then Ok "one = 1"
          else if path = decode_path then Ok decode
          else failf "unexpected library read of %s" path);
    }
  in
  (library, files)

let analyze_library unsaved =
  let library, files = library_files in
  match Analysis.library_sources ~library ~files ~directory:library_root with
  | Error message -> fail message
  | Ok sources -> Analysis.check_library ~sources ~files ~unsaved

let test_library () =
  let snapshot = analyze_library [] in
  let modules =
    List.filter_map
      (fun (m : Type_checker.checked) -> if m.standard then m.name else None)
      (program snapshot).modules
  in
  check (list string) "library, not application" [ "List"; "Json.Decode" ]
    modules;
  check (list string) "every input"
    [ list_path; list_path ^ ".inc"; decode_path ]
    snapshot.reads;
  check (list string) "optional files" [ library_root ] snapshot.listings;
  check (option string) "combined source"
    (List.assoc_opt "List" (fst library_files))
    (snapshot.source "midnite/List.nite");
  let broken = analyze_library [ (list_path ^ ".inc", "one = 1 + \"é\"") ] in
  check_location broken "/work/stdlib/List.nite.inc:1:11" "\"é\""
    (Analysis.location broken (diagnostic broken).location);
  let changed = analyze_library [ (list_path ^ ".inc", "one = \"one\"") ] in
  check_location changed "/work/stdlib/Json.Decode.nite:3:11" "List.one"
    (Analysis.location changed (diagnostic changed).location);
  check (option string) "earlier table" (Some "one = 1")
    (snapshot.source (list_path ^ ".inc"))

let test_library_hover () =
  let path = list_path ^ ".inc" in
  let doc = "## A number 😀.\r\n" in
  let table = doc ^ "one = 1\nforeign fun twice(n : Int) : Int" in
  let snapshot = analyze_library [ (path, table) ] in
  let items = Analysis.occurrences snapshot in
  let hover path offset =
    match Analysis.resolve items ~path ~offset with
    | Some h -> h
    | None -> failf "no declaration at byte %d in %s" offset path
  in
  let one = hover path (String.length doc + 1) in
  check_location snapshot "/work/stdlib/List.nite.inc:2:1" "one" one.location;
  check string "table signature" "one : Int" one.declaration;
  check (option string) "table docs" (Some "A number 😀.") one.doc;
  let twice =
    hover path (String.length doc + String.length "one = 1\nforeign fun ")
  in
  check string "foreign function" "fun twice(n : Int) : Int" twice.declaration;
  let use =
    hover decode_path
      (String.length
         "module Json.Decode exposing (two)\nimport List\ntwo = 1 + List.")
  in
  check_location snapshot "/work/stdlib/List.nite.inc:2:1" "one" use.definition;
  check (option string) "cross-module docs" one.doc use.doc;
  let argument =
    hover path (String.length doc + String.length "one = 1\nforeign fun twice(")
  in
  check string "foreign parameter" "n : Int" argument.declaration;
  let header = hover decode_path 12 in
  check_location snapshot "/work/stdlib/Json.Decode.nite:1:8" "Json.Decode"
    header.location;
  check string "module" "module Json.Decode" header.declaration;
  check bool "no synthetic or overlapping location" true
    (Option.is_none (Analysis.resolve items ~path:"midnite/List.nite" ~offset:0)
    && Option.is_none
         (Analysis.resolve items ~path ~offset:(String.length doc + 3)))

let test_library_examples () =
  let doc = "## ```\n## Json.Decode.two == \"2\"\n## ```\n" in
  let source = "module Json.Decode exposing (two)\n" ^ doc ^ "two = 2" in
  let bad = analyze_library [ (decode_path, source) ] in
  let d = diagnostic bad in
  check_location bad "/work/stdlib/Json.Decode.nite:3:23" "\"2\""
    (Analysis.location bad d.location);
  let valid =
    analyze_library
      [
        ( decode_path,
          "module Json.Decode exposing (two)\ntwo = 2\nfun unused(n) = 0" );
      ]
  in
  match Analysis.lint valid with
  | Ok [ { rule = Unused_parameter; diagnostic } ] ->
      check_location valid "/work/stdlib/Json.Decode.nite:3:12" "n"
        (Analysis.location valid diagnostic.location)
  | _ -> fail "lint the module, not the synthetic client"

let test_arithmetic () =
  let source =
    "import Decimal as D\n\
     fun total(x) = D.(-x * x + x ^ 2)\n\
     fun checked(x) = Int.(-x ^ (x + 1) div x mod 2)\n\
     main = Pair(total(0.5), D.(1.0))"
  in
  let snapshot = analyze ~unsaved:[ (main, source) ] main in
  ignore (program snapshot);
  let sites = Analysis.occurrences snapshot in
  let target owner offset expected =
    let site =
      match Analysis.resolve sites ~path:main ~offset with
      | Some site -> site
      | None -> failf "no occurrence at offset %d" offset
    in
    let at = site.definition in
    let text = Option.get (snapshot.source at.filename) in
    check string "module" ("midnite/" ^ owner ^ ".nite") at.filename;
    check string "definition" expected
      (String.sub text at.span.start (at.span.stop - at.span.start))
  in
  let operators owner first =
    List.iter (fun (mark, name) ->
        target owner (String.index_from source first mark) name)
  in
  let decimal = String.index_from source (String.index source '=') 'D' in
  target "Decimal" decimal "Decimal";
  target "Decimal" (String.rindex source 'D') "Decimal";
  operators "Decimal" decimal
    [ ('-', "negate"); ('*', "multiply"); ('+', "add"); ('^', "power") ];
  let integer = String.index source 'I' in
  target "Int" integer "Int";
  operators "Int" integer
    [
      ('-', "checked_negate");
      ('^', "checked_power");
      ('+', "checked_add");
      ('d', "checked_div");
      ('m', "checked_mod");
    ];
  List.iter
    (fun (site : Analysis.occurrence) ->
      check bool "no synthetic binding" true
        (site.location.span.start < site.location.span.stop))
    sites

let test_embedded_docs () =
  let snapshot =
    analyze ~unsaved:[ (list_path, "module List exposing (broken)") ] main
  in
  check_main snapshot;
  let list =
    List.find
      (fun (m : Type_checker.checked) -> m.standard && m.name = Some "List")
      (program snapshot).modules
  in
  let doc = List.assoc "map" list.docs in
  check string "embedded doc, not a local link" "midnite/List.nite"
    (Analysis.location snapshot doc.location).filename;
  check (option string) "no source override"
    (List.assoc_opt "List" Standard_library.modules)
    (snapshot.source doc.location.filename)

let test_missing_entry () =
  let snapshot = analyze ~files:empty main in
  (match snapshot.result with
  | Error (Input { path; message }) ->
      check string "unreadable path" main path;
      check string "reason" "No such file or directory" message
  | _ -> fail "expected an input failure");
  check string "entry" main snapshot.entry;
  check (list string) "attempts" [ main ] snapshot.reads;
  check (list string) "no lookups" [] snapshot.listings;
  check (option string) "no text" None (snapshot.source main)

let test_unreadable_import () =
  let files = { backing with read = (fun _ -> Error "Permission denied") } in
  let snapshot = analyze ~files ~unsaved:[ (main, caller) ] main in
  let d = diagnostic snapshot in
  check_location snapshot "src/Main.nite:1:8" "Geometry.Shape" d.location;
  check string "reason"
    "could not read the module `Geometry.Shape`: Permission denied" d.message;
  check (list string) "attempts" [ main; shape ] snapshot.reads;
  check (option string) "no text" None (snapshot.source shape)

let () =
  run "Analysis"
    [
      ( "snapshots",
        [
          test_case "an unchanged caller and an unsaved dependency" `Quick
            test_unsaved_dependency;
          test_case "a new import below a new directory" `Quick test_new_module;
          test_case "a dotted entry without main" `Quick test_module_entry;
          test_case "checked identifiers and unchanged compiler results" `Quick
            test_occurrences;
          test_case "resolve fields, constructors, types and labels by binding"
            `Quick test_binding_identity;
          test_case "formula operators go to their library functions" `Quick
            test_arithmetic;
          test_case "lint only the selected entry" `Quick test_lint_entry;
          test_case "unsaved directories keep their case" `Quick
            test_case_mismatch;
          test_case "a shared directory is listed once" `Quick
            test_shared_directory;
          test_case "only tests can import from both trees" `Quick test_roots;
        ] );
      ( "standard library",
        [
          test_case "physical modules and generated tables" `Quick test_library;
          test_case "declaration sites in a generated table" `Quick
            test_library_hover;
          test_case "examples and lint" `Quick test_library_examples;
          test_case "applications keep the embedded docs" `Quick
            test_embedded_docs;
        ] );
      ( "failures",
        [
          test_case "an empty entry hides its saved text" `Quick
            test_empty_entry;
          test_case "a syntax error in an import" `Quick test_syntax_error;
          test_case "a related declaration in another file" `Quick test_related;
          test_case "an error in the supplied library" `Quick
            test_standard_source;
          test_case "a missing entry" `Quick test_missing_entry;
          test_case "an unreadable import" `Quick test_unreadable_import;
        ] );
    ]
