open Alcotest
open Common
open Frontend
open Semantics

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
  | Error (Input message) -> fail message

let diagnostic (snapshot : Analysis.t) =
  match snapshot.result with
  | Error (Diagnostic d) -> d
  | Error (Input message) -> fail message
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

let test_standard_source () =
  let library = [ ("Int", "module Int exposing (zero)\nzero = 1 + \"é\"") ] in
  let snapshot = analyze ~library main in
  check_location snapshot "midnite/Int.nite:2:12" "\"é\""
    (diagnostic snapshot).location;
  check (list string) "library files need no read" [ main; shape ]
    snapshot.reads

let test_missing_entry () =
  let snapshot = analyze ~files:empty main in
  (match snapshot.result with
  | Error (Input message) ->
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
          test_case "lint only the selected entry" `Quick test_lint_entry;
          test_case "unsaved directories keep their case" `Quick
            test_case_mismatch;
          test_case "a shared directory is listed once" `Quick
            test_shared_directory;
          test_case "only tests can import from both trees" `Quick test_roots;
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
