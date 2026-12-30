open Alcotest
open Frontend

(* A path without the [./] that a path typed that way starts with. *)
let plain path =
  if String.starts_with ~prefix:"./" path then
    String.sub path 2 (String.length path - 2)
  else path

(* A directory held in memory: the names of its files and their text. A name
   with a [/] in it is a file in a directory inside this one. [reads] collects
   the paths that the loader asks for. *)
let files_in ?(reads = ref []) directory (texts : (string * string) list) :
    Loader.files =
  let beside name =
    if directory = "." then name else Filename.concat directory name
  in
  {
    read =
      (fun path ->
        reads := path :: !reads;
        match
          List.find_opt
            (fun (name, _) ->
              path = name || path = Filename.concat directory name)
            texts
        with
        | Some (_, text) when text = "<unreadable>" -> Error "Permission denied"
        | Some (_, text) -> Ok text
        | None -> Error "No such file or directory");
    list =
      (fun asked ->
        (* What is directly in [asked]: the files there, and the directories
           that hold the files further down. *)
        let asked = plain asked in
        List.sort_uniq compare
          (List.filter_map
             (fun (name, _) ->
               let path = plain (beside name) in
               let inside =
                 if asked = "." then Some path
                 else
                   let prefix = asked ^ "/" in
                   if String.starts_with ~prefix path then
                     Some
                       (String.sub path (String.length prefix)
                          (String.length path - String.length prefix))
                   else None
               in
               Option.map
                 (fun rest -> List.hd (String.split_on_char '/' rest))
                 inside)
             texts));
  }

(* The program whose entry is the file [entry] of [texts], which are the files
   of one directory. [library] is the standard library it has, which is the
   real one unless a test brings its own. *)
let load ?reads ?(directory = ".") ?typed ?(library = Standard_library.modules)
    entry texts =
  let path =
    match typed with
    | Some typed -> typed
    | None -> if directory = "." then entry else Filename.concat directory entry
  in
  Loader.load ~library
    ~files:(files_in ?reads directory texts)
    ~path ~source:(List.assoc entry texts)

(* A file as the tests write it: "path" for a script and "path=Name" for a
   module. *)
let described (file : Loader.file) =
  match file.name with None -> file.path | Some name -> file.path ^ "=" ^ name

(* The files of a program in the order they are loaded, without the ones of
   the standard library. *)
let loads expected ?directory ?typed ?library entry texts () =
  match load ?directory ?typed ?library entry texts with
  | Error diagnostic -> fail diagnostic.message
  | Ok loaded ->
      check (list string) entry expected
        (List.filter_map
           (fun (file : Loader.file) ->
             if file.origin = Standard then None else Some (described file))
           loaded)

(* The diagnostic for a program: "file:line:column: message". *)
let fails_with expected ?directory ?typed ?library entry texts () =
  match load ?directory ?typed ?library entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic ->
      check string entry expected
        (Printf.sprintf "%s:%d:%d: %s" diagnostic.location.filename
           diagnostic.location.position.line diagnostic.location.position.column
           diagnostic.message)

let hints ?related expected ?directory ?typed ?library entry texts () =
  match load ?directory ?typed ?library entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic ->
      Option.iter
        (fun expected ->
          check
            (list (pair string string))
            "related" [ expected ]
            (List.map
               (fun (r : Common.Diagnostics.related) ->
                 (Common.Location.to_string r.location, r.message))
               diagnostic.related))
        related;
      check (option string) entry (Some expected) diagnostic.hint

let has_no_hint ?directory ?library entry texts () =
  match load ?directory ?library entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic -> check (option string) entry None diagnostic.hint

let shape = ("Shape.nite", "module Shape exposing (area)\narea = 1")

(* A module in a directory. *)
let geometry =
  ("Geometry/Shape.nite", "module Geometry.Shape exposing (area)\narea = 1")

(* A library whose one module is not imported by default. *)
let bools =
  [
    ("Bool", "module Bool exposing (code)\nforeign fun code(c : String) : Int");
  ]

(* A library whose one module imports [name]. *)
let needing name =
  [ ("Bool", Printf.sprintf "module Bool exposing (a)\nimport %s\na = 1" name) ]

let loaded ?library entry texts =
  match load ?library entry texts with
  | Error diagnostic -> fail diagnostic.message
  | Ok loaded -> loaded

let test_library_comes_first () =
  check (list string) "files"
    [
      "midnite/Option.nite=Option";
      "midnite/Pair.nite=Pair";
      "midnite/Result.nite=Result";
      "midnite/Rounding.nite=Rounding";
      "midnite/Int.nite=Int";
      "midnite/Char.nite=Char";
      "midnite/Function.nite=Function";
      "midnite/Order.nite=Order";
      "midnite/List.nite=List";
      "midnite/String.nite=String";
      "midnite/Bytes.nite=Bytes";
      "midnite/Unit.nite=Unit";
      "Shape.nite=Shape";
      "main.nite";
    ]
    (List.map described
       (loaded "main.nite" [ ("main.nite", "import Shape\nmain = 1"); shape ]));
  check (list bool) "which are the library's"
    (List.init 12 (fun _ -> true) @ [ false; false ])
    (List.map
       (fun (file : Loader.file) -> file.origin = Standard)
       (loaded "main.nite" [ ("main.nite", "import Shape\nmain = 1"); shape ]))

(* An import as the tests write it: the module, the other name it is given,
   what it lists, and a star in front where the file did not write it. *)
let imported (import : Ast.import) =
  Printf.sprintf "%s%s%s%s"
    (if import.by_default then "*" else "")
    import.module_name.node
    (match import.alias with Some alias -> " as " ^ alias.node | None -> "")
    (match import.exposing with
    | [] -> ""
    | exposing ->
        Printf.sprintf " (%s)"
          (String.concat ", " (List.map Ast.exposed_source exposing)))

let imports_of path files =
  List.map imported
    (List.find (fun (file : Loader.file) -> file.path = path) files).program
      .imports

let test_default_imports () =
  let files =
    loaded "main.nite"
      [
        ( "main.nite",
          "import Shape\nimport Float64 exposing (add, sqrt)\nmain = 1" );
        shape;
      ]
  in
  check (list string) "a script"
    [
      "*Int";
      "*String";
      "*Char";
      "*Bytes";
      "*List";
      "*Option (Option(..))";
      "*Result (Result(..))";
      "*Pair (Pair(..))";
      "*Unit (Unit(..))";
      "Shape";
      "Float64 (add, sqrt)";
    ]
    (imports_of "main.nite" files);
  check (list string) "a module"
    [
      "*Int";
      "*String";
      "*Char";
      "*Bytes";
      "*List";
      "*Option (Option(..))";
      "*Result (Result(..))";
      "*Pair (Pair(..))";
      "*Unit (Unit(..))";
    ]
    (imports_of "Shape.nite" files)

let test_literal_dependency () =
  let library =
    [ ("Decimal", "module Decimal exposing (sample)\nsample = 1.0") ]
  in
  let files source = loaded ~library "main.nite" [ ("main.nite", source) ] in
  check (list string) "not an import" []
    (imports_of "main.nite" (files "main = 1.0"));
  check (list string) "nested literal, dependency loaded once"
    [ "midnite/Decimal.nite=Decimal"; "main.nite" ]
    (List.map described
       (files "fun f(x) = if x then 1.0 else 2.0\nmain = f(True)"));
  check (list string) "literals only in documentation do not affect a build"
    [ "main.nite" ]
    (List.map described (files "## ```\n## 1.0 == 1.0\n## ```\nmain = 1.0f64"))

let test_library_files_import_what_they_say () =
  let files = loaded "main.nite" [ ("main.nite", "main = 1") ] in
  List.iter
    (fun (file : Loader.file) ->
      if file.origin = Standard then
        check (list string) file.path
          (match file.name with
          | Some "List" ->
              [
                "Char";
                "Function";
                "Option (Option(..))";
                "Order";
                "Pair (Pair(..))";
                "Result (Result(..))";
              ]
          | Some "String" -> [ "Char"; "List"; "Option (Option(..))" ]
          | Some "Int" ->
              [
                "Option (Option(..))";
                "Pair (Pair(..))";
                "Result (Result(..))";
                "Rounding";
              ]
          | Some "Bytes" -> [ "Option (Option(..))" ]
          | _ -> [])
          (imports_of file.path files))
    files

let test_library_is_not_read () =
  let reads = ref [] in
  let texts =
    [
      ("main.nite", "import Float64 exposing (sqrt)\nmain = 1");
      ("Float64.nite", "this is not Midnite");
      ("Option.nite", "neither is this");
    ]
  in
  (match load ~reads "main.nite" texts with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message);
  check (list string) "reads" [] !reads

let test_partial_library () =
  let library =
    [ ("Option", "module Option exposing (Option(..))\ntype Option<a> = None") ]
  in
  check (list string) "imports" [ "*Option (Option(..))" ]
    (imports_of "main.nite"
       (loaded ~library "main.nite" [ ("main.nite", "main = 1") ]))

let test_library_files_import_each_other () =
  let library =
    [
      ("Unit", "module Unit exposing (a)\nimport Bool\na = 1");
      ("Bool", "module Bool exposing (b)\nb = 1");
    ]
  in
  check (list string) "files"
    [ "midnite/Bool.nite=Bool"; "midnite/Unit.nite=Unit"; "main.nite" ]
    (List.map described
       (loaded ~library "main.nite" [ ("main.nite", "main = 1") ]))

let test_standard_source () =
  let library = Standard_library.modules in
  check (option string) "a module of the library"
    (Some (List.assoc "Option" library))
    (Loader.standard_source ~library "midnite/Option.nite");
  check (option string) "a file of a program" None
    (Loader.standard_source ~library "Option.nite")

(* A program reaches a module of the library by a reserved name and by no
   other, and has every default module there is: a file added to the library
   under another name would never be read. *)
let test_library_names () =
  let names = List.map fst Standard_library.modules in
  List.iter
    (fun name ->
      check bool
        (Printf.sprintf "%s is a reserved name" name)
        true
        (List.mem name Loader.reserved))
    names;
  List.iter
    (fun (name, _) ->
      check bool
        (Printf.sprintf "the library has %s" name)
        true (List.mem name names))
    Loader.defaults

(* Every file of the real library loads, and the foreign functions are where
   the reference says they are. *)
let test_library_declares_foreign_functions () =
  let files =
    loaded "main.nite" [ ("main.nite", "import Float64\nmain = 1") ]
  in
  let foreign name =
    let file =
      List.find
        (fun (file : Loader.file) ->
          file.origin = Standard && file.name = Some name)
        files
    in
    List.map
      (fun (foreign : Ast.foreign_decl) -> foreign.name.node)
      file.program.foreign
  in
  check (list string) "Int"
    [
      "checked_add";
      "checked_subtract";
      "checked_multiply";
      "checked_sum";
      "divide_product";
      "to_string";
      "as_char";
    ]
    (foreign "Int");
  check (list string) "Char" [ "to_int"; "to_string" ] (foreign "Char");
  check (list string) "Float64"
    [
      "add";
      "subtract";
      "multiply";
      "divide";
      "power";
      "power_int";
      "negate";
      "abs";
      "sqrt";
      "hypot";
      "ln";
      "log10";
      "sin";
      "cos";
      "finite?";
      "equal?";
      "less?";
      "at_most?";
      "from_int";
      "truncate";
      "from_string";
      "to_string";
    ]
    (foreign "Float64");
  check (list string) "String"
    [
      "length";
      "take";
      "drop";
      "to_list";
      "split";
      "trim_start";
      "trim_end";
      "to_upper";
      "to_lower";
      "int?";
      "as_int";
      "contains?";
      "starts_with?";
      "ends_with?";
    ]
    (foreign "String");
  check (list string) "Bytes"
    [ "length"; "pack"; "read"; "slice"; "join"; "encode_utf8"; "decode_utf8" ]
    (foreign "Bytes");
  check (list string) "List" [] (foreign "List");
  check (list string) "Option" [] (foreign "Option")

let test_only_what_is_reached_is_read () =
  let reads = ref [] in
  let texts =
    [
      ("main.nite", "import Shape\nimport Style\nmain = 1");
      shape;
      ("Style.nite", "module Style exposing (bold)\nimport Shape\nbold = 1");
      ("Broken.nite", "module Broken exposing (\n");
    ]
  in
  (match load ~reads "main.nite" texts with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message);
  (* The entry is handed over, and a module is read once however many files
     import it. *)
  check (list string) "reads" [ "Shape.nite"; "Style.nite" ] (List.rev !reads)

let test_programs_are_kept () =
  match
    Result.map
      (List.filter (fun (file : Loader.file) -> file.origin <> Standard))
      (load "main.nite" [ ("main.nite", "import Shape\nmain = 1"); shape ])
  with
  | Ok [ shape; main ] ->
      check (option string) "the module" (Some "Shape") shape.name;
      check int "its declarations" 1 (List.length shape.program.declarations);
      check bool "its header" true (Option.is_some shape.program.header);
      check (option string) "the script" None main.name;
      check int "the imports it writes" 1
        (List.length
           (List.filter
              (fun (import : Ast.import) -> not import.by_default)
              main.program.imports))
  | Ok _ -> fail "expected two files"
  | Error diagnostic -> fail diagnostic.message

let test_other_names_are_kept () =
  check (list string) "the imports of the entry"
    [
      "*Int";
      "*String";
      "*Char";
      "*Bytes";
      "*List";
      "*Option (Option(..))";
      "*Result (Result(..))";
      "*Pair (Pair(..))";
      "*Unit (Unit(..))";
      "Shape as S (area)";
      "Geometry.Shape as Form";
    ]
    (imports_of "main.nite"
       (loaded "main.nite"
          [
            ( "main.nite",
              "import Shape as S exposing (area)\n\
               import Geometry.Shape as Form\n\
               main = 1" );
            shape;
            geometry;
          ]))

let () =
  run "Loader tests"
    [
      ( "programs",
        [
          test_case "a script" `Quick
            (loads [ "main.nite" ] "main.nite" [ ("main.nite", "main = 1") ]);
          test_case "a module" `Quick
            (loads [ "Shape.nite=Shape" ] "Shape.nite" [ shape ]);
          test_case "a module comes before the file that imports it" `Quick
            (loads
               [ "Shape.nite=Shape"; "main.nite" ]
               "main.nite"
               [ ("main.nite", "import Shape\nmain = 1"); shape ]);
          test_case "imports are followed in order, depth first" `Quick
            (loads
               [
                 "D.nite=D";
                 "B.nite=B";
                 "C.nite=C";
                 "A.nite=A";
                 "E.nite=E";
                 "main.nite";
               ]
               "main.nite"
               [
                 ("main.nite", "import A\nimport E\nmain = 1");
                 ("A.nite", "module A exposing (a)\nimport B\nimport C\na = 1");
                 ("B.nite", "module B exposing (b)\nimport D\nb = 1");
                 ("C.nite", "module C exposing (c)\nimport D\nc = 1");
                 ("D.nite", "module D exposing (d)\nd = 1");
                 ("E.nite", "module E exposing (e)\nimport C\ne = 1");
               ]);
          test_case "a module that two files import is loaded once" `Quick
            (loads
               [ "Shape.nite=Shape"; "Style.nite=Style"; "App.nite=App" ]
               "App.nite"
               [
                 ( "App.nite",
                   "module App exposing (main)\n\
                    import Style\n\
                    import Shape\n\
                    main = 1" );
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
                 shape;
               ]);
          test_case "a file that nothing imports is not read" `Quick
            (loads
               [ "Shape.nite=Shape"; "main.nite" ]
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 shape;
                 ("Broken.nite", "module Broken exposing (");
                 ("Other.nite", "module Wrong exposing (a)");
               ]);
          test_case "modules are beside the entry" `Quick
            (loads
               [ "src/Shape.nite=Shape"; "src/main.nite" ]
               ~directory:"src" "main.nite"
               [ ("main.nite", "import Shape\nmain = 1"); shape ]);
          test_case "a path is written the way the entry's was" `Quick
            (loads
               [ "./Shape.nite=Shape"; "./main.nite" ]
               ~typed:"./main.nite" "main.nite"
               [ ("main.nite", "import Shape\nmain = 1"); shape ]);
          test_case "the entry under the name the directory lists" `Quick
            (loads [ "app.nite=App" ] ~typed:"app.nite" "App.nite"
               [ ("App.nite", "module App exposing (main)\nmain = 1") ]);
          test_case "a script can have any name" `Quick
            (loads [ "List.nite" ] "List.nite" [ ("List.nite", "main = 1") ]);
          test_case "only what is reached is read" `Quick
            test_only_what_is_reached_is_read;
          test_case "the parsed files are kept" `Quick test_programs_are_kept;
        ] );
      ( "test clients",
        [
          test_case "a test, a shared fixture and the application" `Quick
            (loads ~directory:"app"
               [
                 "app/src/Geometry/Shape.nite=Geometry.Shape";
                 "app/test/Support/Squares.nite=Support.Squares";
                 "app/test/Geometry/ShapeTest.nite=Geometry.ShapeTest";
               ]
               "test/Geometry/ShapeTest.nite"
               [
                 ( "test/Geometry/ShapeTest.nite",
                   "module Geometry.ShapeTest exposing (area)\n\
                    import Support.Squares\n\
                    import Geometry.Shape\n\
                    area = 1" );
                 ( "test/Support/Squares.nite",
                   "module Support.Squares exposing (small)\n\
                    import Geometry.Shape\n\
                    small = 1" );
                 ("src/Geometry/Shape.nite", snd geometry);
               ]);
          test_case "a single-file application with a test driver" `Quick
            (loads
               [ "Shape.nite=Shape"; "test/run.nite" ]
               "test/run.nite"
               [ ("test/run.nite", "import Shape\nmain = Shape.area"); shape ]);
          test_case "a script under test is not a module" `Quick
            (fails_with
               "test/ShapeTest.nite:2:8: `src/Shape.nite` has no header, so it \
                cannot be imported"
               "test/ShapeTest.nite"
               [
                 ( "test/ShapeTest.nite",
                   "module ShapeTest exposing (area)\nimport Shape\narea = 1" );
                 ("src/Shape.nite", "main = 1");
               ]);
          test_case "test fixtures are unavailable even after loading" `Quick
            (fails_with "src/Shape.nite:2:8: there is no module named `Fixture`"
               "test/ShapeTest.nite"
               [
                 ( "test/ShapeTest.nite",
                   "module ShapeTest exposing (area)\n\
                    import Fixture\n\
                    import Shape\n\
                    area = 1" );
                 ("test/Fixture.nite", "module Fixture exposing (a)\na = 1");
                 ( "src/Shape.nite",
                   "module Shape exposing (area)\nimport Fixture\narea = 1" );
               ]);
          test_case "two exact matches do not shadow one another" `Quick
            (fails_with "test/run.nite:1:8: two files name the module `Shape`"
               "test/run.nite"
               [
                 ("test/run.nite", "import Shape\nmain = 1");
                 ("test/Shape.nite", snd shape);
                 ("src/Shape.nite", snd shape);
               ]);
          test_case "a misspelt application path still gets a hint" `Quick
            (hints
               "there is a file `src/shape.nite`, but a module has the name of \
                its file letter for letter: rename the file to `Shape.nite`"
               "test/run.nite"
               [
                 ("test/run.nite", "import Shape\nmain = 1");
                 ("src/shape.nite", snd shape);
               ]);
          test_case "a test directory under the spelling its parent lists"
            `Quick
            (loads
               [ "test/GEOMETRY/ShapeTest.nite=Geometry.ShapeTest" ]
               ~typed:"test/GEOMETRY/ShapeTest.nite"
               "test/Geometry/ShapeTest.nite"
               [
                 ( "test/Geometry/ShapeTest.nite",
                   "module Geometry.ShapeTest exposing (area)\narea = 1" );
               ]);
          test_case "the test directory fixes the root of the suite" `Quick
            (fails_with
               "test/Geometry/ShapeTest.nite:1:8: this header names the module \
                `ShapeTest`, but the file is `test/Geometry/ShapeTest.nite`"
               "test/Geometry/ShapeTest.nite"
               [
                 ( "test/Geometry/ShapeTest.nite",
                   "module ShapeTest exposing (area)\narea = 1" );
               ]);
          test_case "cycles through a test helper" `Quick
            (fails_with
               "test/Helper.nite:2:8: this import closes a cycle: `ShapeTest` \
                imports `Helper` and `Helper` imports `ShapeTest`"
               "test/ShapeTest.nite"
               [
                 ( "test/ShapeTest.nite",
                   "module ShapeTest exposing (area)\nimport Helper\narea = 1"
                 );
                 ( "test/Helper.nite",
                   "module Helper exposing (a)\nimport ShapeTest\na = 1" );
               ]);
        ] );
      ( "modules that are not found",
        [
          test_case "no such file" `Quick
            (fails_with "main.nite:1:8: there is no module named `Shape`"
               "main.nite"
               [ ("main.nite", "import Shape\nmain = 1") ]);
          test_case "no such file gets a hint" `Quick
            (hints
               "it would be the file `Shape.nite`: a module is looked for in \
                the directory of the file that the command names"
               "main.nite"
               [ ("main.nite", "import Shape\nmain = 1") ]);
          test_case "a missing Float points to its replacement" `Quick
            (hints
               "the standard module `Float` was replaced by `Float64`: write \
                `import Float64`"
               "main.nite"
               [ ("main.nite", "import Float\nmain = Float.to_string(1.0f64)") ]);
          test_case "the former round cannot just be imported from Float64"
            `Quick
            (hints
               "the standard module `Float` was replaced by `Float64`: write \
                `import Float64`; add `import Rounding`, replace `round(x)` \
                with `Float64.to_int(x, ~rounding = Rounding.NearestAway)` and \
                handle `None`"
               "main.nite"
               [
                 ( "main.nite",
                   "import Float exposing (round)\nmain = round(1.5f64)" );
               ]);
          test_case "the replacement keeps the alias in a test" `Quick
            (hints
               "the standard module `Float` was replaced by `Float64`: write \
                `import Float64 as F`; replace `floor(x)` with `F.to_int(x, \
                ~rounding = R.Floor)` and handle `None`"
               "test/run.nite"
               [
                 ( "test/run.nite",
                   "import Float as F exposing (floor)\n\
                    import Rounding as R\n\
                    main = floor(1.5f64)" );
               ]);
          test_case "reuse an existing Float64 import" `Quick
            (hints
               "the standard module `Float` was replaced by `Float64`: leave \
                this import out and use `F`; replace `ceiling(x)` with \
                `F.to_int(x, ~rounding = Rounding.Ceiling)` and handle `None`"
               "main.nite"
               [
                 ( "main.nite",
                   "import Float64 as F\n\
                    import Rounding\n\
                    import Float exposing (ceiling)\n\
                    main = ceiling(1.5f64)" );
               ]);
          test_case "a test helper called Float takes precedence" `Quick
            (loads
               [ "test/Float.nite=Float"; "test/run.nite" ]
               "test/run.nite"
               [
                 ( "test/run.nite",
                   "import Float as F exposing (round)\nmain = round(1)" );
                 ( "test/Float.nite",
                   "module Float exposing (round)\nfun round(x) = x" );
               ]);
          test_case "a case mismatch still points to the file" `Quick
            (hints
               "there is a file `float.nite`, but a module has the name of its \
                file letter for letter: rename the file to `Float.nite`"
               "main.nite"
               [
                 ("main.nite", "import Float\nmain = 1");
                 ("float.nite", "module Float exposing (one)\none = 1");
               ]);
          test_case "a library without Float64 cannot suggest it" `Quick
            (hints
               "it would be the file `Float.nite`: a module is looked for in \
                the directory of the file that the command names"
               ~library:[] "main.nite"
               [ ("main.nite", "import Float\nmain = 1") ]);
          test_case "the hint names the directory" `Quick
            (hints
               "it would be the file `src/Shape.nite`: a module is looked for \
                in the directory of the file that the command names"
               ~directory:"src" "main.nite"
               [ ("main.nite", "import Shape\nmain = 1") ]);
          test_case "an import of a module that another file wants" `Quick
            (fails_with "Style.nite:2:8: there is no module named `Shape`"
               "main.nite"
               [
                 ("main.nite", "import Style\nmain = 1");
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a file whose name differs in case" `Quick
            (fails_with "main.nite:1:8: there is no module named `Shape`"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("shape.nite", "module Shape exposing (area)\narea = 1");
               ]);
          test_case "a file whose name differs in case gets a hint" `Quick
            (hints
               "there is a file `src/shape.nite`, but a module has the name of \
                its file letter for letter: rename the file to `Shape.nite`"
               ~directory:"src" "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("shape.nite", "module Shape exposing (area)\narea = 1");
               ]);
          test_case "a file that cannot be read" `Quick
            (fails_with
               "main.nite:1:8: could not read the module `Shape`: Permission \
                denied"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "<unreadable>");
               ]);
          test_case "the first import that fails is the one reported" `Quick
            (fails_with "A.nite:2:8: there is no module named `Missing`"
               "main.nite"
               [
                 ("main.nite", "import A\nimport AlsoMissing\nmain = 1");
                 ("A.nite", "module A exposing (a)\nimport Missing\na = 1");
               ]);
        ] );
      ( "headers",
        [
          test_case "an imported file without one" `Quick
            (fails_with
               "main.nite:1:8: `Shape.nite` has no header, so it cannot be \
                imported"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "area = 1");
               ]);
          test_case "an imported file without one gets a hint" `Quick
            (hints
               "a file that others import starts with what it exposes: add \
                `module Shape exposing (…)` as its first line"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "area = 1");
               ]);
          test_case "the file is named with its directory" `Quick
            (fails_with
               "src/main.nite:1:8: `src/Shape.nite` has no header, so it \
                cannot be imported"
               ~directory:"src" "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "area = 1");
               ]);
          test_case "a script that a module imports back" `Quick
            (fails_with
               "Shape.nite:2:8: `Report.nite` has no header, so it cannot be \
                imported"
               "Report.nite"
               [
                 ("Report.nite", "import Shape\nmain = 1");
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Report\narea = 1" );
               ]);
          test_case "another name than the file's" `Quick
            (fails_with
               "Shape.nite:1:8: this header names the module `Shapes`, but the \
                file is `Shape.nite`"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "module Shapes exposing (area)\narea = 1");
               ]);
          test_case "another name than the file's gets a hint" `Quick
            (hints
               "a module has the name of its file: write `module Shape`, or \
                rename the file to `Shapes.nite`"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "module Shapes exposing (area)\narea = 1");
               ]);
          test_case "another name than the entry's" `Quick
            (fails_with
               "App.nite:1:8: this header names the module `Main`, but the \
                file is `App.nite`"
               "App.nite"
               [ ("App.nite", "module Main exposing (main)\nmain = 1") ]);
          test_case "a file whose name is not capitalised" `Quick
            (fails_with
               "app.nite:1:8: this header names the module `App`, but the file \
                is `app.nite`"
               "app.nite"
               [ ("app.nite", "module App exposing (main)\nmain = 1") ]);
          test_case "a file whose name is not capitalised gets a hint" `Quick
            (hints
               "a module has the name of its file: rename the file to \
                `App.nite`"
               "app.nite"
               [ ("app.nite", "module App exposing (main)\nmain = 1") ]);
          test_case "the name of a standard module" `Quick
            (fails_with "List.nite:1:8: `List` is the name of a standard module"
               "List.nite"
               [ ("List.nite", "module List exposing (map)\nmap = 1") ]);
          test_case "the name of a standard module gets a hint" `Quick
            (hints
               "a program cannot have a module with the name of a standard \
                one; give the module and its file another name"
               "Option.nite"
               [ ("Option.nite", "module Option exposing (map)\nmap = 1") ]);
          test_case "a syntax error in a module" `Quick
            (fails_with
               "Shape.nite:2:8: expected an expression, but found the end of \
                the file"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "module Shape exposing (area)\narea = ");
               ]);
          test_case "a syntax error comes before a later import" `Quick
            (fails_with
               "Shape.nite:2:8: expected an expression, but found the end of \
                the file"
               "main.nite"
               [
                 ("main.nite", "import Shape\nimport Missing\nmain = 1");
                 ("Shape.nite", "module Shape exposing (area)\narea = ");
               ]);
          test_case "a syntax error in the entry comes before its imports"
            `Quick
            (fails_with
               "main.nite:2:8: expected an expression, but found the end of \
                the file"
               "main.nite"
               [ ("main.nite", "import Missing\nmain = ") ]);
        ] );
      ( "imports",
        [
          test_case "a cycle of two" `Quick
            (fails_with
               "Style.nite:2:8: this import closes a cycle: `Shape` imports \
                `Style` and `Style` imports `Shape`"
               "Shape.nite"
               [
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a cycle of three" `Quick
            (fails_with
               "Style.nite:2:8: this import closes a cycle: `App` imports \
                `Shape`, `Shape` imports `Style` and `Style` imports `App`"
               "App.nite"
               [
                 ( "App.nite",
                   "module App exposing (main)\nimport Shape\nmain = 1" );
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport App\nbold = 1" );
               ]);
          test_case "a cycle that the entry is not part of" `Quick
            (fails_with
               "Style.nite:2:8: this import closes a cycle: `Shape` imports \
                `Style` and `Style` imports `Shape`"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a cycle gets a hint" `Quick
            (hints
               "modules cannot import each other: declare what needs each \
                other in one module, or move what both need into a module that \
                both import"
               "Shape.nite"
               [
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.nite",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a module that imports itself" `Quick
            (fails_with "Shape.nite:2:8: a file cannot import itself"
               "Shape.nite"
               [
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Shape\narea = 1" );
               ]);
          test_case "a module that imports itself gets a hint" `Quick
            (hints
               "this file is `Shape.nite`; a file uses its own names without \
                an import, and without `Shape.` in front"
               "Shape.nite"
               [
                 ( "Shape.nite",
                   "module Shape exposing (area)\nimport Shape\narea = 1" );
               ]);
          test_case "a script that imports itself" `Quick
            (fails_with "Report.nite:1:8: a file cannot import itself"
               "Report.nite"
               [ ("Report.nite", "import Report\nmain = 1") ]);
          test_case "a module imported twice" `Quick
            (fails_with "main.nite:3:8: `Shape` is already imported" "main.nite"
               [
                 ( "main.nite",
                   "import Shape\n\
                    import Style\n\
                    import Shape exposing (area)\n\
                    main = 1" );
                 shape;
                 ("Style.nite", "module Style exposing (bold)\nbold = 1");
               ]);
          test_case "a module imported twice gets a hint" `Quick
            (hints
               ~related:("main.nite:1:8", "first imported here")
               "keep one import and list any unqualified names in a single \
                `exposing (…)`"
               "main.nite"
               [
                 ( "main.nite",
                   "import Shape\nimport Shape exposing (area)\nmain = 1" );
                 shape;
               ]);
          test_case "a standard module that is not there yet" `Quick
            (fails_with "main.nite:1:8: the module `Bool` does not exist yet"
               "main.nite"
               [ ("main.nite", "import Bool\nmain = 1") ]);
          test_case "a standard module that is not there yet gets a hint" `Quick
            (hints
               "the name is kept for the standard library, which has no such \
                module yet; a module of a program needs another name"
               "main.nite"
               [ ("main.nite", "import Bool exposing (negate)\nmain = 1") ]);
          test_case "a standard module that a file is named after" `Quick
            (fails_with "main.nite:1:8: the module `Bool` does not exist yet"
               "main.nite"
               [
                 ("main.nite", "import Bool\nmain = 1");
                 ("Bool.nite", "module Bool exposing (ok)\nok = 1");
               ]);
        ] );
      ( "the standard library",
        [
          test_case "its modules come first" `Quick test_library_comes_first;
          test_case "a file of a program imports some of it by default" `Quick
            test_default_imports;
          test_case "decimal literals load a dependency without importing it"
            `Quick test_literal_dependency;
          test_case "a literal needs the standard Decimal module" `Quick
            (fails_with
               "main.nite:1:8: a decimal literal needs the standard Decimal \
                module"
               ~library:[] "main.nite"
               [ ("main.nite", "main = 1.0") ]);
          test_case "a file of the library imports what it says" `Quick
            test_library_files_import_what_they_say;
          test_case "a module of it is not looked for in the directory" `Quick
            test_library_is_not_read;
          test_case "a library can be without a default module" `Quick
            test_partial_library;
          test_case "a module of it that is not a default is imported" `Quick
            (loads [ "main.nite" ] ~library:bools "main.nite"
               [ ("main.nite", "import Bool\nmain = 1") ]);
          test_case "a file named like a module of it can be the entry" `Quick
            (loads [ "Float64.nite" ] "Float64.nite"
               [ ("Float64.nite", "main = 1") ]);
          test_case "a module of it is not the file of that name" `Quick
            (fails_with
               "Float64.nite:1:8: `Float64` is the name of a standard module"
               "Float64.nite"
               [ ("Float64.nite", "module Float64 exposing (main)\nmain = 1") ]);
          test_case "Float is available to a program" `Quick
            (loads [ "Float.nite=Float" ] "Float.nite"
               [ ("Float.nite", "module Float exposing (main)\nmain = 1") ]);
          test_case
            "a missing header belongs to the module, not a synthetic import"
            `Quick
            (fails_with
               ~library:[ ("List", "") ]
               "midnite/List.nite:1:1: a standard library module needs a header"
               "library.nite"
               [ ("library.nite", "main = 0") ]);
          test_case "a dotted name in a flat library directory" `Quick
            (hints
               ~library:[ ("Json.Decode", "module Decode exposing (n)\nn = 1") ]
               "write `module Json.Decode`: a standard module has the name of \
                its file, dots included"
               "library.nite"
               [ ("library.nite", "import Json.Decode\nmain = 0") ]);
          test_case "its files import each other" `Quick
            test_library_files_import_each_other;
          test_case "its files import nothing else" `Quick
            (fails_with ~library:(needing "Shape")
               "midnite/Bool.nite:2:8: there is no module named `Shape`"
               "main.nite"
               [ ("main.nite", "import Bool\nmain = 1"); shape ]);
          test_case "its files import nothing else, with a hint" `Quick
            (hints ~library:(needing "Shape")
               "a file of the standard library imports modules of the standard \
                library only"
               "main.nite"
               [ ("main.nite", "import Bool\nmain = 1"); shape ]);
          test_case "its files cannot import each other in a cycle" `Quick
            (fails_with
               ~library:
                 [
                   ("Unit", "module Unit exposing (a)\nimport Bool\na = 1");
                   ("Bool", "module Bool exposing (b)\nimport Unit\nb = 1");
                 ]
               "midnite/Bool.nite:2:8: this import closes a cycle: `Unit` \
                imports `Bool` and `Bool` imports `Unit`"
               "main.nite"
               [ ("main.nite", "main = 1") ]);
          test_case "its text is found by the path of a diagnostic" `Quick
            test_standard_source;
          test_case "its modules have the reserved names" `Quick
            test_library_names;
        ] );
      ( "imports of a default module",
        [
          test_case "one that lists a name adds to the default" `Quick
            (loads [ "main.nite" ] "main.nite"
               [ ("main.nite", "import Char exposing (to_int)\nmain = 1") ]);
          test_case "one that lists nothing" `Quick
            (fails_with "main.nite:1:8: `Char` is imported in every file"
               "main.nite"
               [ ("main.nite", "import Char\nmain = 1") ]);
          test_case "one that lists nothing gets a hint" `Quick
            (hints
               "leave this line out; to use a name of `Char` without the \
                module in front, list it, as in `import Char exposing \
                (digit?)`"
               "main.nite"
               [ ("main.nite", "import Char\nmain = 1") ]);
          test_case "one of a module that has no functions" `Quick
            (hints "leave this line out" "main.nite"
               [ ("main.nite", "import Unit\nmain = 1") ]);
          test_case "one of a module that has types and functions" `Quick
            (hints
               "leave this line out; to use a name of `Option` without the \
                module in front, list it, as in `import Option exposing \
                (and_then)`"
               "main.nite"
               [ ("main.nite", "import Option\nmain = 1") ]);
          test_case "one that lists what every file has" `Quick
            (fails_with "main.nite:1:25: `Option(..)` is imported in every file"
               "main.nite"
               [
                 ("main.nite", "import Option exposing (Option(..))\nmain = 1");
               ]);
          test_case "one that lists what every file has gets a hint" `Quick
            (hints "leave this line out" "main.nite"
               [
                 ("main.nite", "import Option exposing (Option(..))\nmain = 1");
               ]);
          test_case "one that lists it among other names" `Quick
            (fails_with "main.nite:1:30: `Result(..)` is imported in every file"
               "main.nite"
               [
                 ( "main.nite",
                   "import Result exposing (map, Result(..))\nmain = 1" );
               ]);
          test_case "one that lists it among other names gets a hint" `Quick
            (hints "leave it out of this list" "main.nite"
               [
                 ( "main.nite",
                   "import Result exposing (map, Result(..))\nmain = 1" );
               ]);
          test_case "one that lists a type without its constructors" `Quick
            (fails_with "main.nite:1:25: `Option(..)` is imported in every file"
               "main.nite"
               [ ("main.nite", "import Option exposing (Option)\nmain = 1") ]);
          test_case "an import cannot take constructors away" `Quick
            (hints
               "leave this line out; an import adds names, and cannot take the \
                constructors of `Option` away"
               "main.nite"
               [ ("main.nite", "import Option exposing (Option)\nmain = 1") ]);
          test_case "nor can one that lists other names too" `Quick
            (hints
               "leave it out of this list; an import adds names, and cannot \
                take the constructors of `Option` away"
               "main.nite"
               [
                 ("main.nite", "import Option exposing (Option, map)\nmain = 1");
               ]);
          test_case "a default module is imported once by hand" `Quick
            (fails_with "main.nite:2:8: `Char` is already imported" "main.nite"
               [
                 ( "main.nite",
                   "import Char exposing (to_int)\n\
                    import Char exposing (to_string)\n\
                    main = 1" );
               ]);
          test_case "a default module keeps its name" `Quick
            (fails_with "main.nite:1:16: `Char` cannot be given another name"
               "main.nite"
               [ ("main.nite", "import Char as C\nmain = 1") ]);
          test_case "a default module keeps its name, with a hint" `Quick
            (hints
               "every file has `Char` without an import, and it would still be \
                there beside `C`; leave this line out, and write `Char.name` \
                for a name of the module"
               "main.nite"
               [ ("main.nite", "import Char as C\nmain = 1") ]);
          test_case "a default module that lists names keeps its name" `Quick
            (hints
               "every file has `Char` without an import, and it would still be \
                there beside `C`; leave `as C` out"
               "main.nite"
               [ ("main.nite", "import Char as C exposing (to_int)\nmain = 1") ]);
          test_case "a default type's module keeps its name" `Quick
            (fails_with "main.nite:1:18: `Option` cannot be given another name"
               "main.nite"
               [ ("main.nite", "import Option as Maybe\nmain = 1") ]);
        ] );
      ( "foreign declarations",
        [
          test_case "a program cannot invent a scalar type" `Quick
            (fails_with
               "main.nite:1:1: only the standard library can declare a foreign \
                type"
               "main.nite"
               [ ("main.nite", "foreign type Distance\nmain = 1") ]);
          test_case "a program cannot invent a scheduler requirement" `Quick
            (fails_with
               "main.nite:1:1: only the standard library can declare a foreign \
                effect"
               "main.nite"
               [ ("main.nite", "foreign effect Run\nmain = 1") ]);
          test_case "one in a program" `Quick
            (fails_with
               "main.nite:1:1: only the standard library can declare a foreign \
                function"
               "main.nite"
               [
                 ( "main.nite",
                   "foreign fun sqrt(x : Float64) : Float64\nmain = 1" );
               ]);
          test_case "one in a program gets a hint" `Quick
            (hints
               "a foreign function is one that each backend of the compiler \
                supplies; define `sqrt` in Midnite, with `fun sqrt(…) = …`"
               "main.nite"
               [
                 ( "main.nite",
                   "foreign fun sqrt(x : Float64) : Float64\nmain = 1" );
               ]);
          test_case "one in a module of a program" `Quick
            (fails_with
               "Shape.nite:3:1: only the standard library can declare a \
                foreign function"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ( "Shape.nite",
                   "module Shape exposing (area)\n\
                    area = 1\n\
                    foreign fun sqrt(x : Float64) : Float64" );
               ]);
          test_case "the library declares them" `Quick
            test_library_declares_foreign_functions;
        ] );
      ( "modules in directories",
        [
          test_case "a dot in a name is a directory" `Quick
            (loads
               [ "Geometry/Shape.nite=Geometry.Shape"; "main.nite" ]
               "main.nite"
               [ ("main.nite", "import Geometry.Shape\nmain = 1"); geometry ]);
          test_case "every dot is one" `Quick
            (loads
               [ "Geometry/Solid/Cube.nite=Geometry.Solid.Cube"; "main.nite" ]
               "main.nite"
               [
                 ("main.nite", "import Geometry.Solid.Cube\nmain = 1");
                 ( "Geometry/Solid/Cube.nite",
                   "module Geometry.Solid.Cube exposing (side)\nside = 1" );
               ]);
          test_case "a name is a path from the directory of the entry" `Quick
            (loads
               [
                 "Geometry/Point.nite=Geometry.Point";
                 "Style.nite=Style";
                 "Geometry/Shape.nite=Geometry.Shape";
                 "main.nite";
               ]
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\n\
                    import Geometry.Point\n\
                    import Style\n\
                    area = 1" );
                 ( "Geometry/Point.nite",
                   "module Geometry.Point exposing (origin)\norigin = 0" );
                 ("Style.nite", "module Style exposing (plain)\nplain = 1");
               ]);
          test_case "a module beside the importer is not found by its last name"
            `Quick
            (fails_with
               "Geometry/Shape.nite:2:8: there is no module named `Point`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\n\
                    import Point\n\
                    area = 1" );
                 ( "Geometry/Point.nite",
                   "module Geometry.Point exposing (origin)\norigin = 0" );
               ]);
          test_case "a directory and a file can share a name" `Quick
            (loads
               [
                 "Geometry.nite=Geometry";
                 "Geometry/Shape.nite=Geometry.Shape";
                 "main.nite";
               ]
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry\nimport Geometry.Shape\nmain = 1" );
                 ("Geometry.nite", "module Geometry exposing (unit)\nunit = 1");
                 geometry;
               ]);
          test_case "in the directory of the entry" `Quick
            (loads
               [ "src/Geometry/Shape.nite=Geometry.Shape"; "src/main.nite" ]
               ~directory:"src" "main.nite"
               [ ("main.nite", "import Geometry.Shape\nmain = 1"); geometry ]);
          test_case "a path is written the way the entry's was" `Quick
            (loads
               [ "./Geometry/Shape.nite=Geometry.Shape"; "./main.nite" ]
               ~typed:"./main.nite" "main.nite"
               [ ("main.nite", "import Geometry.Shape\nmain = 1"); geometry ]);
          test_case "no such directory" `Quick
            (fails_with
               "main.nite:1:8: there is no module named `Geometry.Shape`"
               "main.nite"
               [ ("main.nite", "import Geometry.Shape\nmain = 1") ]);
          test_case "no such directory gets a hint" `Quick
            (hints
               "it would be the file `Geometry/Shape.nite`: the dots in the \
                name of a module are directories, from the directory of the \
                file that the command names"
               "main.nite"
               [ ("main.nite", "import Geometry.Shape\nmain = 1") ]);
          test_case "no such file in the directory" `Quick
            (hints
               "it would be the file `Geometry/Shape.nite`: the dots in the \
                name of a module are directories, from the directory of the \
                file that the command names"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Point.nite",
                   "module Geometry.Point exposing (origin)\norigin = 0" );
               ]);
          test_case "a file is not a directory" `Quick
            (hints
               "it would be the file `Geometry/Shape.nite`: the dots in the \
                name of a module are directories, from the directory of the \
                file that the command names"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ("Geometry.nite", "module Geometry exposing (unit)\nunit = 1");
               ]);
          test_case "a directory spelled otherwise" `Quick
            (fails_with
               "main.nite:1:8: there is no module named `Geometry.Shape`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\narea = 1" );
               ]);
          test_case "a directory spelled otherwise gets a hint" `Quick
            (hints
               "there is a directory `geometry`, but a module has the names of \
                its directories letter for letter: rename the directory to \
                `Geometry`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\narea = 1" );
               ]);
          test_case "a file spelled otherwise in a directory" `Quick
            (hints
               "there is a file `src/Geometry/shape.nite`, but a module has \
                the name of its file letter for letter: rename the file to \
                `Shape.nite`"
               ~directory:"src" "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/shape.nite",
                   "module Geometry.Shape exposing (area)\narea = 1" );
               ]);
          test_case "a file that cannot be read" `Quick
            (fails_with
               "main.nite:1:8: could not read the module `Geometry.Shape`: \
                Permission denied"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ("Geometry/Shape.nite", "<unreadable>");
               ]);
          test_case "a header without the directory" `Quick
            (fails_with
               "Geometry/Shape.nite:1:8: this header names the module `Shape`, \
                but the file is `Geometry/Shape.nite`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Shape exposing (area)\narea = 1" );
               ]);
          test_case "a header without the directory gets a hint" `Quick
            (hints
               "a module has the name of its file, after the names of the \
                directories it is in: write `module Geometry.Shape`, or move \
                the file to `Shape.nite`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Shape exposing (area)\narea = 1" );
               ]);
          test_case "a header with a directory the file is not in" `Quick
            (hints
               "a module has the name of its file, after the names of the \
                directories it is in: write `module Shape`, or move the file \
                to `Geometry/Shape.nite`"
               "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ( "Shape.nite",
                   "module Geometry.Shape exposing (area)\narea = 1" );
               ]);
          test_case "a file without a header" `Quick
            (fails_with
               "main.nite:1:8: `Geometry/Shape.nite` has no header, so it \
                cannot be imported"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ("Geometry/Shape.nite", "area = 1");
               ]);
          test_case "a file without a header gets a hint" `Quick
            (hints
               "a file that others import starts with what it exposes: add \
                `module Geometry.Shape exposing (…)` as its first line"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ("Geometry/Shape.nite", "area = 1");
               ]);
          test_case "a file that imports itself" `Quick
            (hints
               "this file is `Geometry/Shape.nite`; a file uses its own names \
                without an import, and without `Geometry.Shape.` in front"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\n\
                    import Geometry.Shape\n\
                    area = 1" );
               ]);
          test_case "a cycle" `Quick
            (fails_with
               "Geometry/Point.nite:2:8: this import closes a cycle: \
                `Geometry.Shape` imports `Geometry.Point` and `Geometry.Point` \
                imports `Geometry.Shape`"
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape\nmain = 1");
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (area)\n\
                    import Geometry.Point\n\
                    area = 1" );
                 ( "Geometry/Point.nite",
                   "module Geometry.Point exposing (origin)\n\
                    import Geometry.Shape\n\
                    origin = 0" );
               ]);
          test_case "a module twice" `Quick
            (fails_with "main.nite:2:8: `Geometry.Shape` is already imported"
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape\nimport Geometry.Shape\nmain = 1" );
                 geometry;
               ]);
          test_case "a module twice gets a hint" `Quick
            (hints
               ~related:("main.nite:1:8", "first imported here")
               "keep one import and list any unqualified names in a single \
                `exposing (…)`"
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape\nimport Geometry.Shape\nmain = 1" );
                 geometry;
               ]);
        ] );
      ( "names kept for the library",
        [
          test_case "a dotted standard module is embedded, not a local file"
            `Quick
            (loads [ "main.nite" ] "main.nite"
               [
                 ("main.nite", "import Json.Decode as Decode\nmain = 1");
                 ("Json/Decode.nite", "not source text");
               ]);
          test_case "other names under Json are kept too" `Quick
            (fails_with "main.nite:1:8: there is no module named `Json.Typed`"
               "main.nite"
               [ ("main.nite", "import Json.Typed\nmain = 1") ]);
          test_case "an import under a standard name" `Quick
            (fails_with "main.nite:1:8: there is no module named `List.Extra`"
               "main.nite"
               [
                 ("main.nite", "import List.Extra\nmain = 1");
                 ("List/Extra.nite", "module List.Extra exposing (a)\na = 1");
               ]);
          test_case "an import under a standard name gets a hint" `Quick
            (hints
               "the names that start with `List.` are kept for the standard \
                library, which has no such module; a module of a program needs \
                another name"
               "main.nite"
               [
                 ("main.nite", "import List.Extra\nmain = 1");
                 ("List/Extra.nite", "module List.Extra exposing (a)\na = 1");
               ]);
          test_case "the name of the module of pairs is kept" `Quick
            (fails_with "main.nite:1:8: there is no module named `Pair.Extra`"
               "main.nite"
               [ ("main.nite", "import Pair.Extra\nmain = 1") ]);
          test_case "a name that is not built yet is kept too" `Quick
            (fails_with "main.nite:1:8: there is no module named `Char.Extra`"
               "main.nite"
               [ ("main.nite", "import Char.Extra\nmain = 1") ]);
          test_case "an entry under a standard name" `Quick
            (fails_with
               "List/Extra.nite:1:8: `List` is the name of a standard module"
               "List/Extra.nite"
               [ ("List/Extra.nite", "module List.Extra exposing (a)\na = 1") ]);
          test_case "an entry under a standard name gets a hint" `Quick
            (hints
               "the names that start with `List.` are kept for the standard \
                library too; give the directory `List` another name"
               "List/Extra.nite"
               [ ("List/Extra.nite", "module List.Extra exposing (a)\na = 1") ]);
          test_case "a standard name further in is free" `Quick
            (loads
               [ "Geometry/List.nite=Geometry.List"; "main.nite" ]
               "main.nite"
               [
                 ("main.nite", "import Geometry.List\nmain = 1");
                 ( "Geometry/List.nite",
                   "module Geometry.List exposing (corners)\ncorners = 4" );
               ]);
        ] );
      ( "an entry in directories",
        [
          test_case "its name says where the program is" `Quick
            (loads
               [
                 "Geometry/Shape.nite=Geometry.Shape";
                 "Style.nite=Style";
                 "Geometry/Demo.nite=Geometry.Demo";
               ]
               "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Geometry.Shape\n\
                    import Style\n\
                    main = 1" );
                 geometry;
                 ("Style.nite", "module Style exposing (plain)\nplain = 1");
               ]);
          test_case "with directories above the program" `Quick
            (loads
               [
                 "src/Geometry/Shape.nite=Geometry.Shape";
                 "src/Geometry/Demo.nite=Geometry.Demo";
               ]
               ~directory:"src" "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Geometry.Shape\n\
                    main = 1" );
                 geometry;
               ]);
          test_case "typed with a dot in front" `Quick
            (loads
               [
                 "./Geometry/Shape.nite=Geometry.Shape";
                 "./Geometry/Demo.nite=Geometry.Demo";
               ]
               ~typed:"./Geometry/Demo.nite" "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Geometry.Shape\n\
                    main = 1" );
                 geometry;
               ]);
          test_case "under the name the directory lists" `Quick
            (loads
               [ "geometry/Demo.nite=Geometry.Demo" ]
               ~typed:"geometry/Demo.nite" "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\nmain = 1" );
               ]);
          test_case "a module beside it is not found by its last name" `Quick
            (fails_with
               "Geometry/Demo.nite:2:8: there is no module named `Shape`"
               "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Shape\n\
                    main = 1" );
                 geometry;
               ]);
          test_case "a module beside it gets a hint" `Quick
            (hints
               "it would be the file `Shape.nite`: the entry is the module \
                `Geometry.Demo`, so a module is looked for from the directory \
                that holds `Geometry`"
               "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Shape\n\
                    main = 1" );
                 geometry;
               ]);
          test_case "named without its directory" `Quick
            (fails_with
               "Demo.nite:1:8: this header names the module `Geometry.Demo`, \
                but the file is `Demo.nite`"
               "Demo.nite"
               [
                 ("Demo.nite", "module Geometry.Demo exposing (main)\nmain = 1");
               ]);
          test_case "named without its directory gets a hint" `Quick
            (hints
               "`Geometry.Demo` is the file `Geometry/Demo.nite` from the \
                directory that holds the program: give the command the file as \
                `Geometry/Demo.nite`, from that directory, or write `module \
                Demo`"
               "Demo.nite"
               [
                 ("Demo.nite", "module Geometry.Demo exposing (main)\nmain = 1");
               ]);
          test_case "in another directory" `Quick
            (fails_with
               "Shapes/Demo.nite:1:8: this header names the module \
                `Geometry.Demo`, but the file is `Shapes/Demo.nite`"
               "Shapes/Demo.nite"
               [
                 ( "Shapes/Demo.nite",
                   "module Geometry.Demo exposing (main)\nmain = 1" );
               ]);
          test_case "under another name" `Quick
            (fails_with
               "Geometry/Show.nite:1:8: this header names the module \
                `Geometry.Demo`, but the file is `Geometry/Show.nite`"
               "Geometry/Show.nite"
               [
                 ( "Geometry/Show.nite",
                   "module Geometry.Demo exposing (main)\nmain = 1" );
               ]);
          test_case "under another name gets a hint" `Quick
            (hints
               "a module has the name of its file, after the names of the \
                directories it is in: write `module Geometry.Show`, or move \
                the file to `Geometry/Demo.nite`"
               "Geometry/Show.nite"
               [
                 ( "Geometry/Show.nite",
                   "module Geometry.Demo exposing (main)\nmain = 1" );
               ]);
          test_case "under a name that is not a module's" `Quick
            (hints
               "a module has the name of its file, after the names of the \
                directories it is in: move the file to `Geometry/Demo.nite`"
               "Geometry/demo.nite"
               [
                 ( "Geometry/demo.nite",
                   "module Geometry.Demo exposing (main)\nmain = 1" );
               ]);
          test_case "a plain name leaves the program where the entry is" `Quick
            (loads
               [ "Geometry/Shape.nite=Shape"; "Geometry/Demo.nite=Demo" ]
               "Geometry/Demo.nite"
               [
                 ( "Geometry/Demo.nite",
                   "module Demo exposing (main)\nimport Shape\nmain = 1" );
                 ( "Geometry/Shape.nite",
                   "module Shape exposing (area)\narea = 1" );
               ]);
        ] );
      ( "another name for a module",
        [
          test_case "an import can give one" `Quick test_other_names_are_kept;
          test_case "a module in a directory under its last name" `Quick
            (loads
               [ "Geometry/Shape.nite=Geometry.Shape"; "main.nite" ]
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape exposing (area)\nmain = 1" );
                 geometry;
               ]);
          test_case "two files can give a module two names" `Quick
            (loads
               [ "Shape.nite=Shape"; "Style.nite=Style"; "main.nite" ]
               "main.nite"
               [
                 ("main.nite", "import Shape as S\nimport Style\nmain = 1");
                 ( "Style.nite",
                   "module Style exposing (plain)\n\
                    import Shape as Form\n\
                    plain = 1" );
                 shape;
               ]);
          test_case "a standard module that is not a default one" `Quick
            (loads [ "main.nite" ] ~library:bools "main.nite"
               [ ("main.nite", "import Bool as B\nmain = 1") ]);
          test_case "the name the module has" `Quick
            (fails_with
               "main.nite:1:17: `Shape` is the name of the module already"
               "main.nite"
               [ ("main.nite", "import Shape as Shape\nmain = 1"); shape ]);
          test_case "the name the module has gets a hint" `Quick
            (hints "leave `as Shape` out" "main.nite"
               [ ("main.nite", "import Shape as Shape\nmain = 1"); shape ]);
          test_case "the name of a standard module" `Quick
            (fails_with
               "main.nite:1:17: `List` is the name of a standard module"
               "main.nite"
               [ ("main.nite", "import Shape as List\nmain = 1"); shape ]);
          test_case "the name of a standard module gets a hint" `Quick
            (hints
               "the names of the standard modules are reserved; choose another \
                name after `as`"
               "main.nite"
               [ ("main.nite", "import Shape as List\nmain = 1"); shape ]);
          test_case "the name of a standard module that is not built" `Quick
            (fails_with
               "main.nite:1:17: `Char` is the name of a standard module"
               "main.nite"
               [ ("main.nite", "import Shape as Char\nmain = 1"); shape ]);
          test_case "a name that another import gave" `Quick
            (fails_with
               "main.nite:2:25: `Shape` is already the name of another module"
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape\n\
                    import Drawing.Shape as Shape\n\
                    main = 1" );
                 geometry;
                 ( "Drawing/Shape.nite",
                   "module Drawing.Shape exposing (pen)\npen = 1" );
               ]);
          test_case "a name that another import gave gets a hint" `Quick
            (hints
               ~related:("main.nite:1:26", "alias for `Geometry.Shape`")
               "choose another name after `as`" "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape\n\
                    import Drawing.Shape as Shape\n\
                    main = 1" );
                 geometry;
                 ( "Drawing/Shape.nite",
                   "module Drawing.Shape exposing (pen)\npen = 1" );
               ]);
          test_case "a module twice under two names" `Quick
            (fails_with "main.nite:2:8: `Shape` is already imported" "main.nite"
               [
                 ("main.nite", "import Shape as S\nimport Shape as T\nmain = 1");
                 shape;
               ]);
          test_case "the name of a module the file imports" `Quick
            (fails_with
               "main.nite:2:26: `Shape` is the name of a module of this program"
               "main.nite"
               [
                 ( "main.nite",
                   "import Shape\nimport Geometry.Shape as Shape\nmain = 1" );
                 shape;
                 geometry;
               ]);
          test_case "the name of a module the file imports later" `Quick
            (fails_with
               "main.nite:1:26: `Shape` is the name of a module of this program"
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape\nimport Shape\nmain = 1" );
                 shape;
                 geometry;
               ]);
          test_case "the name of a module another file imports" `Quick
            (fails_with
               "main.nite:1:26: `Shape` is the name of a module of this program"
               "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape\nimport Style\nmain = 1" );
                 ( "Style.nite",
                   "module Style exposing (plain)\nimport Shape\nplain = 1" );
                 shape;
                 geometry;
               ]);
          test_case "the name of a module of the program gets a hint" `Quick
            (hints
               ~related:("src/Shape.nite:1:8", "module declared here")
               "choose another name after `as`, even if this file does not \
                import that module"
               ~directory:"src" "main.nite"
               [
                 ( "main.nite",
                   "import Geometry.Shape as Shape\nimport Style\nmain = 1" );
                 ( "Style.nite",
                   "module Style exposing (plain)\nimport Shape\nplain = 1" );
                 shape;
                 geometry;
               ]);
          test_case "the name of the file itself" `Quick
            (fails_with
               "Shape.nite:2:26: `Shape` is the name of a module of this \
                program"
               "Shape.nite"
               [
                 ( "Shape.nite",
                   "module Shape exposing (area)\n\
                    import Geometry.Shape as Shape\n\
                    area = 1" );
                 geometry;
               ]);
          test_case "a file that is not part of the program does not count"
            `Quick
            (loads
               [ "Geometry/Shape.nite=Geometry.Shape"; "main.nite" ]
               "main.nite"
               [
                 ("main.nite", "import Geometry.Shape as Shape\nmain = 1");
                 shape;
                 geometry;
               ]);
        ] );
      ( "files that cannot be read",
        [
          test_case "a file that cannot be read has no hint" `Quick
            (has_no_hint "main.nite"
               [
                 ("main.nite", "import Shape\nmain = 1");
                 ("Shape.nite", "<unreadable>");
               ]);
        ] );
    ]
