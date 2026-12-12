open Alcotest
open Frontend

(* A directory held in memory: the names of its files and their text. [reads]
   collects the paths that the loader asks for. *)
let files_in ?(reads = ref []) directory (texts : (string * string) list) :
    Loader.files =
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
    list = (fun asked -> if asked = directory then List.map fst texts else []);
  }

(* The program whose entry is the file [entry] of [texts], which are the files
   of one directory. *)
let load ?reads ?(directory = ".") ?typed entry texts =
  let path =
    match typed with
    | Some typed -> typed
    | None -> if directory = "." then entry else Filename.concat directory entry
  in
  Loader.load
    ~files:(files_in ?reads directory texts)
    ~path ~source:(List.assoc entry texts)

(* The files of a program in the order they are loaded: "path" for a script and
   "path=Name" for a module. *)
let loads expected ?directory ?typed entry texts () =
  match load ?directory ?typed entry texts with
  | Error diagnostic -> fail diagnostic.message
  | Ok loaded ->
      check (list string) entry expected
        (List.map
           (fun (file : Loader.file) ->
             match file.name with
             | None -> file.path
             | Some name -> file.path ^ "=" ^ name)
           loaded)

(* The diagnostic for a program: "file:line:column: message". *)
let fails_with expected ?directory ?typed entry texts () =
  match load ?directory ?typed entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic ->
      check string entry expected
        (Printf.sprintf "%s:%d:%d: %s" diagnostic.location.filename
           diagnostic.location.position.line diagnostic.location.position.column
           diagnostic.message)

let hints expected ?directory ?typed entry texts () =
  match load ?directory ?typed entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic ->
      check (option string) entry (Some expected) diagnostic.hint

let has_no_hint ?directory entry texts () =
  match load ?directory entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic -> check (option string) entry None diagnostic.hint

let shape = ("Shape.mn", "module Shape exposing (area)\narea = 1")

let test_only_what_is_reached_is_read () =
  let reads = ref [] in
  let texts =
    [
      ("main.mn", "import Shape\nimport Style\nmain = 1");
      shape;
      ("Style.mn", "module Style exposing (bold)\nimport Shape\nbold = 1");
      ("Broken.mn", "module Broken exposing (\n");
    ]
  in
  (match load ~reads "main.mn" texts with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message);
  (* The entry is handed over, and a module is read once however many files
     import it. *)
  check (list string) "reads" [ "Shape.mn"; "Style.mn" ] (List.rev !reads)

let test_programs_are_kept () =
  match load "main.mn" [ ("main.mn", "import Shape\nmain = 1"); shape ] with
  | Ok [ shape; main ] ->
      check (option string) "the module" (Some "Shape") shape.name;
      check int "its declarations" 1 (List.length shape.program.declarations);
      check bool "its header" true (Option.is_some shape.program.header);
      check (option string) "the script" None main.name;
      check int "its imports" 1 (List.length main.program.imports)
  | Ok _ -> fail "expected two files"
  | Error diagnostic -> fail diagnostic.message

let () =
  run "Loader tests"
    [
      ( "programs",
        [
          test_case "a script" `Quick
            (loads [ "main.mn" ] "main.mn" [ ("main.mn", "main = 1") ]);
          test_case "a module" `Quick
            (loads [ "Shape.mn=Shape" ] "Shape.mn" [ shape ]);
          test_case "a module comes before the file that imports it" `Quick
            (loads
               [ "Shape.mn=Shape"; "main.mn" ]
               "main.mn"
               [ ("main.mn", "import Shape\nmain = 1"); shape ]);
          test_case "imports are followed in order, depth first" `Quick
            (loads
               [ "D.mn=D"; "B.mn=B"; "C.mn=C"; "A.mn=A"; "E.mn=E"; "main.mn" ]
               "main.mn"
               [
                 ("main.mn", "import A\nimport E\nmain = 1");
                 ("A.mn", "module A exposing (a)\nimport B\nimport C\na = 1");
                 ("B.mn", "module B exposing (b)\nimport D\nb = 1");
                 ("C.mn", "module C exposing (c)\nimport D\nc = 1");
                 ("D.mn", "module D exposing (d)\nd = 1");
                 ("E.mn", "module E exposing (e)\nimport C\ne = 1");
               ]);
          test_case "a module that two files import is loaded once" `Quick
            (loads
               [ "Shape.mn=Shape"; "Style.mn=Style"; "App.mn=App" ]
               "App.mn"
               [
                 ( "App.mn",
                   "module App exposing (main)\n\
                    import Style\n\
                    import Shape\n\
                    main = 1" );
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
                 shape;
               ]);
          test_case "a file that nothing imports is not read" `Quick
            (loads
               [ "Shape.mn=Shape"; "main.mn" ]
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 shape;
                 ("Broken.mn", "module Broken exposing (");
                 ("Other.mn", "module Wrong exposing (a)");
               ]);
          test_case "modules are beside the entry" `Quick
            (loads
               [ "src/Shape.mn=Shape"; "src/main.mn" ]
               ~directory:"src" "main.mn"
               [ ("main.mn", "import Shape\nmain = 1"); shape ]);
          test_case "a path is written the way the entry's was" `Quick
            (loads
               [ "./Shape.mn=Shape"; "./main.mn" ]
               ~typed:"./main.mn" "main.mn"
               [ ("main.mn", "import Shape\nmain = 1"); shape ]);
          test_case "the entry under the name the directory lists" `Quick
            (loads [ "app.mn=App" ] ~typed:"app.mn" "App.mn"
               [ ("App.mn", "module App exposing (main)\nmain = 1") ]);
          test_case "a script can have any name" `Quick
            (loads [ "List.mn" ] "List.mn" [ ("List.mn", "main = 1") ]);
          test_case "only what is reached is read" `Quick
            test_only_what_is_reached_is_read;
          test_case "the parsed files are kept" `Quick test_programs_are_kept;
        ] );
      ( "modules that are not found",
        [
          test_case "no such file" `Quick
            (fails_with "main.mn:1:8: there is no module named `Shape`"
               "main.mn"
               [ ("main.mn", "import Shape\nmain = 1") ]);
          test_case "no such file gets a hint" `Quick
            (hints
               "it would be the file `Shape.mn`: a module is looked for in the \
                directory of the file that the command names"
               "main.mn"
               [ ("main.mn", "import Shape\nmain = 1") ]);
          test_case "the hint names the directory" `Quick
            (hints
               "it would be the file `src/Shape.mn`: a module is looked for in \
                the directory of the file that the command names"
               ~directory:"src" "main.mn"
               [ ("main.mn", "import Shape\nmain = 1") ]);
          test_case "an import of a module that another file wants" `Quick
            (fails_with "Style.mn:2:8: there is no module named `Shape`"
               "main.mn"
               [
                 ("main.mn", "import Style\nmain = 1");
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a file whose name differs in case" `Quick
            (fails_with "main.mn:1:8: there is no module named `Shape`"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("shape.mn", "module Shape exposing (area)\narea = 1");
               ]);
          test_case "a file whose name differs in case gets a hint" `Quick
            (hints
               "there is a file `src/shape.mn`, but a module has the name of \
                its file letter for letter: rename the file to `Shape.mn`"
               ~directory:"src" "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("shape.mn", "module Shape exposing (area)\narea = 1");
               ]);
          test_case "a file that cannot be read" `Quick
            (fails_with
               "main.mn:1:8: could not read the module `Shape`: Permission \
                denied"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("Shape.mn", "<unreadable>");
               ]);
          test_case "the first import that fails is the one reported" `Quick
            (fails_with "A.mn:2:8: there is no module named `Missing`" "main.mn"
               [
                 ("main.mn", "import A\nimport AlsoMissing\nmain = 1");
                 ("A.mn", "module A exposing (a)\nimport Missing\na = 1");
               ]);
        ] );
      ( "headers",
        [
          test_case "an imported file without one" `Quick
            (fails_with
               "main.mn:1:8: `Shape.mn` has no header, so it cannot be imported"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1"); ("Shape.mn", "area = 1");
               ]);
          test_case "an imported file without one gets a hint" `Quick
            (hints
               "a file that others import starts with what it exposes: add \
                `module Shape exposing (…)` as its first line"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1"); ("Shape.mn", "area = 1");
               ]);
          test_case "the file is named with its directory" `Quick
            (fails_with
               "src/main.mn:1:8: `src/Shape.mn` has no header, so it cannot be \
                imported"
               ~directory:"src" "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1"); ("Shape.mn", "area = 1");
               ]);
          test_case "a script that a module imports back" `Quick
            (fails_with
               "Shape.mn:2:8: `Report.mn` has no header, so it cannot be \
                imported"
               "Report.mn"
               [
                 ("Report.mn", "import Shape\nmain = 1");
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Report\narea = 1" );
               ]);
          test_case "another name than the file's" `Quick
            (fails_with
               "Shape.mn:1:8: this header names the module `Shapes`, but the \
                file is `Shape.mn`"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("Shape.mn", "module Shapes exposing (area)\narea = 1");
               ]);
          test_case "another name than the file's gets a hint" `Quick
            (hints
               "a module has the name of its file: write `module Shape`, or \
                rename the file to `Shapes.mn`"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("Shape.mn", "module Shapes exposing (area)\narea = 1");
               ]);
          test_case "another name than the entry's" `Quick
            (fails_with
               "App.mn:1:8: this header names the module `Main`, but the file \
                is `App.mn`"
               "App.mn"
               [ ("App.mn", "module Main exposing (main)\nmain = 1") ]);
          test_case "a file whose name is not capitalised" `Quick
            (fails_with
               "app.mn:1:8: this header names the module `App`, but the file \
                is `app.mn`"
               "app.mn"
               [ ("app.mn", "module App exposing (main)\nmain = 1") ]);
          test_case "a file whose name is not capitalised gets a hint" `Quick
            (hints
               "a module has the name of its file: rename the file to `App.mn`"
               "app.mn"
               [ ("app.mn", "module App exposing (main)\nmain = 1") ]);
          test_case "the name of a standard module" `Quick
            (fails_with "List.mn:1:8: `List` is the name of a standard module"
               "List.mn"
               [ ("List.mn", "module List exposing (map)\nmap = 1") ]);
          test_case "the name of a standard module gets a hint" `Quick
            (hints
               "a program cannot have a module with the name of a standard \
                one; give the module and its file another name"
               "Option.mn"
               [ ("Option.mn", "module Option exposing (map)\nmap = 1") ]);
          test_case "a syntax error in a module" `Quick
            (fails_with
               "Shape.mn:2:8: expected an expression, but found the end of the \
                file"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("Shape.mn", "module Shape exposing (area)\narea = ");
               ]);
          test_case "a syntax error comes before a later import" `Quick
            (fails_with
               "Shape.mn:2:8: expected an expression, but found the end of the \
                file"
               "main.mn"
               [
                 ("main.mn", "import Shape\nimport Missing\nmain = 1");
                 ("Shape.mn", "module Shape exposing (area)\narea = ");
               ]);
          test_case "a syntax error in the entry comes before its imports"
            `Quick
            (fails_with
               "main.mn:2:8: expected an expression, but found the end of the \
                file"
               "main.mn"
               [ ("main.mn", "import Missing\nmain = ") ]);
        ] );
      ( "imports",
        [
          test_case "a cycle of two" `Quick
            (fails_with
               "Style.mn:2:8: this import closes a cycle: `Shape` imports \
                `Style` and `Style` imports `Shape`"
               "Shape.mn"
               [
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a cycle of three" `Quick
            (fails_with
               "Style.mn:2:8: this import closes a cycle: `App` imports \
                `Shape`, `Shape` imports `Style` and `Style` imports `App`"
               "App.mn"
               [
                 ("App.mn", "module App exposing (main)\nimport Shape\nmain = 1");
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport App\nbold = 1" );
               ]);
          test_case "a cycle that the entry is not part of" `Quick
            (fails_with
               "Style.mn:2:8: this import closes a cycle: `Shape` imports \
                `Style` and `Style` imports `Shape`"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a cycle gets a hint" `Quick
            (hints
               "modules cannot import each other: declare what needs each \
                other in one module, or move what both need into a module that \
                both import"
               "Shape.mn"
               [
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Style\narea = 1" );
                 ( "Style.mn",
                   "module Style exposing (bold)\nimport Shape\nbold = 1" );
               ]);
          test_case "a module that imports itself" `Quick
            (fails_with "Shape.mn:2:8: a file cannot import itself" "Shape.mn"
               [
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Shape\narea = 1" );
               ]);
          test_case "a module that imports itself gets a hint" `Quick
            (hints
               "this file is `Shape.mn`; a file uses its own names without an \
                import, and without `Shape.` in front"
               "Shape.mn"
               [
                 ( "Shape.mn",
                   "module Shape exposing (area)\nimport Shape\narea = 1" );
               ]);
          test_case "a script that imports itself" `Quick
            (fails_with "Report.mn:1:8: a file cannot import itself" "Report.mn"
               [ ("Report.mn", "import Report\nmain = 1") ]);
          test_case "a module imported twice" `Quick
            (fails_with "main.mn:3:8: `Shape` is already imported" "main.mn"
               [
                 ( "main.mn",
                   "import Shape\n\
                    import Style\n\
                    import Shape exposing (area)\n\
                    main = 1" );
                 shape;
                 ("Style.mn", "module Style exposing (bold)\nbold = 1");
               ]);
          test_case "a module imported twice gets a hint" `Quick
            (hints
               "`Shape` is also imported on line 1, and a file imports a \
                module once; one `exposing (…)` lists every name to use \
                without `Shape.` in front"
               "main.mn"
               [
                 ( "main.mn",
                   "import Shape\nimport Shape exposing (area)\nmain = 1" );
                 shape;
               ]);
          test_case "a standard module" `Quick
            (fails_with "main.mn:1:8: the module `List` does not exist yet"
               "main.mn"
               [ ("main.mn", "import List\nmain = 1") ]);
          test_case "a standard module gets a hint" `Quick
            (hints
               "the name is kept for the standard library, which is not built; \
                a module of a program needs another name"
               "main.mn"
               [ ("main.mn", "import Option exposing (Option(..))\nmain = 1") ]);
          test_case "a standard module that a file is named after" `Quick
            (fails_with "main.mn:1:8: the module `Result` does not exist yet"
               "main.mn"
               [
                 ("main.mn", "import Result\nmain = 1");
                 ("Result.mn", "module Result exposing (ok)\nok = 1");
               ]);
        ] );
      ( "not built yet",
        [
          test_case "an import with a dotted name" `Quick
            (fails_with "main.mn:1:8: modules in directories are not built yet"
               "main.mn"
               [ ("main.mn", "import Geometry.Shape\nmain = 1") ]);
          test_case "an import with a dotted name gets a hint" `Quick
            (hints
               "`Geometry.Shape` would be the file `Geometry/Shape.mn`; for \
                now every module of a program is a file in the directory of \
                the one the command names, and its name has no dots"
               "main.mn"
               [ ("main.mn", "import Geometry.Shape\nmain = 1") ]);
          test_case "a header with a dotted name" `Quick
            (fails_with "Shape.mn:1:8: modules in directories are not built yet"
               "Shape.mn"
               [
                 ("Shape.mn", "module Geometry.Shape exposing (area)\narea = 1");
               ]);
          test_case "another name for a module" `Quick
            (fails_with
               "main.mn:1:17: another name for a module is not built yet"
               "main.mn"
               [ ("main.mn", "import Shape as S\nmain = 1"); shape ]);
          test_case "another name for a module gets a hint" `Quick
            (hints
               "leave `as S` out, and write `Shape.name` for a name of the \
                module"
               "main.mn"
               [ ("main.mn", "import Shape as S\nmain = 1"); shape ]);
          test_case "a file that cannot be read has no hint" `Quick
            (has_no_hint "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ("Shape.mn", "<unreadable>");
               ]);
        ] );
    ]
