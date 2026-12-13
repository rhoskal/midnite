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
             if file.standard then None else Some (described file))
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

let hints expected ?directory ?typed ?library entry texts () =
  match load ?directory ?typed ?library entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic ->
      check (option string) entry (Some expected) diagnostic.hint

let has_no_hint ?directory ?library entry texts () =
  match load ?directory ?library entry texts with
  | Ok _ -> fail ("expected an error for " ^ entry)
  | Error diagnostic -> check (option string) entry None diagnostic.hint

let shape = ("Shape.mn", "module Shape exposing (area)\narea = 1")

(* A library whose one module is not imported by default. *)
let characters =
  [
    ("Char", "module Char exposing (code)\nforeign fun code(c : String) : Int");
  ]

(* A library whose one module imports [name]. *)
let needing name =
  [ ("Char", Printf.sprintf "module Char exposing (a)\nimport %s\na = 1" name) ]

let loaded ?library entry texts =
  match load ?library entry texts with
  | Error diagnostic -> fail diagnostic.message
  | Ok loaded -> loaded

let test_library_comes_first () =
  check (list string) "files"
    [
      "midnite/Int.mn=Int";
      "midnite/Float.mn=Float";
      "midnite/String.mn=String";
      "midnite/Option.mn=Option";
      "midnite/List.mn=List";
      "midnite/Result.mn=Result";
      "Shape.mn=Shape";
      "main.mn";
    ]
    (List.map described
       (loaded "main.mn" [ ("main.mn", "import Shape\nmain = 1"); shape ]));
  check (list bool) "which are the library's"
    [ true; true; true; true; true; true; false; false ]
    (List.map
       (fun (file : Loader.file) -> file.standard)
       (loaded "main.mn" [ ("main.mn", "import Shape\nmain = 1"); shape ]))

(* An import as the tests write it: the module, what it lists, and a star in
   front where the file did not write it. *)
let imported (import : Ast.import) =
  Printf.sprintf "%s%s%s"
    (if import.by_default then "*" else "")
    import.module_name.node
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
    loaded "main.mn"
      [
        ( "main.mn",
          "import Shape\nimport Float exposing (round, floor)\nmain = 1" );
        shape;
      ]
  in
  check (list string) "a script"
    [
      "*Int";
      "*Float";
      "*String";
      "*List";
      "*Option (Option(..))";
      "*Result (Result(..))";
      "Shape";
      "Float (round, floor)";
    ]
    (imports_of "main.mn" files);
  check (list string) "a module"
    [
      "*Int";
      "*Float";
      "*String";
      "*List";
      "*Option (Option(..))";
      "*Result (Result(..))";
    ]
    (imports_of "Shape.mn" files)

let test_library_files_import_what_they_say () =
  let files = loaded "main.mn" [ ("main.mn", "main = 1") ] in
  List.iter
    (fun (file : Loader.file) ->
      if file.standard then
        check (list string) file.path
          (if file.name = Some "List" then [ "Option (Option(..))" ] else [])
          (imports_of file.path files))
    files

let test_library_is_not_read () =
  let reads = ref [] in
  let texts =
    [
      ("main.mn", "import Float exposing (round)\nmain = 1");
      ("Float.mn", "this is not Midnite");
      ("Option.mn", "neither is this");
    ]
  in
  (match load ~reads "main.mn" texts with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message);
  check (list string) "reads" [] !reads

let test_partial_library () =
  let library =
    [ ("Option", "module Option exposing (Option(..))\ntype Option(a) = None") ]
  in
  check (list string) "imports" [ "*Option (Option(..))" ]
    (imports_of "main.mn"
       (loaded ~library "main.mn" [ ("main.mn", "main = 1") ]))

let test_library_files_import_each_other () =
  let library =
    [
      ("Char", "module Char exposing (a)\nimport Unit\na = 1");
      ("Unit", "module Unit exposing (Unit(..))\ntype Unit = Unit");
    ]
  in
  check (list string) "files"
    [ "midnite/Unit.mn=Unit"; "midnite/Char.mn=Char"; "main.mn" ]
    (List.map described
       (loaded ~library "main.mn" [ ("main.mn", "import Char\nmain = 1") ]))

let test_standard_source () =
  let library = Standard_library.modules in
  check (option string) "a module of the library"
    (Some (List.assoc "Option" library))
    (Loader.standard_source ~library "midnite/Option.mn");
  check (option string) "a file of a program" None
    (Loader.standard_source ~library "Option.mn")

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
  let foreign name =
    let file =
      List.find
        (fun (file : Loader.file) -> file.standard && file.name = Some name)
        (loaded "main.mn" [ ("main.mn", "main = 1") ])
    in
    List.map
      (fun (foreign : Ast.foreign_decl) -> foreign.name.node)
      file.program.foreign
  in
  check (list string) "Int" [ "to_float"; "to_string" ] (foreign "Int");
  check (list string) "Float"
    [ "round"; "floor"; "ceiling"; "truncate"; "to_string" ]
    (foreign "Float");
  check (list string) "String"
    [ "contains"; "starts_with"; "ends_with" ]
    (foreign "String");
  check (list string) "List" [] (foreign "List");
  check (list string) "Option" [] (foreign "Option")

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
  match
    Result.map
      (List.filter (fun (file : Loader.file) -> not file.standard))
      (load "main.mn" [ ("main.mn", "import Shape\nmain = 1"); shape ])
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
          test_case "a standard module that is not there yet" `Quick
            (fails_with "main.mn:1:8: the module `Char` does not exist yet"
               "main.mn"
               [ ("main.mn", "import Char\nmain = 1") ]);
          test_case "a standard module that is not there yet gets a hint" `Quick
            (hints
               "the name is kept for the standard library, which has no such \
                module yet; a module of a program needs another name"
               "main.mn"
               [ ("main.mn", "import Char exposing (Char)\nmain = 1") ]);
          test_case "a standard module that a file is named after" `Quick
            (fails_with "main.mn:1:8: the module `Unit` does not exist yet"
               "main.mn"
               [
                 ("main.mn", "import Unit\nmain = 1");
                 ("Unit.mn", "module Unit exposing (ok)\nok = 1");
               ]);
        ] );
      ( "the standard library",
        [
          test_case "its modules come first" `Quick test_library_comes_first;
          test_case "a file of a program imports some of it by default" `Quick
            test_default_imports;
          test_case "a file of the library imports what it says" `Quick
            test_library_files_import_what_they_say;
          test_case "a module of it is not looked for in the directory" `Quick
            test_library_is_not_read;
          test_case "a library can be without a default module" `Quick
            test_partial_library;
          test_case "a module of it that is not a default is imported" `Quick
            (loads [ "main.mn" ] ~library:characters "main.mn"
               [ ("main.mn", "import Char\nmain = 1") ]);
          test_case "a file named like a module of it can be the entry" `Quick
            (loads [ "Float.mn" ] "Float.mn" [ ("Float.mn", "main = 1") ]);
          test_case "a module of it is not the file of that name" `Quick
            (fails_with "Float.mn:1:8: `Float` is the name of a standard module"
               "Float.mn"
               [ ("Float.mn", "module Float exposing (main)\nmain = 1") ]);
          test_case "its files import each other" `Quick
            test_library_files_import_each_other;
          test_case "its files import nothing else" `Quick
            (fails_with ~library:(needing "Shape")
               "midnite/Char.mn:2:8: there is no module named `Shape`" "main.mn"
               [ ("main.mn", "import Char\nmain = 1"); shape ]);
          test_case "its files import nothing else, with a hint" `Quick
            (hints ~library:(needing "Shape")
               "a file of the standard library imports modules of the standard \
                library only"
               "main.mn"
               [ ("main.mn", "import Char\nmain = 1"); shape ]);
          test_case "its files cannot import each other in a cycle" `Quick
            (fails_with
               ~library:
                 [
                   ("Char", "module Char exposing (a)\nimport Unit\na = 1");
                   ("Unit", "module Unit exposing (b)\nimport Char\nb = 1");
                 ]
               "midnite/Unit.mn:2:8: this import closes a cycle: `Char` \
                imports `Unit` and `Unit` imports `Char`"
               "main.mn"
               [ ("main.mn", "import Char\nmain = 1") ]);
          test_case "its text is found by the path of a diagnostic" `Quick
            test_standard_source;
          test_case "its modules have the reserved names" `Quick
            test_library_names;
        ] );
      ( "imports of a default module",
        [
          test_case "one that lists a name adds to the default" `Quick
            (loads [ "main.mn" ] "main.mn"
               [ ("main.mn", "import Float exposing (round)\nmain = 1") ]);
          test_case "one that lists nothing" `Quick
            (fails_with "main.mn:1:8: `Float` is imported in every file"
               "main.mn"
               [ ("main.mn", "import Float\nmain = 1") ]);
          test_case "one that lists nothing gets a hint" `Quick
            (hints
               "leave this line out; to use a name of `Float` without the \
                module in front, list it, as in `import Float exposing \
                (round)`"
               "main.mn"
               [ ("main.mn", "import Float\nmain = 1") ]);
          test_case "one of a module that has no functions" `Quick
            (hints "leave this line out" "main.mn"
               [ ("main.mn", "import Option\nmain = 1") ]);
          test_case "one that lists what every file has" `Quick
            (fails_with "main.mn:1:25: `Option(..)` is imported in every file"
               "main.mn"
               [ ("main.mn", "import Option exposing (Option(..))\nmain = 1") ]);
          test_case "one that lists what every file has gets a hint" `Quick
            (hints "leave this line out" "main.mn"
               [ ("main.mn", "import Option exposing (Option(..))\nmain = 1") ]);
          test_case "one that lists it among other names" `Quick
            (fails_with "main.mn:1:30: `Result(..)` is imported in every file"
               "main.mn"
               [
                 ( "main.mn",
                   "import Result exposing (map, Result(..))\nmain = 1" );
               ]);
          test_case "one that lists it among other names gets a hint" `Quick
            (hints "leave it out of this list" "main.mn"
               [
                 ( "main.mn",
                   "import Result exposing (map, Result(..))\nmain = 1" );
               ]);
          test_case "one that lists a type without its constructors" `Quick
            (fails_with "main.mn:1:25: `Option(..)` is imported in every file"
               "main.mn"
               [ ("main.mn", "import Option exposing (Option)\nmain = 1") ]);
          test_case "an import cannot take constructors away" `Quick
            (hints
               "leave this line out; an import adds names, and cannot take the \
                constructors of `Option` away"
               "main.mn"
               [ ("main.mn", "import Option exposing (Option)\nmain = 1") ]);
          test_case "nor can one that lists other names too" `Quick
            (hints
               "leave it out of this list; an import adds names, and cannot \
                take the constructors of `Option` away"
               "main.mn"
               [ ("main.mn", "import Option exposing (Option, map)\nmain = 1") ]);
          test_case "a default module is imported once by hand" `Quick
            (fails_with "main.mn:2:8: `Float` is already imported" "main.mn"
               [
                 ( "main.mn",
                   "import Float exposing (round)\n\
                    import Float exposing (floor)\n\
                    main = 1" );
               ]);
          test_case "another name for a default module is not built" `Quick
            (fails_with
               "main.mn:1:17: another name for a module is not built yet"
               "main.mn"
               [ ("main.mn", "import Float as F\nmain = 1") ]);
          test_case "another name for a default module gets a hint" `Quick
            (hints
               "leave this line out, and write `Float.name` for a name of the \
                module: every file has `Float` without an import"
               "main.mn"
               [ ("main.mn", "import Float as F\nmain = 1") ]);
        ] );
      ( "foreign functions",
        [
          test_case "one in a program" `Quick
            (fails_with
               "main.mn:1:1: only the standard library can declare a foreign \
                function"
               "main.mn"
               [ ("main.mn", "foreign fun sqrt(x : Float) : Float\nmain = 1") ]);
          test_case "one in a program gets a hint" `Quick
            (hints
               "a foreign function is one that each backend of the compiler \
                supplies; define `sqrt` in Midnite, with `fun sqrt(…) = …`"
               "main.mn"
               [ ("main.mn", "foreign fun sqrt(x : Float) : Float\nmain = 1") ]);
          test_case "one in a module of a program" `Quick
            (fails_with
               "Shape.mn:3:1: only the standard library can declare a foreign \
                function"
               "main.mn"
               [
                 ("main.mn", "import Shape\nmain = 1");
                 ( "Shape.mn",
                   "module Shape exposing (area)\n\
                    area = 1\n\
                    foreign fun sqrt(x : Float) : Float" );
               ]);
          test_case "the library declares them" `Quick
            test_library_declares_foreign_functions;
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
