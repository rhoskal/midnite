open Common

type files = {
  read : string -> (string, string) result;
  list : string -> string list;
  workspace : workspace option;
}

and workspace = { locate : string -> string option; files : files }

let empty =
  {
    read = (fun _ -> Error "No such file or directory");
    list = (fun _ -> []);
    workspace = None;
  }

let map_files ?(locate = Fun.id) f files =
  let workspace =
    Option.map
      (fun w -> { locate = locate w.locate; files = f w.files })
      files.workspace
  in
  { (f files) with workspace }

type origin = Standard | Application | Test

type file = {
  path : string;
  name : Module_id.t option;
  origin : origin;
  package : Workspace.t option;
  program : Ast.program;
}

let extension = ".nite"
let suite_suffix = "Test" ^ extension

let is_suite file =
  file.origin = Test && Filename.check_suffix file.path suite_suffix

(* Only module directories can come between the root and the entry. In
   particular a project stored somewhere below a test fixture directory
   doesn't become a test client of the enclosing project. *)
let rec tree directory =
  match Filename.basename directory with
  | "test" -> Some (Test, directory)
  | "src" -> Some (Application, directory)
  | name when name <> "" && name.[0] >= 'A' && name.[0] <= 'Z' ->
      tree (Filename.dirname directory)
  | _ -> None

let reserved =
  [
    "Int";
    "Float";
    "String";
    "Bool";
    "List";
    "Char";
    "Bytes";
    "Option";
    "Result";
    "Pair";
    "Unit";
    "Bitwise";
    "Cli";
    "Clock";
    "Console";
    "Date";
    "Env";
    "File";
    "Function";
    "Http";
    "Http.Server";
    "Json";
    "Json.Decode";
    "Map";
    "Order";
    "Set";
    "Task";
    "Test";
    "Time";
    "TimeZone";
    "Timestamp";
    "Tzdb";
  ]

let target package origin name =
  match package with
  | None -> None
  | Some package -> Workspace.resolve package ~test:(origin = Test) name

let import_name (file : file) name =
  if List.mem name reserved then Module_id.make name
  else
    match target file.package file.origin name with
    | Some (supplier, original) -> Workspace.identity (Some supplier) original
    | None -> Workspace.identity file.package name

let defaults =
  [
    ("Int", []);
    ("Float", []);
    ("String", []);
    ("Char", []);
    ("Bytes", []);
    ("List", []);
    ("Option", [ "Option" ]);
    ("Result", [ "Result" ]);
    ("Pair", [ "Pair" ]);
    ("Unit", [ "Unit" ]);
  ]

let standard_directory = "midnite"
let standard_path name = standard_directory ^ "/" ^ name ^ extension

(* The names between the dots of a module's name. *)
let parts name = String.split_on_char '.' name
let module_path name = String.concat "/" (parts name) ^ extension

let standard_source ~library path =
  List.find_map
    (fun (name, source) ->
      if standard_path name = path then Some source else None)
    library

(* A file that is being loaded: its imports are not all followed yet. [stem]
   is the name of the file without its extension, which is what an import
   would have to say to reach it. A file of the standard library and a file of
   the program can have one name, and neither is ever taken for the other. *)
type entered = {
  stem : string;
  is_script : bool;
  origin : origin;
  package : Workspace.t option;
  path : string;
}

(* [first, second and third]. *)
let listed = function
  | [] -> ""
  | [ only ] -> only
  | parts ->
      let rec split = function
        | [ last ] -> ([], last)
        | first :: rest ->
            let front, last = split rest in
            (first :: front, last)
        | [] -> assert false
      in
      let front, last = split parts in
      String.concat ", " front ^ " and " ^ last

(* Whether a file with the name [stem] can be a module, which has a
   capitalised name. *)
let is_module_name stem = stem <> "" && String.capitalize_ascii stem = stem

(* How to make a header agree with its file. In the standard library a dot
   belongs to the filename; elsewhere it stands for a directory. *)
let header_hint ~standard ~stem name =
  if standard then
    Printf.sprintf
      "write `module %s`: a standard module has the name of its file, dots \
       included"
      stem
  else
    let reason, action =
      if String.contains stem '.' || String.contains name '.' then
        ( "a module has the name of its file, after the names of the \
           directories it is in",
          "move" )
      else ("a module has the name of its file", "rename")
    in
    let rename =
      Printf.sprintf "%s the file to `%s`" action (module_path name)
    in
    let fix =
      if List.for_all is_module_name (parts stem) then
        Printf.sprintf "write `module %s`, or %s" stem rename
      else rename
    in
    reason ^ ": " ^ fix

let start_of_file filename : Location.t =
  {
    filename;
    span = { start = 0; stop = 0 };
    position = { line = 1; column = 1 };
  }

(* The default imports of a file of the program: the ones of {!defaults}
   that the library has, with every type they list and its constructors.
   Nothing in the source says them, so their locations point at the start of
   the file. *)
let default_imports ~library path : Ast.import list =
  let nowhere = start_of_file path in
  List.filter_map
    (fun (module_name, types) ->
      if List.mem_assoc module_name library then
        Some
          {
            Ast.module_name = Ast.mk nowhere module_name;
            alias = None;
            exposing =
              List.map
                (fun name ->
                  Ast.ExposedUpper
                    {
                      name = Ast.mk nowhere name;
                      members = true;
                      location = nowhere;
                    })
                types;
            by_default = true;
            location = nowhere;
          }
      else None)
    defaults

(* The names that differ from [name] only in case. *)
let spelled_otherwise names name =
  let lowercase = String.lowercase_ascii name in
  List.filter
    (fun candidate ->
      candidate <> name && String.lowercase_ascii candidate = lowercase)
    names

(* An entry path typed on the command line may have been accepted under
   another spelling on a file system that ignores case. *)
let listed_as list path =
  let typed = Filename.basename path and names = list (Filename.dirname path) in
  if List.mem typed names then typed
  else match spelled_otherwise names typed with [ only ] -> only | _ -> typed

let directory_names ~list ~root directory =
  let rec relative directory names =
    if directory = root then names
    else
      let parent = Filename.dirname directory in
      if parent = directory then invalid_arg "directory_names";
      relative parent (listed_as list directory :: names)
  in
  relative directory []

let load_from ?package ~library ~entry (entry_program : Ast.program) =
  Diagnostics.catch @@ fun () ->
  let path = entry_program.eof.filename in
  let parse path source =
    match Parser.parse_program ~filename:path source with
    | Ok program -> program
    | Error diagnostic -> raise (Diagnostics.Error diagnostic)
  in
  let listings : (string, string list) Hashtbl.t = Hashtbl.create 8 in
  (* What [directory] holds, asked for once. *)
  let listing entry directory =
    match Hashtbl.find_opt listings directory with
    | Some names -> names
    | None ->
        let names =
          match entry with
          | `File files -> files.list directory
          | `Standard -> []
        in
        Hashtbl.replace listings directory names;
        names
  in
  let initial_listing = listing entry in
  (* The entry is parsed before anything else: its header says where the
     program is. A module with dots in its name is as many directories down
     from the directory that holds the program, and every other module is
     looked for from there. *)
  let entry_directory = Filename.dirname path in
  let entry_stem =
    let actual = listed_as initial_listing path in
    if Filename.check_suffix actual extension then
      Filename.chop_suffix actual extension
    else Filename.remove_extension actual
  in
  let checking_exports = Option.is_some package in
  let test_root =
    match tree entry_directory with
    | Some (Test, root) when not checking_exports -> Some root
    | _ -> None
  in
  let directory, entry_name =
    match (entry, test_root, entry_program.header) with
    | `Standard, _, _ -> (entry_directory, entry_stem)
    | `File _, Some root, _ ->
        (* A test entry has a known root even if its header leaves out a
           directory. A suite must be a module, not a runnable script. *)
        let names =
          directory_names ~list:initial_listing ~root entry_directory
          @ [ entry_stem ]
        in
        let stem = String.concat "." names in
        (match entry_program.header with
        | None when Filename.check_suffix path suite_suffix ->
            let start =
              match entry_program.declarations with
              | first :: _ -> first.location
              | [] -> entry_program.eof
            in
            Diagnostics.fail start
              ~hint:
                (Printf.sprintf
                   "start the file with `module %s exposing (…)` and list the \
                    tests to run"
                   stem)
              "a test suite needs a module header"
        | Some header when parts stem <> names ->
            Diagnostics.fail header.module_name.location
              ~hint:
                (Printf.sprintf "move this file to `%s` under `test/`"
                   (module_path header.module_name.node))
              "the dots in a module name stand for directories"
        | _ -> ());
        (root, stem)
    | `File _, None, Some { module_name = name; _ }
      when String.contains name.node '.' -> (
        let misplaced () =
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf
                 "`%s` is the file `%s` from the directory that holds the \
                  program: give the command the file as `%s`, from that \
                  directory%s"
                 name.node (module_path name.node) (module_path name.node)
                 (if is_module_name entry_stem then
                    Printf.sprintf ", or write `module %s`" entry_stem
                  else ""))
            (Printf.sprintf
               "this header names the module `%s`, but the file is `%s`"
               name.node path)
        in
        (* The directories of the name, innermost first, against the ones of
           the path. *)
        let rec above directory = function
          | [] -> directory
          | innermost :: outer ->
              if listed_as initial_listing directory <> innermost then
                misplaced ()
              else above (Filename.dirname directory) outer
        in
        match List.rev (parts name.node) with
        | last :: directories ->
            (* A file with another name is told so as any other module is. *)
            if last <> entry_stem then
              ( entry_directory,
                String.concat "." (List.rev (entry_stem :: directories)) )
            else (above entry_directory directories, name.node)
        | [] -> (entry_directory, entry_stem))
    | `File _, None, _ -> (entry_directory, entry_stem)
  in
  (* The files of the library that are loaded, by the name of their module. *)
  let standard_programs : (string, Ast.program) Hashtbl.t = Hashtbl.create 8 in
  (* Keep a leading [./] if the entry's path had one. *)
  let under root relative =
    if root = Filename.current_dir_name && Filename.is_implicit path then
      relative
    else Filename.concat root relative
  in
  let tree_root =
    Option.is_some test_root || Filename.basename directory = "src"
  in
  let project = if tree_root then Filename.dirname directory else directory in
  let entry, entry_package, flat =
    match (package, entry) with
    | None, `File { workspace = Some access; _ } -> (
        (* A standalone project may itself be called [src] or [test]. In
           particular [test/Support] is both a collection of suites and the
           source of a package. Probe only the two possible project roots. *)
        let locate dir = access.locate (under dir Workspace.manifest) in
        let found, flat =
          match locate project with
          | None when tree_root -> (locate directory, true)
          | found -> (found, not tree_root)
        in
        match found with
        | None -> (entry, None, false)
        | Some directory ->
            Hashtbl.clear listings;
            let package =
              Workspace.load ~at:(start_of_file path) ~read:access.files.read
                ~directory ~reserved
                ~tests:((not flat) && Option.is_some test_root)
            in
            (`File access.files, Some package, flat))
    | _ -> (entry, package, false)
  in
  let listing = listing entry in
  let sources project =
    if List.mem "src" (listing project) then under project "src" else project
  in
  let beside_sources =
    match entry_package with
    | Some owner
      when flat && List.mem "src" (listing (Workspace.directory owner)) ->
        Some owner
    | _ -> None
  in
  (match (beside_sources, entry_program.header) with
  | Some owner, Some header ->
      Diagnostics.fail header.module_name.location
        ~hint:
          (Printf.sprintf
             "keep the module in `src/%s` or use a script without a header"
             (module_path header.module_name.node))
        (Printf.sprintf "package `%s` keeps its modules under `src/`"
           (Workspace.name owner))
  | _ -> ());
  let entry_origin, application, test_root =
    match (entry, test_root) with
    | `Standard, _ -> (Standard, directory, None)
    | `File _, None -> (Application, directory, None)
    | `File _, Some _ when flat ->
        (* Keep suite discovery without giving the same directory two roles
           during lookup, or granting test imports to production sources. *)
        let origin =
          if Filename.check_suffix path suite_suffix then Test else Application
        in
        (origin, directory, None)
    | `File _, Some _ -> (Test, sources project, test_root)
  in
  (* Whether the entry is where the program is, which is what a message can
     then call that directory. *)
  let entry_is_at_the_top = directory = entry_directory in
  (* A script in the source tree can be the target of an invalid import.
     One beside src/ cannot: src/Stack.nite and the script Stack.nite are
     different files. The in-memory client of the exports has no path either. *)
  let occupies_path (file : entered) =
    (not file.is_script)
    || ((not checking_exports) && Option.is_none beside_sources)
  in
  let finished : (origin * Module_id.t, unit) Hashtbl.t = Hashtbl.create 16 in
  let in_order = ref [] in
  let has_no_header path (import : Ast.import) =
    let name = import.module_name.node in
    Diagnostics.fail import.module_name.location
      ~hint:
        (Printf.sprintf
           "a file that others import starts with what it exposes: add `module \
            %s exposing (…)` as its first line"
           name)
      (Printf.sprintf "`%s` has no header, so it cannot be imported" path)
  in
  (* Fail because a program cannot have the module [name]: the names of the
     standard modules are kept for the library, and so is every name that
     starts with one. *)
  let kept_for_the_library (name : string Ast.located) =
    let first = List.hd (parts name.node) in
    Diagnostics.fail name.location
      ~hint:
        (if first = name.node then
           "a program cannot have a module with the name of a standard one; \
            give the module and its file another name"
         else
           Printf.sprintf
             "the names that start with `%s.` are kept for the standard \
              library too; give the directory `%s` another name"
             first first)
      (Printf.sprintf "`%s` is the name of a standard module" first)
  in
  (* Compare each component with the listing, even on case-insensitive file
     systems. A near miss supplies a hint only if no root has an exact match. *)
  let lookup root name =
    let rec find inside = function
      | [] -> Ok inside
      | part :: rest ->
          let is_file = rest = [] in
          let wanted = if is_file then part ^ extension else part in
          if List.mem wanted (listing inside) then
            find (under inside wanted) rest
          else
            Error
              (match spelled_otherwise (listing inside) wanted with
              | [] -> None
              | other :: _ ->
                  let found = under inside other in
                  Some
                    (if is_file then
                       Printf.sprintf
                         "there is a file `%s`, but a module has the name of \
                          its file letter for letter: rename the file to `%s`"
                         found wanted
                     else
                       Printf.sprintf
                         "there is a directory `%s`, but a module has the \
                          names of its directories letter for letter: rename \
                          the directory to `%s`"
                         found wanted))
    in
    find root (parts name)
  in
  let ambiguous (name : string Ast.located) source test =
    Diagnostics.fail name.location
      ~hint:
        (Printf.sprintf
           "both `%s` and `%s` have this name; give the test module and its \
            file another name"
           source test)
      (Printf.sprintf "two files name the module `%s`" name.node)
  in
  (* Resolve before consulting the cache. In particular, having already
     loaded a test helper must not make it available inside the application. *)
  let resolve (importer : entered) (name : string Ast.located) =
    let relative = module_path name.node in
    let missing hint =
      Diagnostics.fail name.location ~hint
        (Printf.sprintf "there is no module named `%s`" name.node)
    in
    let package = importer.package in
    let root =
      match package with
      | None -> application
      | Some owner -> sources (Workspace.directory owner)
    in
    let source = lookup root name.node in
    let helper =
      match (importer.origin, test_root) with
      | Test, Some tests -> lookup tests name.node
      | _ -> Error None
    in
    match (source, helper, target package importer.origin name.node) with
    | Ok first, Ok second, _ -> ambiguous name first second
    | Ok path, _, Some (supplier, _) | _, Ok path, Some (supplier, _) ->
        Diagnostics.fail name.location
          ~hint:
            "set `prefix` on the dependency in `midnite.toml` and import its \
             modules with that prefix"
          (Printf.sprintf "both `%s` and package `%s` supply `%s`" path
             (Workspace.name supplier) name.node)
    | _, _, Some (supplier, original) -> (
        let directory = sources (Workspace.directory supplier) in
        match lookup directory original with
        | Ok path -> (Some supplier, Application, original, path)
        | Error (Some hint) -> missing hint
        | Error None ->
            missing
              (Printf.sprintf
                 "package `%s` exposes `%s`, but the file `%s` is missing"
                 (Workspace.name supplier) original
                 (under directory (module_path original))))
    | Ok path, _, None -> (package, Application, name.node, path)
    | _, Ok path, None -> (package, Test, name.node, path)
    | Error (Some hint), _, None | _, Error (Some hint), None -> missing hint
    | Error None, Error None, None -> (
        match (package, importer.origin, test_root) with
        | Some _, Application, _ when checking_exports && importer.is_script ->
            missing
              (Printf.sprintf
                 "add `%s` or remove `%s` from `exposes` in `midnite.toml`"
                 (under root relative) name.node)
        | Some owner, Application, Some _
          when Option.is_some (Workspace.resolve owner ~test:true name.node) ->
            missing
              (Printf.sprintf
                 "`%s` is a test dependency; use it under `test/` or select it \
                  in `[dependencies]` in `midnite.toml`"
                 name.node)
        | Some owner, _, _ ->
            missing
              (Printf.sprintf
                 "add `%s` or select `%s` from a direct dependency of `%s` in \
                  `midnite.toml`"
                 (under root relative) name.node (Workspace.name owner))
        | None, Test, Some tests ->
            missing
              (Printf.sprintf "a test can import `%s` or `%s`"
                 (under application relative)
                 (under tests relative))
        | _ ->
            let reason =
              match
                (test_root, entry_program.header, String.contains name.node '.')
              with
              | Some _, _, _ ->
                  "an application module cannot import from `test/`"
              | None, Some { module_name = entry; _ }, _
                when not entry_is_at_the_top ->
                  Printf.sprintf
                    "the entry is the module `%s`, so a module is looked for \
                     from the directory that holds `%s`"
                    entry.node
                    (List.hd (parts entry.node))
              | None, _, true ->
                  "the dots in the name of a module are directories, from the \
                   directory of the file that the command names"
              | None, _, false ->
                  "a module is looked for in the directory of the file that \
                   the command names"
            in
            missing
              (Printf.sprintf "it would be the file `%s`: %s"
                 (under application relative)
                 reason))
  in
  (* Load the file at [path], which [program] is the text of, and then every
     module it imports that is not loaded yet. [stem] is the name that a
     module in this file has to have, and [file] is the file as a message
     calls it. [entered] lists the files that are being loaded, this one
     excluded, innermost first. [imported_at] is the import that led here, and
     is absent for the entry. *)
  let rec load_file ~entered ~imported_at ~origin ~package ~stem ~file path
      (program : Ast.program) =
    let standard = origin = Standard in
    if standard then Hashtbl.replace standard_programs stem program;
    if not standard then
      List.iter
        (fun (group : Ast.effect_decl) ->
          if group.operations = [] then
            Diagnostics.fail group.location
              ~hint:
                "declare an `effect` with the operations a handler must answer"
              "only the standard library can declare a foreign effect")
        program.effects;
    (match program.foreign with
    | (first : Ast.foreign_decl) :: _ when not standard ->
        Diagnostics.fail first.keyword
          ~hint:
            (Printf.sprintf
               "a foreign function is one that each backend of the compiler \
                supplies; define `%s` in Midnite, with `fun %s(…) = …`"
               first.name.node first.name.node)
          "only the standard library can declare a foreign function"
    | _ -> ());
    (match (program.header, imported_at) with
    | None, _ when standard ->
        (* The importing file can be a synthetic client of the library. *)
        Diagnostics.fail (start_of_file path)
          ~hint:
            (Printf.sprintf "start this file with `module %s exposing (…)`" stem)
          "a standard library module needs a header"
    | None, Some import -> has_no_header path import
    | None, None -> ()
    | Some header, _ ->
        let name = header.module_name in
        if name.node <> stem then
          Diagnostics.fail name.location
            ~hint:(header_hint ~standard ~stem name.node)
            (Printf.sprintf
               "this header names the module `%s`, but the file is `%s`"
               name.node file);
        if List.mem (List.hd (parts name.node)) reserved && not standard then
          kept_for_the_library name;
        if origin = Test && Option.is_some test_root && imported_at = None then
          Result.iter
            (fun source -> ambiguous name source path)
            (lookup application stem));
    let here =
      { stem; is_script = Option.is_none program.header; origin; package; path }
    in
    let entered = here :: entered in
    (* A file of the program imports some standard modules without saying so,
       before the ones it names. A file of the library names all of its own. *)
    let by_default = if standard then [] else default_imports ~library path in
    List.iter
      (fun (import : Ast.import) -> standard_module ~entered import)
      by_default;
    ignore
      (List.fold_left
         (fun seen (import : Ast.import) ->
           follow ~entered seen import;
           import :: seen)
         [] program.imports);
    in_order :=
      {
        path;
        name =
          Option.map (fun _ -> Workspace.identity package stem) program.header;
        origin;
        package;
        program = { program with imports = by_default @ program.imports };
      }
      :: !in_order
  (* Load the module of the library that [import] names, unless it is
     loaded. *)
  and standard_module ~entered (import : Ast.import) =
    let name = import.module_name in
    match
      List.find_opt
        (fun file -> file.origin = Standard && file.stem = name.node)
        entered
    with
    | Some _ -> closes_a_cycle ~entered ~origin:Standard name
    | None ->
        let key = Module_id.make name.node in
        if not (Hashtbl.mem finished (Standard, key)) then begin
          let path = standard_path name.node in
          load_file ~entered ~imported_at:(Some import) ~origin:Standard
            ~package:None ~stem:name.node ~file:(name.node ^ extension) path
            (parse path (List.assoc name.node library));
          Hashtbl.replace finished (Standard, key) ()
        end
  (* Fail because the import of [name] leads back to a file that is being
     loaded. *)
  and closes_a_cycle ~entered ~origin (name : string Ast.located) =
    (* The files from the one this import names to the one it is in. *)
    let rec cycle = function
      | [] -> []
      | file :: _ when file.stem = name.node && file.origin = origin ->
          [ file.stem ]
      | file :: rest -> file.stem :: cycle rest
    in
    let path = List.rev (cycle entered) in
    let rec steps = function
      | first :: (second :: _ as rest) ->
          Printf.sprintf "`%s` imports `%s`" first second :: steps rest
      | [ last ] -> [ Printf.sprintf "`%s` imports `%s`" last name.node ]
      | [] -> []
    in
    Diagnostics.fail name.location
      ~hint:
        "modules cannot import each other: declare what needs each other in \
         one module, or move what both need into a module that both import"
      (Printf.sprintf "this import closes a cycle: %s" (listed (steps path)))
  (* Load the module that [import] names, unless it is loaded. [seen] holds
     the imports of the same file that come before this one. *)
  and follow ~entered seen (import : Ast.import) =
    let name = import.module_name in
    let importer = List.hd entered in
    Option.iter
      (fun (alias : string Ast.located) ->
        (* A module that every file has would still be there under its own
           name, beside the new one. *)
        if List.mem_assoc name.node defaults && importer.origin <> Standard then
          Diagnostics.fail alias.location
            ~hint:
              (Printf.sprintf
                 "every file has `%s` without an import, and it would still be \
                  there beside `%s`; %s"
                 name.node alias.node
                 (match import.exposing with
                 | [] ->
                     Printf.sprintf
                       "leave this line out, and write `%s.name` for a name of \
                        the module"
                       name.node
                 | _ -> Printf.sprintf "leave `as %s` out" alias.node))
            (Printf.sprintf "`%s` cannot be given another name" name.node);
        if alias.node = name.node then
          Diagnostics.fail alias.location
            ~hint:(Printf.sprintf "leave `as %s` out" alias.node)
            (Printf.sprintf "`%s` is the name of the module already" alias.node);
        if List.mem alias.node reserved then
          Diagnostics.fail alias.location
            ~hint:
              "the names of the standard modules are reserved; choose another \
               name after `as`"
            (Printf.sprintf "`%s` is the name of a standard module" alias.node);
        match
          List.find_map
            (fun (earlier : Ast.import) ->
              match earlier.alias with
              | Some other when other.node = alias.node ->
                  Some (other.location, earlier.module_name.node)
              | _ -> None)
            seen
        with
        | Some (first, module_name) ->
            Diagnostics.fail alias.location
              ~related:
                [
                  Diagnostics.related first
                    (Printf.sprintf "alias for `%s`" module_name);
                ]
              ~hint:"choose another name after `as`"
              (Printf.sprintf "`%s` is already the name of another module"
                 alias.node)
        | None -> ())
      import.alias;
    (match
       List.find_opt
         (fun (earlier : Ast.import) -> earlier.module_name.node = name.node)
         seen
     with
    | Some earlier ->
        Diagnostics.fail name.location
          ~related:
            [
              Diagnostics.related earlier.module_name.location
                "first imported here";
            ]
          ~hint:
            "keep one import and list any unqualified names in a single \
             `exposing (…)`"
          (Printf.sprintf "`%s` is already imported" name.node)
    | None -> ());
    let in_library = List.mem_assoc name.node library in
    if importer.origin = Standard then begin
      (* The library is a program of its own: its files import each other
         and nothing else. *)
      if importer.stem = name.node then
        Diagnostics.fail name.location "a file cannot import itself";
      if not in_library then
        Diagnostics.fail name.location
          ~hint:
            "a file of the standard library imports modules of the standard \
             library only"
          (Printf.sprintf "there is no module named `%s`" name.node);
      standard_module ~entered import
    end
    else if List.mem name.node reserved then begin
      if not in_library then
        Diagnostics.fail name.location
          ~hint:
            "the name is kept for the standard library, which has no such \
             module yet; a module of a program needs another name"
          (Printf.sprintf "the module `%s` does not exist yet" name.node);
      (match List.assoc_opt name.node defaults with
      | Some by_default -> adds_to_default import by_default
      | None -> ());
      standard_module ~entered import
    end
    else if List.mem (List.hd (parts name.node)) reserved then
      Diagnostics.fail name.location
        ~hint:
          (Printf.sprintf
             "the names that start with `%s.` are kept for the standard \
              library, which has no such module; a module of a program needs \
              another name"
             (List.hd (parts name.node)))
        (Printf.sprintf "there is no module named `%s`" name.node)
    else begin
      if occupies_path importer && importer.stem = name.node then
        Diagnostics.fail name.location
          ~hint:
            (Printf.sprintf
               "this file is `%s`; a file uses its own names without an \
                import, and without `%s.` in front"
               (module_path name.node) name.node)
          "a file cannot import itself";
      let package, origin, stem, path = resolve importer name in
      let key = Workspace.identity package stem in
      match
        List.find_opt
          (fun file ->
            file.origin = origin && occupies_path file
            && Workspace.identity file.package file.stem = key)
          entered
      with
      | Some { is_script = true; path; _ } -> has_no_header path import
      | Some _ -> closes_a_cycle ~entered ~origin name
      | None ->
          if not (Hashtbl.mem finished (origin, key)) then begin
            let source =
              let files =
                match entry with
                | `File files -> files
                | `Standard -> assert false
              in
              match files.read path with
              | Ok source -> source
              | Error reason ->
                  Diagnostics.fail name.location
                    (Printf.sprintf "could not read the module `%s`: %s"
                       name.node reason)
            in
            load_file ~entered ~imported_at:(Some import) ~origin ~package ~stem
              ~file:(module_path stem) path (parse path source);
            Hashtbl.replace finished (origin, key) ()
          end
    end
  (* A file of the program imports the module of [import] by default, with
     the types [by_default] and their constructors. Writing the import adds
     names to that, so it has to list one, and none that is there already. *)
  and adds_to_default (import : Ast.import) by_default =
    let name = import.module_name in
    let every_file what =
      Printf.sprintf "`%s` is imported in every file" what
    in
    (match import.exposing with
    | [] ->
        (* A function of the module, to show what such an import is for. *)
        let example =
          Option.bind (Hashtbl.find_opt standard_programs name.node)
            (fun (program : Ast.program) ->
              Option.bind program.header (fun (header : Ast.header) ->
                  List.find_map
                    (fun (item : Ast.exposed) ->
                      match item with
                      | ExposedValue value -> Some value.node
                      | ExposedUpper _ -> None)
                    header.exposing))
        in
        Diagnostics.fail name.location
          ~hint:
            (match example with
            | Some example ->
                Printf.sprintf
                  "leave this line out; to use a name of `%s` without the \
                   module in front, list it, as in `import %s exposing (%s)`"
                  name.node name.node example
            | None -> "leave this line out")
          (every_file name.node)
    | _ -> ());
    List.iter
      (fun (item : Ast.exposed) ->
        match item with
        | ExposedUpper { name = listed; members; location }
          when List.mem listed.node by_default ->
            Diagnostics.fail location
              ~hint:
                (match (import.exposing, members) with
                | [ _ ], true -> "leave this line out"
                | [ _ ], false ->
                    Printf.sprintf
                      "leave this line out; an import adds names, and cannot \
                       take the constructors of `%s` away"
                      listed.node
                | _, true -> "leave it out of this list"
                | _, false ->
                    Printf.sprintf
                      "leave it out of this list; an import adds names, and \
                       cannot take the constructors of `%s` away"
                      listed.node)
              (every_file (listed.node ^ "(..)"))
        | ExposedUpper _ | ExposedValue _ -> ())
      import.exposing
  in
  load_file ~entered:[] ~imported_at:None ~origin:entry_origin
    ~package:entry_package ~stem:entry_name
    ~file:
      (* A name with dots is about the directories of the file too. *)
      (if String.contains entry_name '.' then path else entry_stem ^ extension)
    path entry_program;
  let loaded = List.rev !in_order in
  (* A type can reach a file indirectly. Within a package its module name
     must still be distinct from aliases. Indirect types from dependencies
     already carry the defining package, not the client's import spelling. *)
  let named =
    List.filter_map
      (fun (file : file) ->
        match file.program.header with
        | Some header when file.origin <> Standard ->
            Some
              ( Workspace.identity file.package header.module_name.node,
                header.module_name.location )
        | Some _ | None -> None)
      loaded
  in
  List.iter
    (fun (file : file) ->
      let names =
        List.map
          (fun (i : Ast.import) -> (i.module_name.node, i.module_name.location))
          file.program.imports
      in
      let conflict name =
        match List.assoc_opt (Workspace.identity file.package name) named with
        | Some at -> Some (at, "module declared here")
        | None ->
            Option.map
              (fun at -> (at, "module imported here"))
              (List.assoc_opt name names)
      in
      List.iter
        (fun (import : Ast.import) ->
          Option.iter
            (fun (alias : string Ast.located) ->
              match conflict alias.node with
              | None -> ()
              | Some (at, message) ->
                  Diagnostics.fail alias.location
                    ~related:[ Diagnostics.related at message ]
                    ~hint:
                      "choose another name after `as`, even if this file does \
                       not import that module"
                    (Printf.sprintf
                       "`%s` is the name of a module of this program" alias.node))
            import.alias)
        file.program.imports)
    loaded;
  loaded

type package = { root : Workspace.t; files : file list }

let load_exports ~library ~files select =
  let ( let* ) = Result.bind in
  let* root = Diagnostics.catch select in
  let filename =
    Filename.concat (Workspace.directory root) Workspace.manifest
  in
  (* Like a client that imports the whole public surface, but without a
     generated source tree. Missing exports point at the manifest. *)
  let* client = Parser.parse_program ~filename "main = 0" in
  let import (name, location) : Ast.import =
    {
      module_name = Ast.mk location name;
      exposing = [];
      alias = None;
      by_default = false;
      location;
    }
  in
  let imports = List.map import (Workspace.exports root) in
  let* files =
    load_from ~package:root ~library ~entry:(`File files)
      { client with imports }
  in
  Ok { root; files }

let load_package ~library ~(workspace : workspace) ~directory =
  load_exports ~library ~files:workspace.files @@ fun () ->
  let at = start_of_file (Filename.concat directory Workspace.manifest) in
  Workspace.load ~at ~read:workspace.files.read ~directory ~reserved
    ~tests:false

let load_selected ~library ~files ~root ~dependencies =
  load_exports ~library ~files @@ fun () ->
  Workspace.selected ~reserved ~root ~dependencies

let load_parsed ~library ~entry program = load_from ~library ~entry program

let load ~library ~files ~path ~source =
  Result.bind
    (Parser.parse_program ~filename:path source)
    (load_parsed ~library ~entry:(`File files))
