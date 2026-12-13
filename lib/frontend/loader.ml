open Common

type files = {
  read : string -> (string, string) result;
  list : string -> string list;
}

type file = { path : string; name : string option; program : Ast.program }

let extension = ".mn"

let reserved =
  [
    "Int"; "Float"; "String"; "Bool"; "List"; "Char"; "Option"; "Result"; "Unit";
  ]

(* A file that is being loaded: its imports are not all followed yet. [stem]
   is the name of the file without its extension, which is what an import
   would have to say to reach it. *)
type entered = { stem : string; is_script : bool }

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

let load ~files ~path ~source =
  Diagnostics.catch @@ fun () ->
  let directory = Filename.dirname path in
  (* The path of a file of the program's directory, written the way the
     entry's path was given. *)
  let beside_entry file_name =
    if directory = Filename.current_dir_name && Filename.is_implicit path then
      file_name
    else Filename.concat directory file_name
  in
  let listing = lazy (files.list directory) in
  (* The files of the directory whose names are [file_name] to a file system
     that ignores case, and are not [file_name]. *)
  let spelled_otherwise file_name =
    let lowercase = String.lowercase_ascii file_name in
    List.filter
      (fun candidate ->
        candidate <> file_name && String.lowercase_ascii candidate = lowercase)
      (Lazy.force listing)
  in
  let finished : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let in_order = ref [] in
  let not_built_yet (name : string Ast.located) =
    Diagnostics.fail name.location
      ~hint:
        (Printf.sprintf
           "`%s` would be the file `%s`; for now every module of a program is \
            a file in the directory of the one the command names, and its name \
            has no dots"
           name.node
           (String.concat "/" (String.split_on_char '.' name.node) ^ extension))
      "modules in directories are not built yet"
  in
  let has_no_header (import : Ast.import) =
    let name = import.module_name.node in
    Diagnostics.fail import.module_name.location
      ~hint:
        (Printf.sprintf
           "a file that others import starts with what it exposes: add `module \
            %s exposing (…)` as its first line"
           name)
      (Printf.sprintf "`%s` has no header, so it cannot be imported"
         (beside_entry (name ^ extension)))
  in
  (* Parse the file at [path], which holds [source] and is called [stem]
     without its extension, and then every module it imports that is not
     loaded yet. [entered] lists the files that are being loaded, this one
     excluded, innermost first. [imported_at] is the import that led here, and
     is absent for the entry. *)
  let rec load_file ~entered ~imported_at ~stem path source =
    let program =
      match Parser.parse_program ~filename:path source with
      | Ok program -> program
      | Error diagnostic -> raise (Diagnostics.Error diagnostic)
    in
    (match (program.header, imported_at) with
    | None, Some import -> has_no_header import
    | None, None -> ()
    | Some header, _ ->
        let name = header.module_name in
        if String.contains name.node '.' then not_built_yet name;
        if name.node <> stem then
          Diagnostics.fail name.location
            ~hint:
              (if
                 String.capitalize_ascii stem = stem
                 && not (String.contains stem '.')
               then
                 Printf.sprintf
                   "a module has the name of its file: write `module %s`, or \
                    rename the file to `%s`"
                   stem (name.node ^ extension)
               else
                 Printf.sprintf
                   "a module has the name of its file: rename the file to `%s`"
                   (name.node ^ extension))
            (Printf.sprintf
               "this header names the module `%s`, but the file is `%s`"
               name.node (stem ^ extension));
        if List.mem name.node reserved then
          Diagnostics.fail name.location
            ~hint:
              "a program cannot have a module with the name of a standard one; \
               give the module and its file another name"
            (Printf.sprintf "`%s` is the name of a standard module" name.node));
    let here = { stem; is_script = Option.is_none program.header } in
    let entered = here :: entered in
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
          Option.map
            (fun (header : Ast.header) -> header.module_name.node)
            program.header;
        program;
      }
      :: !in_order
  (* Load the module that [import] names, unless it is loaded. [seen] holds
     the imports of the same file that come before this one. *)
  and follow ~entered seen (import : Ast.import) =
    let name = import.module_name in
    if String.contains name.node '.' then not_built_yet name;
    Option.iter
      (fun (alias : string Ast.located) ->
        Diagnostics.fail alias.location
          ~hint:
            (Printf.sprintf
               "leave `as %s` out, and write `%s.name` for a name of the module"
               alias.node name.node)
          "another name for a module is not built yet")
      import.alias;
    (match
       List.find_opt
         (fun (earlier : Ast.import) -> earlier.module_name.node = name.node)
         seen
     with
    | Some earlier ->
        Diagnostics.fail name.location
          ~hint:
            (Printf.sprintf
               "`%s` is also imported on line %d, and a file imports a module \
                once; one `exposing (…)` lists every name to use without `%s.` \
                in front"
               name.node earlier.location.position.line name.node)
          (Printf.sprintf "`%s` is already imported" name.node)
    | None -> ());
    let importer = List.hd entered in
    if importer.stem = name.node then
      Diagnostics.fail name.location
        ~hint:
          (Printf.sprintf
             "this file is `%s`; a file uses its own names without an import, \
              and without `%s.` in front"
             (name.node ^ extension) name.node)
        "a file cannot import itself";
    if List.mem name.node reserved then
      Diagnostics.fail name.location
        ~hint:
          "the name is kept for the standard library, which is not built; a \
           module of a program needs another name"
        (Printf.sprintf "the module `%s` does not exist yet" name.node);
    match List.find_opt (fun file -> file.stem = name.node) entered with
    | Some { is_script = true; _ } -> has_no_header import
    | Some _ ->
        (* The files from the one this import names to the one it is in. *)
        let rec cycle = function
          | [] -> []
          | file :: _ when file.stem = name.node -> [ file.stem ]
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
            "modules cannot import each other: declare what needs each other \
             in one module, or move what both need into a module that both \
             import"
          (Printf.sprintf "this import closes a cycle: %s"
             (listed (steps path)))
    | None ->
        if not (Hashtbl.mem finished name.node) then begin
          let file_name = name.node ^ extension in
          let path = beside_entry file_name in
          if not (List.mem file_name (Lazy.force listing)) then
            Diagnostics.fail name.location
              ~hint:
                (match spelled_otherwise file_name with
                | other :: _ ->
                    Printf.sprintf
                      "there is a file `%s`, but a module has the name of its \
                       file letter for letter: rename the file to `%s`"
                      (beside_entry other) file_name
                | [] ->
                    Printf.sprintf
                      "it would be the file `%s`: a module is looked for in \
                       the directory of the file that the command names"
                      path)
              (Printf.sprintf "there is no module named `%s`" name.node);
          let source =
            match files.read path with
            | Ok source -> source
            | Error reason ->
                Diagnostics.fail name.location
                  (Printf.sprintf "could not read the module `%s`: %s" name.node
                     reason)
          in
          load_file ~entered ~imported_at:(Some import) ~stem:name.node path
            source;
          Hashtbl.replace finished name.node ()
        end
  in
  (* The entry goes by the name the directory lists it under, which can differ
     in case from the one typed where the file system ignores case. *)
  let stem =
    let typed = Filename.basename path in
    let actual =
      if List.mem typed (Lazy.force listing) then typed
      else match spelled_otherwise typed with [ only ] -> only | _ -> typed
    in
    if Filename.check_suffix actual extension then
      Filename.chop_suffix actual extension
    else Filename.remove_extension actual
  in
  load_file ~entered:[] ~imported_at:None ~stem path source;
  List.rev !in_order
