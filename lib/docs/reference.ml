open Common
open Frontend
open Semantics

type page = {
  name : string;
  doc : Ast.doc option;
  exposes : Type_checker.documented list;
  keeps : (string * Ast.doc) list;
}

let pages ~standard (program : Type_checker.program) =
  List.filter_map
    (fun (checked : Type_checker.checked) ->
      match (checked.name, Type_checker.reference checked) with
      | Some name, Some exposes when checked.standard = standard ->
          let exposed name =
            List.exists
              (fun (documented : Type_checker.documented) ->
                documented.name = name)
              exposes
          in
          Some
            {
              name;
              doc = checked.module_doc;
              exposes;
              keeps =
                List.filter (fun (name, _) -> not (exposed name)) checked.docs;
            }
      | _ -> None)
    program.modules
  |> List.sort (fun one other -> String.compare one.name other.name)

let of_program = pages ~standard:false
let of_library = pages ~standard:true

let library ~testing ~library =
  (* A program that reaches every module of the library: each file has some
     of them without an import, and this one imports the others. *)
  let imports =
    List.filter_map
      (fun (name, _) ->
        if List.mem_assoc name Loader.defaults then None
        else Some (Printf.sprintf "import %s\n" name))
      library
  in
  let files =
    {
      Loader.read = (fun _ -> Error "No such file or directory");
      list = (fun _ -> []);
    }
  in
  let path = "library" ^ Loader.extension in
  let source = String.concat "" imports ^ "main = 0" in
  if testing then
    Result.bind
      (Loader.load_for_tests ~standard:true ~library ~files ~path ~source)
      (fun (files, support) ->
        Type_checker.check_program ~support ~library files)
  else
    Result.bind
      (Loader.load ~library ~files ~path ~source)
      (Type_checker.check_program ~library)

let library_program = library ~testing:false
let library_for_tests = library ~testing:true

let examples (page : page) =
  let ( let* ) = Result.bind in
  let of_doc (doc : Ast.doc option) =
    match doc with Some doc -> Example.of_doc doc | None -> Ok []
  in
  List.fold_left
    (fun examples doc ->
      let* examples = examples in
      let* more = of_doc doc in
      Ok (examples @ more))
    (of_doc page.doc)
    (List.map
       (fun (documented : Type_checker.documented) -> documented.doc)
       page.exposes)

(* Fail if a doc comment of what the module of [page] keeps to itself has an
   example: no file outside the module could write one. *)
let no_examples_of_what_it_keeps (page : page) =
  let ( let* ) = Result.bind in
  List.fold_left
    (fun checked (name, doc) ->
      let* () = checked in
      let* examples = Example.of_doc doc in
      match examples with
      | [] -> Ok ()
      | (example : Example.t) :: _ ->
          Diagnostics.catch (fun () ->
              Diagnostics.fail example.location
                ~hint:
                  (Printf.sprintf
                     "an example is written the way a file that uses the \
                      module writes it, and no such file can name `%s`; list \
                      it in the header, or name what the block holds if it is \
                      not a list of examples, as in ```` ```midnite ````"
                     name)
                (Printf.sprintf
                   "this example is in the doc comment of `%s`, which `%s` \
                    does not expose"
                   name page.name)))
    (Ok ()) page.keeps

let check_examples ~library program pages =
  let ( let* ) = Result.bind in
  List.fold_left
    (fun checked page ->
      let* checked = checked in
      let* () = no_examples_of_what_it_keeps page in
      let* examples = examples page in
      let* expressions =
        List.fold_left
          (fun parsed example ->
            let* parsed = parsed in
            let* expression = Example.parse example in
            Ok (expression :: parsed))
          (Ok []) examples
      in
      let* of_page =
        Type_checker.check_examples ~library program ~module_name:page.name
          (List.rev expressions)
      in
      Ok (if of_page.each = [] then checked else of_page :: checked))
    (Ok []) pages
  |> Result.map List.rev

let no_examples_in_a_script (program : Type_checker.program) =
  let ( let* ) = Result.bind in
  match List.rev program.modules with
  | { name = None; docs; _ } :: _ ->
      List.fold_left
        (fun checked (name, doc) ->
          let* () = checked in
          let* examples = Example.of_doc doc in
          match examples with
          | [] -> Ok ()
          | (example : Example.t) :: _ ->
              Diagnostics.catch (fun () ->
                  Diagnostics.fail example.location
                    ~hint:
                      (Printf.sprintf
                         "an example is written the way a file that uses the \
                          module writes it, and no file can import a script; \
                          give the file a header that lists `%s`, or name what \
                          the block holds if it is not a list of examples, as \
                          in ```` ```midnite ````"
                         name)
                    (Printf.sprintf
                       "this example is in the doc comment of `%s`, and a \
                        script exposes nothing"
                       name)))
        (Ok ()) docs
  | _ -> Ok ()

type target = Module of string | Name of string * string

let target pages ~on written =
  let exposes page name =
    List.exists
      (fun (documented : Type_checker.documented) -> documented.name = name)
      page.exposes
  in
  let named name = List.find_opt (fun page -> page.name = name) pages in
  match on with
  | Some page when exposes page written -> Some (Name (page.name, written))
  | _ -> (
      let qualified =
        Option.bind (String.rindex_opt written '.') (fun dot ->
            let module_name = String.sub written 0 dot
            and name =
              String.sub written (dot + 1) (String.length written - dot - 1)
            in
            match named module_name with
            | Some page when exposes page name ->
                Some (Name (module_name, name))
            | _ -> None)
      in
      match qualified with
      | Some _ -> qualified
      | None -> Option.map (fun page -> Module page.name) (named written))

let file_name ~extension name = name ^ extension
let index_name ~extension = "index" ^ extension

let clash ~extension pages =
  let index = index_name ~extension in
  let same one other =
    String.lowercase_ascii one = String.lowercase_ascii other
  in
  let rec first_two = function
    | [] -> None
    | page :: rest -> (
        let file = file_name ~extension page.name in
        if same file index then
          Some
            (Printf.sprintf
               "%s and %s would be one file where a file system ignores case, \
                and the second is the list of the modules; give the module \
                `%s` another name"
               file index page.name)
        else
          match
            List.find_opt
              (fun other -> same file (file_name ~extension other.name))
              rest
          with
          | Some other ->
              Some
                (Printf.sprintf
                   "%s and %s would be one file where a file system ignores \
                    case; give the module `%s` another name"
                   file
                   (file_name ~extension other.name)
                   other.name)
          | None -> first_two rest)
  in
  first_two pages
