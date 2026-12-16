open Frontend
open Semantics

type page = {
  name : string;
  doc : Ast.doc option;
  exposes : Type_checker.documented list;
}

let pages ~standard (program : Type_checker.program) =
  List.filter_map
    (fun (checked : Type_checker.checked) ->
      match (checked.name, Type_checker.reference checked) with
      | Some name, Some exposes when checked.standard = standard ->
          Some { name; doc = checked.module_doc; exposes }
      | _ -> None)
    program.modules
  |> List.sort (fun one other -> String.compare one.name other.name)

let of_program = pages ~standard:false

let of_library ~library =
  (* A program that reaches every module of the library: each file has some
     of them without an import, and this one imports the others. *)
  let imports =
    List.filter_map
      (fun (name, _) ->
        if List.mem_assoc name Loader.defaults then None
        else Some (Printf.sprintf "import %s\n" name))
      library
  in
  Loader.load ~library
    ~files:
      {
        read = (fun _ -> Error "No such file or directory");
        list = (fun _ -> []);
      }
    ~path:("library" ^ Loader.extension)
    ~source:(String.concat "" imports ^ "main = 0")
  |> Fun.flip Result.bind (Type_checker.check_program ~library)
  |> Result.map (pages ~standard:true)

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
