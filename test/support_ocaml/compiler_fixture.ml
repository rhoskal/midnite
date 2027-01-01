open Common
open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Diagnostics.t) ->
      Alcotest.failf "%s: %s" (Location.to_string d.location) d.message

let load_files ~library files =
  let path, source =
    match List.rev files with
    | entry :: _ -> entry
    | [] -> invalid_arg "Compiler_fixture: missing entry"
  in
  let read path =
    Option.to_result ~none:"No such file or directory"
      (List.assoc_opt path files)
  in
  let list directory =
    let prefix = if directory = "." then "" else directory ^ "/" in
    let start = String.length prefix in
    let child (name, _) =
      if not (String.starts_with ~prefix name) then None
      else
        let stop =
          match String.index_from_opt name start '/' with
          | Some slash -> slash
          | None -> String.length name
        in
        Some (String.sub name start (stop - start))
    in
    List.filter_map child files |> List.sort_uniq String.compare
  in
  Loader.load ~library ~files:{ read; list } ~path ~source

let check_files ?(library = Standard_library.modules) ?runs files =
  Result.bind
    (load_files ~library files)
    (Type_checker.check_program ?runs ~library)

let checked_program ?library ?runs files =
  get (check_files ?library ?runs files)

let checked_context ?(library = Standard_library.modules) files =
  get
    (Type_checker.check_with_interfaces ~library
       (get (load_files ~library files)))

let with_bool source = Standard_library.modules @ [ ("Bool", source) ]
