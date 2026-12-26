type id = { source : string; scope : string; name : string }
type kind = Exposed | Internal | Suite

type package = {
  modules : (string * kind) list;
  dependencies : id list;
  test_dependencies : id list;
}

type t = { root : id; packages : (id * package) list }

type plan_error =
  | Unavailable of id
  | Cycle of id
  | Denied of { from : id; dependency : id }

let ( let* ) = Result.bind

let plan ~allow ~lookup ~root ~tests =
  let rec visit path packages id =
    if List.mem_assoc id packages then Ok packages
    else if List.mem id path then Error (Cycle id)
    else
      match lookup id with
      | None -> Error (Unavailable id)
      | Some package ->
          let package =
            if tests && id = root then package
            else
              {
                package with
                modules =
                  List.filter (fun (_, kind) -> kind <> Suite) package.modules;
                test_dependencies = [];
              }
          in
          let add acc dependency =
            let* packages = acc in
            if allow ~from:id dependency then
              visit (id :: path) packages dependency
            else Error (Denied { from = id; dependency })
          in
          let* packages =
            List.fold_left add (Ok packages)
              (package.dependencies @ package.test_dependencies)
          in
          Ok ((id, package) :: packages)
  in
  let* packages = visit [] [] root in
  Ok { root; packages }

type file = { owner : id; name : string; kind : kind }

let entries { root; packages } =
  let package = List.assoc root packages in
  List.map (fun (name, kind) -> { owner = root; name; kind }) package.modules

type import_error = Not_visible | Ambiguous of id list

let resolve { packages; _ } ~from name =
  let package = List.assoc from.owner packages in
  let direct =
    match from.kind with
    | Suite -> package.dependencies @ package.test_dependencies
    | Exposed | Internal -> package.dependencies
  in
  let candidate owner =
    let supplier = List.assoc owner packages in
    match List.assoc_opt name supplier.modules with
    | Some kind
      when kind = Exposed
           || (owner = from.owner && (kind <> Suite || from.kind = Suite)) ->
        Some { owner; name; kind }
    | _ -> None
  in
  match
    from.owner :: direct |> List.sort_uniq compare |> List.filter_map candidate
  with
  | [] -> Error Not_visible
  | [ file ] -> Ok file
  | files -> Error (Ambiguous (List.map (fun file -> file.owner) files))
