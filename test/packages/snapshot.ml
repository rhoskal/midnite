open Frontend

type input = Workspace.source * Selection.files

let bind ~directory ((r : Selection.release), files) =
  Option.map
    (fun manifest ->
      let requires =
        List.map (fun (need : Selection.requirement) -> need.target) r.requires
      in
      let source =
        Workspace.bind ~owner:r.package ~directory ~requires manifest
      in
      let paths =
        List.filter_map
          (fun (p, text) ->
            if p = Workspace.manifest then None
            else Some (Filename.concat directory p, text))
          files
      in
      (source, paths))
    (List.assoc_opt Workspace.manifest files)

let load ~library ~root:(root, own) ~dependencies =
  let dependencies, files = List.split dependencies in
  let sources = own @ List.concat files in
  let read path =
    List.assoc_opt path sources |> Option.to_result ~none:"not selected"
  in
  let list dir =
    let rec child path =
      let parent = Filename.dirname path in
      if parent = dir then Some (Filename.basename path)
      else if parent = path then None
      else child parent
    in
    List.filter_map (fun (path, _) -> child path) sources
    |> List.sort_uniq compare
  in
  let files = Loader.{ read; list; workspace = None } in
  Loader.load_selected ~library ~files ~root ~dependencies
