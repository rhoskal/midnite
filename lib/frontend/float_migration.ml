let rounding_mode = function
  | "round" -> Some "NearestAway"
  | "floor" -> Some "Floor"
  | "ceiling" -> Some "Ceiling"
  | _ -> None

let import_hint ~imports (import : Ast.import) =
  let already name =
    List.find_map
      (fun (i : Ast.import) ->
        if i.module_name.node <> name then None
        else Some (match i.alias with Some alias -> alias.node | None -> name))
      imports
  in
  let called, change =
    match (already "Float64", import.alias) with
    | Some f, _ -> (f, Printf.sprintf "leave this import out and use `%s`" f)
    | None, Some f ->
        (f.node, Printf.sprintf "write `import Float64 as %s`" f.node)
    | None, None -> ("Float64", "write `import Float64`")
  in
  let hint =
    "the standard module `Float` was replaced by `Float64`: " ^ change
  in
  (* A function with an implicit rounding rule can't simply be listed in
     the new import. Show how to replace the first such name. *)
  let conversion item =
    let name = (Ast.exposed_name item).node in
    Option.map (fun mode -> (name, mode)) (rounding_mode name)
  in
  match List.find_map conversion import.exposing with
  | None -> hint
  | Some (name, mode) ->
      let rounding, add =
        match already "Rounding" with
        | Some r -> (r, "")
        | None -> ("Rounding", "add `import Rounding`, ")
      in
      Printf.sprintf
        "%s; %sreplace `%s(x)` with `%s.to_int(x, ~rounding = %s.%s)` and \
         handle `None`"
        hint add name called rounding mode
