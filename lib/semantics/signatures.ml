open Frontend
open Checked

let rec typ (ty : ty) =
  match ty with
  | Int -> "Int"
  | Dec -> "Dec"
  | Float -> "Float"
  | String -> "String"
  | Char -> "Char"
  | Bytes -> "Bytes"
  | Named (name, []) -> name
  | Named (name, arguments) ->
      Printf.sprintf "%s<%s>" name (String.concat ", " (List.map typ arguments))
  | Variable name -> name
  | Function (params, groups, result) ->
      Printf.sprintf "(%s)%s -> %s"
        (String.concat ", " (List.map typ params))
        (Types.uses groups) (typ result)

let where constraints bounds =
  let need (variable, need) =
    Printf.sprintf "%s : %s" variable (Types.constraint_name need)
  in
  let fits (variable, groups) =
    Printf.sprintf "%s fits (%s)" variable (String.concat ", " groups)
  in
  match List.map need constraints @ List.map fits bounds with
  | [] -> ""
  | clauses -> " where " ^ String.concat ", " clauses

(* A type declaration, whole or without what follows its name. One with a
   single constructor is a line. One with more has a line for each below its
   own, with the [|] that starts it, which is how a file is laid out. *)
let written_type ~constructors (declaration : type_declaration) =
  let name =
    match declaration.parameters with
    | [] -> declaration.name
    | parameters ->
        Printf.sprintf "%s<%s>" declaration.name (String.concat ", " parameters)
  in
  let written ({ name; fields; arguments } : constructor_declaration) =
    let types = List.map typ arguments in
    let parts =
      match fields with
      | [] -> types
      | _ ->
          List.map2
            (fun field ty -> Printf.sprintf "%s : %s" field ty)
            fields types
    in
    match parts with
    | [] -> name
    | _ -> Printf.sprintf "%s(%s)" name (String.concat ", " parts)
  in
  let signature =
    match declaration.constructors with
    | _ when not constructors -> Printf.sprintf "type %s" name
    | [ only ] -> Printf.sprintf "type %s = %s" name (written only)
    | several ->
        String.concat "\n"
          (Printf.sprintf "type %s =" name
          :: List.map (fun each -> "  | " ^ written each) several)
  in
  let signature =
    match declaration.invariant_parameters with
    | [] -> signature
    | parameters ->
        signature ^ "\n# invariant: " ^ String.concat ", " parameters
  in
  match declaration.equality with
  | Some (Derived needs) -> signature ^ "\n# derives Eq" ^ where needs []
  | Some (Implemented _) | None -> signature

let parameter (param : Ast.param) ty =
  Printf.sprintf "%s%s : %s"
    (if param.named then "~" else "")
    param.name.node (typ ty)

let write_value name params (ty : ty) =
  match (params, ty) with
  | Some params, Function (param_types, groups, result) ->
      Printf.sprintf "fun %s(%s)%s : %s" name
        (String.concat ", " (List.map2 parameter params param_types))
        (Types.uses groups) (typ result)
  | _, ty -> Printf.sprintf "%s : %s" name (typ ty)

let value name (v : value_type) =
  write_value name v.params v.typ ^ where v.constraints v.effect_bounds

(* Use the same variable names as at a call, but omit the requirement
   introduced by the enclosing group or constraint. *)
let member bindings (op : Ast.operation) =
  let name = op.name.node in
  let v = Hashtbl.find bindings name in
  match v.typ with
  | Function (args, _, result) ->
      write_value name v.params (Function (args, [], result))
  | _ -> assert false

let effect_group bindings (group : Ast.effect_decl) =
  let name = group.name.node in
  match group.operations with
  | [] -> "foreign effect " ^ name
  | operations ->
      let lines = List.map (fun op -> "  " ^ member bindings op) operations in
      String.concat "\n" ((("effect " ^ name ^ " =") :: lines) @ [ "end" ])

let capability bindings (decl : Ast.capability) =
  Printf.sprintf "constraint %s<%s> =\n  %s\nend" decl.name.node
    decl.parameter.node
    (member bindings decl.member)

let written_implementation (impl : Ast.implementation) =
  let where =
    match impl.constraints with
    | [] -> ""
    | constraints ->
        let clause = function
          | Ast.TypeConstraint { variable; constraint_name } ->
              variable.node ^ " : "
              ^ (Ast.constraint_source constraint_name).node
          | Fits _ -> assert false
        in
        " where " ^ String.concat ", " (List.map clause constraints)
  in
  Printf.sprintf "implement %s for %s%s"
    (Ast.constraint_source impl.capability).node
    (Ast.type_expr_source impl.target)
    where

let file (checked : file) =
  let bindings = Hashtbl.of_seq (List.to_seq checked.bindings) in
  let types = Hashtbl.create 16 in
  List.iter
    (fun (t : type_declaration) -> Hashtbl.add types t.name t)
    checked.type_declarations;
  let term decl =
    let name = (Ast.decl_name decl).node in
    value name (Hashtbl.find bindings name)
  in
  let definition = function
    | Ast.Term d -> Some (term d)
    | Type d ->
        Some (written_type ~constructors:true (Hashtbl.find types d.name.node))
    | Effect d -> Some (effect_group bindings d)
    | Capability d -> Some (capability bindings d)
    | Implementation impl ->
        let provider =
          match impl.provider with None -> "" | Some p -> " = " ^ p.node
        in
        Some (written_implementation impl ^ provider)
    | Foreign _ -> None
  in
  match checked.syntax with
  | Some p -> List.filter_map definition (Ast.definitions p)
  | None ->
      (* Synthetic functions for the two sides of an example and its comparison
         can start at the same point. Keep creation order for ties. *)
      let start (d : Ast.decl) = d.location.span.start in
      List.stable_sort
        (fun a b -> Int.compare (start a) (start b))
        checked.functions
      |> List.map term

type documented = { name : string; declaration : string; doc : Ast.doc option }

let documented (checked : file) name declaration =
  { name; declaration; doc = List.assoc_opt name checked.docs }

(* All named declarations except types, which can hide constructors. *)
let written_declarations (checked : file) =
  let bindings = Hashtbl.of_seq (List.to_seq checked.bindings) in
  List.map (fun (name, v) -> (name, value name v)) checked.bindings
  @ List.map
      (fun (g : Ast.effect_decl) -> (g.name.node, effect_group bindings g))
      checked.effect_declarations
  @ List.map
      (fun (c : Ast.capability) -> (c.name.node, capability bindings c))
      checked.capabilities

let declarations (checked : file) =
  List.map
    (fun (name, line) -> documented checked name line)
    (written_declarations checked)
  @ List.map
      (fun (decl : type_declaration) ->
        let signature = written_type ~constructors:true decl in
        let local =
          match decl.equality with
          | Some (Implemented impl) ->
              signature ^ "\n" ^ written_implementation impl
          | _ -> signature
        in
        documented checked decl.name local)
      checked.type_declarations

(* A type has one entry regardless of its constructors. An operation or a
   constraint member has its own entry, in addition to the group's. *)
let map_reference (checked : file) ~entry ~typ listed =
  let expand = function
    | Ast.ExposedValue name -> [ entry name.node ]
    | ExposedUpper { name; members; _ } -> (
        let name = name.node in
        let capability (c : Ast.capability) = c.name.node = name in
        let group (e : Ast.effect_decl) = e.name.node = name in
        match
          ( List.find_opt capability checked.capabilities,
            List.find_opt group checked.effect_declarations )
        with
        | Some c, _ -> [ entry name; entry c.member.name.node ]
        | None, Some group ->
            entry name
            :: List.map
                 (fun (op : Ast.operation) -> entry op.name.node)
                 group.operations
        | None, None -> [ typ name ~constructors:members ])
  in
  List.concat_map expand listed

let public_docs (checked : file) =
  let docs = Hashtbl.of_seq (List.to_seq checked.docs) in
  let entry = Hashtbl.find_opt docs in
  map_reference checked ~entry
    ~typ:(fun name ~constructors:_ -> entry name)
    (Option.value ~default:[] checked.listed)

let reference (checked : file) =
  Option.map
    (fun listed ->
      let declarations =
        Hashtbl.of_seq (List.to_seq (written_declarations checked))
      in
      let document name declaration =
        let implementations =
          List.filter_map
            (fun impl ->
              if impl.public_on = Some name then
                Some (written_implementation impl.declaration)
              else None)
            checked.implementations
        in
        documented checked name
          (String.concat "\n" (declaration :: implementations))
      in
      let entry name = document name (Hashtbl.find declarations name) in
      let typ name ~constructors =
        let declaration =
          List.find
            (fun (decl : type_declaration) -> decl.name = name)
            checked.type_declarations
        in
        document name (written_type ~constructors declaration)
      in
      map_reference checked ~entry ~typ listed)
    checked.listed
