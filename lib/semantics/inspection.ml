open Frontend

type branch = {
  tag : string;
  labels : string list;
  parts : Evidence.argument list;
}

type view =
  | Opaque of string
  | Structural of { parameters : int list; branches : branch list }

type t = { instance : Evidence.instance; view : view }
type source = Name_only of string | Declaration of Ast.type_decl

type pending = {
  requests : Evidence.pending;
  printers : (Evidence.instance * source) list;
}

let declare instances ~opaque ~scheme declarations =
  let need = Evidence.inspectable instances in
  let requests = Evidence.create () in
  let ask ty = (ty, need) in
  (* All constructors of a type share its quantified parameters. Bind those
     once and treat each constructor like a call requiring its parts' printers.
     In particular, do not unfold the types of those parts here. *)
  let structural provider (decl : Ast.type_decl) =
    let signature (c : Ast.constructor_decl) =
      match scheme c.name.node with
      | Types.Function (parts, _, Named (_, parameters)) -> (parts, parameters)
      | _ -> invalid_arg "Inspection: not a constructor"
    in
    let _, parameters = signature (List.hd decl.constructors) in
    Evidence.bind requests decl.location (List.map ask parameters);
    List.iter
      (fun (c : Ast.constructor_decl) ->
        let parts, _ = signature c in
        Evidence.ask requests ~enclosing:[ decl.location ] ~inside:[ provider ]
          c.name.location
          (Use (List.map ask parts)))
      decl.constructors
  in
  let automatic (decl : Ast.type_decl) =
    let head = decl.name.node in
    match Evidence.find instances need head with
    | Some _ -> None
    | None ->
        let provider = "$inspect$" ^ head in
        let source, needs =
          match opaque head with
          | Some name -> (Name_only name, [])
          | None ->
              structural provider decl;
              (Declaration decl, [ need ])
        in
        let parameters = List.map (fun _ -> needs) decl.params in
        let instance =
          { Evidence.head; need; parameters; provider; from_module = None }
        in
        Some (instance, source)
  in
  let printers = List.filter_map automatic declarations in
  let instances =
    List.fold_left (fun all (i, _) -> Evidence.add all i) instances printers
  in
  (instances, { requests; printers })

let bindings pending =
  List.map (fun (i, _) -> i.Evidence.provider) pending.printers

let resolve pending instances ~mention =
  let evidence = Evidence.resolve pending.requests instances ~mention in
  let lookup entries =
    let table = Hashtbl.of_seq (List.to_seq entries) in
    fun at -> Option.value ~default:[] (Hashtbl.find_opt table at)
  in
  let parameters = lookup evidence.parameters
  and arguments = lookup evidence.arguments in
  let branch (c : Ast.constructor_decl) =
    {
      tag = c.name.node;
      labels = Ast.field_names c;
      parts = arguments c.name.location;
    }
  in
  List.map
    (fun (instance, source) ->
      let view =
        match source with
        | Name_only name -> Opaque name
        | Declaration decl ->
            Structural
              {
                parameters = parameters decl.location;
                branches = List.map branch decl.constructors;
              }
      in
      { instance; view })
    pending.printers
