open Frontend
module Names = Set.Make (String)

type blocked = {
  head : string;
  constructor : string;
  missing : Types.need;
  lacking : Types.t;
}

type candidate = {
  variables : Types.t list;
  branches : (string * Types.t list) list;
  mutable rule : Evidence.instance option;
  mutable users : Names.t;
  mutable queued : bool;
}

let candidate ~scheme (decl : Ast.type_decl) =
  (* One fresh copy shared by all the constructors, so accumulating needs on
     its variables never constrains a use of a constructor or pattern. *)
  let copy = Types.instance (Types.supply ()) ~level:0 ~invocation:Fun.id in
  let signature (c : Ast.constructor_decl) =
    match fst (copy (scheme c.name.node)) with
    | Function (fields, _, Named (_, variables)) -> (fields, variables)
    | _ -> invalid_arg "Equality: not a constructor"
  in
  let _, variables = signature (List.hd decl.constructors) in
  let branches =
    List.map
      (fun (c : Ast.constructor_decl) -> (c.name.node, fst (signature c)))
      decl.constructors
  in
  let head = decl.name.node in
  let rule =
    {
      Evidence.head;
      declared_at = decl.name.location;
      need = Eq;
      parameters = List.map (fun _ -> []) variables;
      provider = "$eq$" ^ head;
      from_module = None;
    }
  in
  { variables; branches; rule = Some rule; users = Names.empty; queued = false }

let derive ~scheme instances declarations =
  let rules = Hashtbl.create 16 and pending = Queue.create () in
  let schedule node =
    if not node.queued then begin
      node.queued <- true;
      Queue.add node pending
    end
  in
  let nodes =
    List.map
      (fun (decl : Ast.type_decl) ->
        let node = candidate ~scheme decl in
        Hashtbl.add rules decl.name.node node;
        schedule node;
        node)
      declarations
  in
  (* Read the current rule at the written arguments; never expand a type's
     definition at those arguments. Remember even a rule that asks nothing
     yet, including a recursive use of the rule being calculated. *)
  let requirements owner need ty =
    match (need, ty) with
    | Types.Eq, Types.Named (name, args) -> (
        match Hashtbl.find_opt rules name with
        | None -> Evidence.requirements instances need ty
        | Some other ->
            other.users <- Names.add owner other.users;
            Option.map (fun rule -> Evidence.inputs rule args) other.rule)
    | _ -> Evidence.requirements instances need ty
  in
  let failures = ref [] in
  let revise node (rule : Evidence.instance) =
    let exception Blocked of blocked in
    let requirements = requirements rule.head in
    let field constructor ty =
      match Types.outstanding ~requirements Eq ty with
      | Ok needs -> List.iter (fun (v, need) -> Types.add_need v need) needs
      | Error (missing, lacking) ->
          raise (Blocked { head = rule.head; constructor; missing; lacking })
    in
    let change next =
      node.rule <- next;
      Names.iter (fun name -> schedule (Hashtbl.find rules name)) node.users
    in
    try
      List.iter (fun (c, parts) -> List.iter (field c) parts) node.branches;
      (* Parameter order comes from the type declaration, not the order in
         which the worklist discovers prerequisites. *)
      let inputs v = List.map snd (Types.needs v) |> List.sort compare in
      let parameters = List.map inputs node.variables in
      if parameters <> rule.parameters then
        change (Some { rule with parameters })
    with Blocked reason ->
      failures := reason :: !failures;
      change None
  in
  (* Each change adds a requirement (counting the ones implied), or rules
     out equality for good. Only the users of a changed rule need another
     visit. In particular a long chain of declarations takes no full scans. *)
  while not (Queue.is_empty pending) do
    let node = Queue.take pending in
    node.queued <- false;
    Option.iter (revise node) node.rule
  done;
  (List.filter_map (fun node -> node.rule) nodes, List.rev !failures)
