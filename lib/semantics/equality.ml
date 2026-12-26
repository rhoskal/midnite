open Frontend
module Names = Set.Make (String)

type blocked = {
  head : string;
  constructor : string;
  missing : Types.need;
  lacking : Types.t;
}

type 'a provider = {
  instance : Evidence.instance;
  parameters : int list;
  branches : (string * 'a) list;
}

type fields =
  | Same
  | Check of Evidence.argument * fields
  | Tail of Evidence.argument
  | Recur

type t = fields provider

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

let derive ~scheme ~evidence instances declarations =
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
  (* Only now bind the final requirements, in exactly the order a caller
     supplies them. A branch requests one operation per field. *)
  let prepare node (instance : Evidence.instance) =
    let scope = Evidence.scope () in
    let parameters =
      Evidence.bind evidence scope (Evidence.inputs instance node.variables)
    in
    let branch (tag, parts) =
      let needs = List.map (fun ty -> (ty, Types.Eq)) parts in
      let use =
        Evidence.ask evidence ~enclosing:[ scope ] ~inside:[ instance.provider ]
          instance.declared_at (Use needs)
      in
      (tag, use)
    in
    { instance; parameters; branches = List.map branch node.branches }
  in
  let ready node = Option.map (prepare node) node.rule in
  (List.filter_map ready nodes, List.rev !failures)

let resolve evidence (provider : Evidence.use provider) =
  (* Even a recursive use can change the arguments, e.g. T<List<a>>.
     Loop locally only if every operation is passed straight through. *)
  let self =
    Evidence.Provided
      {
        from_module = None;
        provider = provider.instance.provider;
        arguments = List.map (fun id -> Evidence.Bound id) provider.parameters;
      }
  in
  let rec fields = function
    | [] -> Same
    | [ last ] -> if last = self then Recur else Tail last
    | arg :: rest -> Check (arg, fields rest)
  in
  let branch (tag, use) = (tag, fields (Evidence.arguments evidence use)) in
  { provider with branches = List.map branch provider.branches }
