open Frontend

type branch = { tag : string; parts : Evidence.argument list }

type t = {
  instance : Evidence.instance;
  parameters : int list;
  branches : branch list;
}

type pending = {
  instances : Evidence.instances;
  requests : Evidence.pending;
  providers : (Evidence.instance * int list * (string * Evidence.use) list) list;
}

let declare ~scheme instances declarations =
  let requests = Evidence.create () in
  let ask ty = (ty, Types.Eq) in
  let signature (c : Ast.constructor_decl) =
    match scheme c.name.node with
    | Types.Function (parts, _, Named (_, parameters)) -> (parts, parameters)
    | _ -> invalid_arg "Equality: not a constructor"
  in
  let structural instances (decl : Ast.type_decl) =
    let head = decl.name.node in
    let provider = "$eq$" ^ head in
    (* The constructors share the declaration's quantified variables. Bind
       them once. Ask about the fields without unfolding any named type. *)
    let _, variables = signature (List.hd decl.constructors) in
    let scope = Evidence.scope () in
    let parameters = Evidence.bind requests scope (List.map ask variables) in
    let branch (c : Ast.constructor_decl) =
      let parts, _ = signature c in
      let use =
        Evidence.ask requests ~enclosing:[ scope ] ~inside:[ provider ]
          c.location
          (Use (List.map ask parts))
      in
      (c.name.node, use)
    in
    let instance =
      {
        Evidence.head;
        declared_at = decl.name.location;
        need = Eq;
        parameters = List.map (fun _ -> [ Types.Eq ]) variables;
        provider;
        from_module = None;
      }
    in
    ( Evidence.add instances instance,
      (instance, parameters, List.map branch decl.constructors) )
  in
  let instances, providers =
    List.fold_left_map structural instances declarations
  in
  (instances, { instances; requests; providers })

let bindings pending =
  List.map (fun (i, _, _) -> i.Evidence.provider) pending.providers

let resolve pending ~mention =
  let evidence = Evidence.resolve pending.requests pending.instances ~mention in
  let branch (tag, use) = { tag; parts = Evidence.arguments evidence use } in
  List.map
    (fun (instance, parameters, branches) ->
      { instance; parameters; branches = List.map branch branches })
    pending.providers
