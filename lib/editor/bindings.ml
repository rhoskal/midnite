open Common
open Frontend
open Semantics

type site = {
  at : Location.t;
  name : string;
  definition : Location.t;
  shorthand : Location.t option;
}

type permission = Editable | Fixed | Package_api
type declaration = { clients : Module_id.t option; permission : permission }

type t = {
  sites : site list;
  declarations : (Location.t, declaration) Hashtbl.t;
  predicates : Location.t list;
}

let local = { clients = None; permission = Editable }

let collect ~physical files =
  let sites = ref [] and declarations = Hashtbl.create 64 in
  let predicates = ref [] in
  let file (file : Type_checker.checked) =
    Core.bindings file.core
    |> Seq.iter (fun binding ->
        if Core.is_predicate binding then
          predicates := physical binding.location :: !predicates);
    let aliases = Hashtbl.create 4 in
    let syntax (p : Ast.program) =
      (* Go to Definition follows an alias to its module. A rename of the
         alias, however, changes only the binding introduced by this import. *)
      List.iter
        (fun (i : Ast.import) ->
          Option.iter
            (fun (alias : string Ast.located) ->
              match
                List.find_opt
                  (fun (o : Type_checker.occurrence) ->
                    o.name.location = alias.location)
                  file.occurrences
              with
              | None -> ()
              | Some o ->
                  Hashtbl.replace aliases o.definition alias;
                  (* An alias must not clash with any module in a client's program. *)
                  Hashtbl.replace declarations (physical alias.location)
                    {
                      local with
                      clients = (if file.standard then None else file.name);
                    })
            i.alias)
        p.imports;
      let exposed name =
        List.mem name (Option.value ~default:[] file.exposed)
      in
      let listed name =
        List.exists
          (fun x -> (Ast.exposed_name x).node = name)
          (Option.value ~default:[] file.listed)
      in
      let declare ?(editable = true) public (name : string Ast.located) =
        let at = physical name.location in
        let clients = if public && not file.standard then file.name else None in
        let permission =
          if (not editable) || (file.standard && public) then Fixed
          else if file.package_export && public then Package_api
          else Editable
        in
        Hashtbl.replace declarations at { clients; permission };
        sites :=
          { at; name = name.node; definition = at; shorthand = None } :: !sites
      in
      let fn ?(editable = true) (name : string Ast.located) params =
        let public = exposed name.node in
        declare ~editable public name;
        List.iter
          (fun (p : Ast.param) ->
            if p.named then declare ~editable public p.name)
          params
      in
      let operation (op : Ast.operation) = fn op.name op.params in
      Option.iter
        (fun (h : Ast.header) -> declare ~editable:false true h.module_name)
        p.header;
      List.iter
        (fun (d : Ast.type_decl) ->
          declare (listed d.name.node) d.name;
          List.iter
            (fun (c : Ast.constructor_decl) ->
              let public = exposed c.name.node in
              declare public c.name;
              List.iter
                (fun (f : Ast.field_decl) ->
                  Option.iter (declare public) f.name)
                c.fields)
            d.constructors)
        p.types;
      List.iter
        (fun (d : Ast.effect_decl) ->
          declare (listed d.name.node) d.name;
          List.iter operation d.operations)
        p.effects;
      List.iter
        (fun (d : Ast.capability) ->
          declare (listed d.name.node) d.name;
          operation d.member)
        p.capabilities;
      List.iter
        (fun (d : Ast.foreign_decl) -> fn ~editable:false d.name d.params)
        p.foreign;
      List.iter
        (fun (d : Ast.decl) ->
          match d.node with
          | Function { name; params; _ } -> fn name params
          | Value { name; _ } ->
              declare ~editable:(name.node <> "main") (exposed name.node) name)
        p.declarations
    in
    Option.iter syntax file.syntax;
    List.iter
      (fun (o : Type_checker.occurrence) ->
        let at = physical o.name.location in
        let definition =
          match Hashtbl.find_opt aliases o.definition with
          | Some alias when alias.node = o.name.node -> physical alias.location
          | _ -> physical o.definition
        in
        if at = definition && not (Hashtbl.mem declarations at) then
          Hashtbl.add declarations at local;
        sites :=
          {
            at;
            name = o.name.node;
            definition;
            shorthand = Option.map physical o.shorthand;
          }
          :: !sites)
      file.occurrences
  in
  List.iter file files;
  {
    sites = List.sort_uniq compare !sites;
    declarations;
    predicates = !predicates;
  }

let find t ~path ~offset =
  List.find_opt
    (fun { at; _ } ->
      at.filename = path && at.span.start <= offset && offset < at.span.stop)
    t.sites

let declaration t at = Hashtbl.find_opt t.declarations at

let mentions t definition =
  List.filter
    (fun s -> s.definition = definition || s.shorthand = Some definition)
    t.sites

(* A successful recheck alone doesn't prove that a name hasn't been captured.
   Pair the old and new identifiers in source order, counting a shorthand as
   its label followed by its value on both sides. Only the selected binding's
   spelling can differ. Map declaration tokens first to allow forward uses. *)
let preserved before after ~definition ~name =
  let expand s =
    match s.shorthand with
    | None -> [ s ]
    | Some label -> [ { s with definition = label }; s ]
  in
  let old = List.concat_map expand before.sites
  and fresh = List.concat_map expand after.sites in
  let moved = Hashtbl.create 64 in
  let same (x : site) (y : site) =
    let declares = x.at = x.definition in
    if declares then Hashtbl.replace moved x.at y.at;
    x.at.filename = y.at.filename
    && declares = (y.at = y.definition)
    (* A trailing question mark is also a Bool annotation. It must not
       specialize a generic result or be the only thing keeping it Bool. *)
    && ((not declares)
       || Ast.is_predicate x.name = Ast.is_predicate y.name
       || (List.mem x.at before.predicates && List.mem y.at after.predicates))
    && y.name = if x.definition = definition then name else x.name
  in
  let resolves (x : site) (y : site) =
    let target =
      Option.value ~default:x.definition (Hashtbl.find_opt moved x.definition)
    in
    y.definition = target
  in
  List.compare_lengths old fresh = 0
  && List.for_all2 same old fresh
  && List.for_all2 resolves old fresh
