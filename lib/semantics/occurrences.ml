open Common
open Frontend

type sources = {
  headers : (string, Location.t) Hashtbl.t;
  members : (string option * string, Location.t) Hashtbl.t;
  constructors : (string option * string, Location.t) Hashtbl.t;
  fields : (Location.t * string, Location.t) Hashtbl.t;
  params : (Location.t, Ast.param list) Hashtbl.t;
}

let parameters_of sources at params = Hashtbl.replace sources.params at params

(* Keys here are program-wide names, not the spelling at a use. In particular
   [Box], [B.Box] and [Geometry.Box.Box] can all denote the same constructor. *)
let sources programs =
  let sites =
    {
      headers = Hashtbl.create 16;
      members = Hashtbl.create 64;
      constructors = Hashtbl.create 16;
      fields = Hashtbl.create 16;
      params = Hashtbl.create 64;
    }
  in
  let file (own, (program : Ast.program)) =
    let member (name : string Ast.located) =
      Hashtbl.replace sites.members (own, name.node) name.location
    in
    let fn (name : string Ast.located) params =
      member name;
      parameters_of sites name.location params
    in
    let operation (op : Ast.operation) = fn op.name op.params in
    Option.iter
      (fun (h : Ast.header) ->
        Hashtbl.replace sites.headers h.module_name.node h.module_name.location)
      program.header;
    List.iter
      (fun (d : Ast.type_decl) ->
        member d.name;
        List.iter
          (fun (c : Ast.constructor_decl) ->
            Hashtbl.replace sites.constructors (own, c.name.node)
              c.name.location;
            List.iter
              (fun (f : Ast.field_decl) ->
                Option.iter
                  (fun (n : string Ast.located) ->
                    Hashtbl.replace sites.fields (c.name.location, n.node)
                      n.location)
                  f.name)
              c.fields)
          d.constructors)
      program.types;
    List.iter
      (fun (g : Ast.effect_decl) ->
        member g.name;
        List.iter operation g.operations)
      program.effects;
    List.iter
      (fun (c : Ast.capability) ->
        member c.name;
        operation c.member)
      program.capabilities;
    List.iter (fun (f : Ast.foreign_decl) -> fn f.name f.params) program.foreign;
    List.iter
      (fun (d : Ast.decl) ->
        match d.node with
        | Function { name; params; _ } -> fn name params
        | Value { name; _ } -> member name)
      program.declarations
  in
  List.iter file programs;
  sites

type obligations =
  | Plain
  | At of Location.t * (Types.t * Types.need) list
  | Recursive

type item = {
  name : string Ast.located;
  definition : Location.t;
  typ : Types.t option;
  obligations : obligations;
  params : Ast.param list option;
  enclosing : (string * Types.t) list;
}

type collection = {
  sources : sources;
  own : string option;
  enclosing : (string * Types.t) list;
  items : (Location.t, item) Hashtbl.t;
  labels : (Location.t, Location.t) Hashtbl.t;
  numbers :
    (Ast.number Ast.located * Types.t * (string * Types.t) list) list ref;
}

type t = collection option

let disabled = None
let enabled = Option.is_some

let inside t name ty =
  Option.map (fun c -> { c with enclosing = (name, ty) :: c.enclosing }) t

type target =
  | Binding of Location.t
  | Module of string
  | Member of string option
  | Constructor of string option
  | Field of string option * string
  | Parameter of Location.t

let unqualified key =
  match String.rindex_opt key '.' with
  | None -> key
  | Some i -> String.sub key (i + 1) (String.length key - i - 1)

let owner own = function None -> own | Some _ as from -> from

let declared_parameters t ~from name =
  let ( let* ) = Option.bind in
  let* c = t in
  let* at =
    Hashtbl.find_opt c.sources.members (owner c.own from, unqualified name)
  in
  Hashtbl.find_opt c.sources.params at

let constructor_at t ~from name =
  Option.bind t (fun c ->
      Hashtbl.find_opt c.sources.constructors
        (owner c.own from, unqualified name))

let record ?typ ?(obligations = Plain) ?(shorthand = false) t
    (name : string Ast.located) target =
  match t with
  | None -> ()
  | Some { sources; own; items; enclosing; labels; _ } ->
      let key = unqualified name.node in
      let label at = Hashtbl.find_opt sources.fields (at, key) in
      let definition =
        match target with
        | Binding at -> Some at
        | Module id -> Hashtbl.find_opt sources.headers id
        | Member from -> Hashtbl.find_opt sources.members (owner own from, key)
        | Constructor from -> constructor_at t ~from key
        | Field (from, constructor) ->
            Option.bind (constructor_at t ~from constructor) label
        | Parameter at ->
            let ( let* ) = Option.bind in
            let* callee = Hashtbl.find_opt items at in
            let* params = callee.params in
            let* param =
              List.find_opt (fun (p : Ast.param) -> p.name.node = key) params
            in
            Some param.name.location
      in
      (* A signature can be checked more than once, but its tokens occur once. *)
      Option.iter
        (fun definition ->
          if shorthand then Hashtbl.replace labels name.location definition
          else
            let params = Hashtbl.find_opt sources.params definition in
            let name =
              match target with
              | Module _ -> name
              | _ -> { name with node = key }
            in
            Hashtbl.replace items name.location
              { name; definition; typ; obligations; params; enclosing })
        definition

let declare ?typ t (name : string Ast.located) =
  if name.node <> Ast.unused then record ?typ t name (Binding name.location)

let parameters t at params =
  Option.iter (fun c -> parameters_of c.sources at params) t

let create sources own (program : Ast.program) =
  let t =
    Some
      {
        sources;
        own;
        items = Hashtbl.create 64;
        labels = Hashtbl.create 8;
        numbers = ref [];
        enclosing = [];
      }
  in
  let exposing from =
    List.iter (fun item -> record t (Ast.exposed_name item) (Member from))
  in
  Option.iter (fun (h : Ast.header) -> exposing None h.exposing) program.header;
  List.iter
    (fun (i : Ast.import) ->
      if not i.by_default then begin
        let module_ = Module i.module_name.node in
        record t i.module_name module_;
        Option.iter (fun alias -> record t alias module_) i.alias;
        exposing (Some i.module_name.node) i.exposing
      end)
    program.imports;
  t

let number t token ty =
  match t with
  | None -> ()
  | Some c -> c.numbers := (token, ty, c.enclosing) :: !(c.numbers)

let map_numbers f = function
  | None -> []
  | Some c ->
      List.rev_map
        (fun (token, ty, enclosing) -> (token, f ~enclosing ty))
        !(c.numbers)

let find t at = Option.bind t (fun c -> Hashtbl.find_opt c.items at)

let map f = function
  | None -> []
  | Some c ->
      Hashtbl.fold
        (fun at item acc ->
          f ~shorthand:(Hashtbl.find_opt c.labels at) item :: acc)
        c.items []
