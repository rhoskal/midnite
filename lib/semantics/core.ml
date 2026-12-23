open Common
open Frontend

type id = { owner : string option; index : int }
type variable = string option * int

type ty =
  | Int
  | Float
  | String
  | Char
  | Data of string * ty list
  | Variable of variable
  | Arrow of ty list * Requirements.group list * ty

type constructor = {
  owner : string option;
  name : string;
  only : bool;
  typ : ty;
}

type kind =
  | Value
  | Function
  | Foreign of int
  | Operation of { group : string; slot : int }

type suspension = Immediate | May_suspend
type invocation = { handlers : bool; suspension : suspension }

let pure = { handlers = false; suspension = Immediate }
let general = { handlers = true; suspension = May_suspend }

type binding = {
  id : id;
  name : string;
  location : Location.t;
  kind : kind;
  typ : ty;
  invocation : invocation;
  parameters : int list;
}

type reference = {
  binding : binding;
  typ : ty;
  evidence : Evidence.argument list;
}

type target = Named of reference | Constructor of constructor | Computed

(* This index only connects the original parsed nodes to their resolutions.
   Two nodes at the same location need not be the same node. *)
module Nodes (N : sig
  type t
end) =
Hashtbl.Make (struct
  type t = N.t Ast.located

  let equal = ( == )
  let hash (node : t) = Hashtbl.hash node.location.span
end)

module Names = Nodes (String)

module Expressions = Nodes (struct
  type t = Ast.expr_node
end)

type t = {
  bindings : binding Names.t;
  references : reference Expressions.t;
  constructors : constructor Names.t;
  types : ty Expressions.t;
  fields : int Names.t;
  orderings : Evidence.argument Expressions.t;
  providers : (int list * reference) Names.t;
}

let binding file token = Names.find file.bindings token
let bindings file = Names.to_seq_values file.bindings

let is_predicate (binding : binding) =
  match (binding.kind, binding.typ) with
  | (Function | Foreign _ | Operation _), Arrow (_, _, Data ("Bool", [])) ->
      true
  | _ -> false

let reference file expr = Expressions.find file.references expr
let constructor file token = Names.find file.constructors token
let field_index file label = Names.find file.fields label
let ordering file expr = Expressions.find_opt file.orderings expr
let provider file name = Names.find file.providers name

let type_of file (expr : Ast.expr) =
  match expr.node with
  | Int _ -> Int
  | Float _ -> Float
  | String _ -> String
  | Char _ -> Char
  | Var _ | QualifiedVar _ -> (reference file expr).typ
  | Constructor name | QualifiedConstructor { name; _ } ->
      (constructor file name).typ
  | _ -> Expressions.find file.types expr

let callee file (expr : Ast.expr) =
  match expr.node with
  | Var _ | QualifiedVar _ ->
      let use = reference file expr in
      (Named use, use.binding.invocation)
  | Constructor name | QualifiedConstructor { name; _ } ->
      (Constructor (constructor file name), pure)
  | _ -> (Computed, general)

type source = Local of string Ast.located | Imported of binding

type pending = {
  mutable definitions : (string Ast.located * kind * Types.t * int list) list;
  mutable uses : (Ast.expr * source * Types.t * Evidence.use) list;
  mutable orders : (Ast.expr * Evidence.use) list;
  mutable implementations :
    (string Ast.located * int list * source * Types.t * Evidence.use) list;
  mutable constructions :
    (string Ast.located * string option * bool * Types.t) list;
  mutable expressions : (Ast.expr * Types.t) list;
  mutable fields : (string Ast.located * int) list;
}

let create () =
  {
    definitions = [];
    uses = [];
    expressions = [];
    fields = [];
    orders = [];
    implementations = [];
    constructions = [];
  }

let define ?(parameters = []) p name kind ty =
  p.definitions <- (name, kind, ty, parameters) :: p.definitions

let refer p expr source ty evidence =
  p.uses <- (expr, source, ty, evidence) :: p.uses

let implement p name ~parameters source ty evidence =
  p.implementations <-
    (name, parameters, source, ty, evidence) :: p.implementations

let construct p name ~owner ~only ty =
  p.constructions <- (name, owner, only, ty) :: p.constructions

let order p expr evidence = p.orders <- (expr, evidence) :: p.orders
let field p label index = p.fields <- (label, index) :: p.fields

let record p (expr : Ast.expr) ty =
  match expr.node with
  | Int _ | Float _ | String _ | Char _ | Var _ | QualifiedVar _ | Constructor _
  | QualifiedConstructor _ ->
      ()
  | _ -> p.expressions <- (expr, ty) :: p.expressions

let freeze ~owner ~known_as =
  let constants = Hashtbl.create 16 in
  let constant name =
    match Hashtbl.find_opt constants name with
    | Some ty -> ty
    | None ->
        let ty = Data (known_as name, []) in
        Hashtbl.add constants name ty;
        ty
  in
  fun requirements ->
    let rec copy ty =
      match Types.resolve ty with
      | Int -> Int
      | Float -> Float
      | String -> String
      | Char -> Char
      | Variable
          { contents = Unsolved (_, p) | Rigid (_, _, p) | Quantified (_, p) }
        ->
          Variable (owner, p.number)
      | Variable _ -> assert false
      | Named (name, []) -> constant name
      | Named (name, arguments) -> Data (known_as name, List.map copy arguments)
      | Function (params, invocation, result) ->
          let groups =
            match invocation with
            | Uses (groups, _) -> groups
            | Row row -> requirements row.id
          in
          let params = List.map copy params in
          Arrow
            (params, List.map (Requirements.rename known_as) groups, copy result)
    in
    copy

let finish ~owner ~known_as ~pure:immediate pending =
  let freeze = freeze ~owner ~known_as in
  let immediate =
    Names.of_seq (Seq.map (fun name -> (name, ())) (List.to_seq immediate))
  in
  let file =
    {
      bindings = Names.create 32;
      references = Expressions.create 32;
      constructors = Names.create 16;
      types = Expressions.create 32;
      fields = Names.create 16;
      orderings = Expressions.create 16;
      providers = Names.create 8;
    }
  in
  let declare copy ((name : string Ast.located), kind, ty, parameters) =
    let id = { owner; index = Names.length file.bindings } in
    let location = name.location in
    let invocation = if Names.mem immediate name then pure else general in
    Names.add file.bindings name
      {
        id;
        name = name.node;
        location;
        kind;
        typ = copy ty;
        invocation;
        parameters;
      }
  in
  let resolve copy evidence source ty use =
    let binding =
      match source with Local name -> binding file name | Imported b -> b
    in
    let typ =
      match binding.kind with
      | Value | Operation _ -> binding.typ
      | Function | Foreign _ -> copy ty
    in
    { binding; typ; evidence = Evidence.arguments evidence use }
  in
  List.iter
    (fun (p, evidence, requirements) ->
      let copy = freeze requirements in
      let resolve = resolve copy evidence in
      List.iter (declare copy) (List.rev p.definitions);
      List.iter
        (fun (expr, source, ty, use) ->
          Expressions.add file.references expr (resolve source ty use))
        p.uses;
      List.iter
        (fun (name, parameters, source, ty, use) ->
          Names.add file.providers name (parameters, resolve source ty use))
        p.implementations;
      List.iter
        (fun (token, owner, only, ty) ->
          Names.add file.constructors token
            { owner; name = token.node; only; typ = copy ty })
        p.constructions;
      List.iter
        (fun (expr, use) ->
          match Evidence.arguments evidence use with
          | [] -> ()
          | [ order ] -> Expressions.add file.orderings expr order
          | _ -> invalid_arg "Core: multiple orders for one comparison")
        p.orders;
      List.iter
        (fun (label, index) -> Names.add file.fields label index)
        p.fields;
      List.iter
        (fun (expr, ty) -> Expressions.add file.types expr (copy ty))
        p.expressions)
    pending;
  file
