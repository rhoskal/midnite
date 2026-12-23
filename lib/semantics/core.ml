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

type target = Named of reference | Constructor | Computed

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
  types : ty Expressions.t;
  fields : int Names.t;
}

let binding file token = Names.find file.bindings token
let reference file expr = Expressions.find file.references expr
let field_index file label = Names.find file.fields label

let type_of file (expr : Ast.expr) =
  match expr.node with
  | Int _ -> Int
  | Float _ -> Float
  | String _ -> String
  | Char _ -> Char
  | Var _ | QualifiedVar _ -> (reference file expr).typ
  | _ -> Expressions.find file.types expr

let callee file (expr : Ast.expr) =
  match expr.node with
  | Var _ | QualifiedVar _ ->
      let use = reference file expr in
      (Named use, use.binding.invocation)
  | Constructor _ | QualifiedConstructor _ -> (Constructor, pure)
  | _ -> (Computed, general)

type source = Local of string Ast.located | Imported of binding

type pending = {
  mutable definitions : (string Ast.located * kind * Types.t) list;
  mutable uses : (Ast.expr * source * Types.t) list;
  mutable expressions : (Ast.expr * Types.t) list;
  mutable fields : (string Ast.located * int) list;
}

let create () = { definitions = []; uses = []; expressions = []; fields = [] }
let define p name kind ty = p.definitions <- (name, kind, ty) :: p.definitions
let refer p expr source ty = p.uses <- (expr, source, ty) :: p.uses
let field p label index = p.fields <- (label, index) :: p.fields

let record p (expr : Ast.expr) ty =
  match expr.node with
  | Int _ | Float _ | String _ | Char _ | Var _ | QualifiedVar _ -> ()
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

let finish ~owner ~known_as ~pure:immediate ~(evidence : Evidence.t) pending =
  let freeze = freeze ~owner ~known_as in
  let immediate =
    Names.of_seq (Seq.map (fun name -> (name, ())) (List.to_seq immediate))
  in
  let lookup entries =
    let table = Hashtbl.of_seq (List.to_seq entries) in
    fun at -> Option.value ~default:[] (Hashtbl.find_opt table at)
  in
  let parameters = lookup evidence.parameters in
  let arguments = lookup evidence.arguments in
  let file =
    {
      bindings = Names.create 32;
      references = Expressions.create 32;
      types = Expressions.create 32;
      fields = Names.create 16;
    }
  in
  let declare copy ((name : string Ast.located), kind, ty) =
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
        parameters = parameters location;
      }
  in
  let resolve copy ((expr : Ast.expr), source, ty) =
    let binding =
      match source with Local name -> binding file name | Imported b -> b
    in
    let typ =
      match binding.kind with
      | Value | Operation _ -> binding.typ
      | Function | Foreign _ -> copy ty
    in
    Expressions.add file.references expr
      { binding; typ; evidence = arguments expr.location }
  in
  List.iter
    (fun (p, requirements) ->
      let copy = freeze requirements in
      List.iter (declare copy) (List.rev p.definitions);
      List.iter (resolve copy) p.uses;
      List.iter
        (fun (label, index) -> Names.add file.fields label index)
        p.fields;
      List.iter
        (fun (expr, ty) -> Expressions.add file.types expr (copy ty))
        p.expressions)
    pending;
  file
