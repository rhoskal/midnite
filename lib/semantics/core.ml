open Common
open Frontend

type id = { owner : string option; index : int }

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
  invocation : invocation;
  parameters : int list;
}

type reference = { binding : binding; evidence : Evidence.argument list }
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

type t = { bindings : binding Names.t; references : reference Expressions.t }

let binding file token = Names.find file.bindings token
let reference file expr = Expressions.find file.references expr

let callee file (expr : Ast.expr) =
  match expr.node with
  | Var _ | QualifiedVar _ ->
      let use = reference file expr in
      (Named use, use.binding.invocation)
  | Constructor _ | QualifiedConstructor _ -> (Constructor, pure)
  | _ -> (Computed, general)

type source = Local of string Ast.located | Imported of binding

type pending = {
  mutable definitions : (string Ast.located * kind) list;
  mutable uses : (Ast.expr * source) list;
}

let create () = { definitions = []; uses = [] }
let define p name kind = p.definitions <- (name, kind) :: p.definitions
let refer p expr source = p.uses <- (expr, source) :: p.uses

let finish ~owner ~pure:immediate ~(evidence : Evidence.t) pending =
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
    { bindings = Names.create 32; references = Expressions.create 32 }
  in
  let declare ((name : string Ast.located), kind) =
    let id = { owner; index = Names.length file.bindings } in
    let location = name.location in
    let invocation = if Names.mem immediate name then pure else general in
    Names.add file.bindings name
      {
        id;
        name = name.node;
        location;
        kind;
        invocation;
        parameters = parameters location;
      }
  in
  let resolve ((expr : Ast.expr), source) =
    let binding =
      match source with Local name -> binding file name | Imported b -> b
    in
    Expressions.add file.references expr
      { binding; evidence = arguments expr.location }
  in
  List.iter
    (fun p ->
      List.iter declare (List.rev p.definitions);
      List.iter resolve p.uses)
    pending;
  file
