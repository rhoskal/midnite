open Common
open Frontend

type kind =
  | Module
  | Type
  | Constructor
  | Field
  | Effect
  | Constraint
  | Operation
  | Implementation
  | Function
  | Value

type symbol = {
  name : string Ast.located;
  kind : kind;
  location : Location.t;
  children : symbol list;
}

let symbol ?(children = []) kind name location =
  { kind; name; location; children }

let type_decl (decl : Ast.type_decl) =
  let field (f : Ast.field_decl) =
    Option.map
      (fun (name : string Ast.located) ->
        symbol Field name (Location.merge name.location f.field_type.location))
      f.name
  in
  let constructor (c : Ast.constructor_decl) =
    symbol Constructor c.name c.location
      ~children:(List.filter_map field c.fields)
  in
  symbol Type decl.name decl.location
    ~children:(List.map constructor decl.constructors)

let operation (op : Ast.operation) = symbol Operation op.name op.location

let effect_group (group : Ast.effect_decl) =
  symbol Effect group.name group.location
    ~children:(List.map operation group.operations)

let capability (c : Ast.capability) =
  symbol Constraint c.name c.location ~children:[ operation c.member ]

let implementation (impl : Ast.implementation) =
  (* An implementation is named by both its constraint and its target, not
     by the function that happens to supply it. *)
  let constraint_ = Ast.constraint_source impl.capability in
  let name =
    Ast.mk
      (Location.merge constraint_.location impl.target.location)
      (constraint_.node ^ " for " ^ Ast.type_expr_source impl.target)
  in
  symbol Implementation name impl.location

let rec declaration (decl : Ast.decl) =
  let kind = match decl.node with Function _ -> Function | Value _ -> Value in
  symbol kind (Ast.decl_name decl) decl.location
    ~children:(helpers (Ast.decl_body decl))

(* Include local functions, but not every intermediate result in a let. *)
and helpers (expr : Ast.expr) =
  match expr.node with
  | Let (locals, body) ->
      let local = function
        | Ast.Declared ({ node = Function _; _ } as fn) -> [ declaration fn ]
        | other -> helpers (Ast.local_body other)
      in
      List.concat_map local locals @ helpers body
  | _ -> List.concat_map helpers (Ast.children expr)

let of_program (program : Ast.program) =
  let header (h : Ast.header) = symbol Module h.module_name h.location in
  let foreign (f : Ast.foreign_decl) = symbol Function f.name f.location in
  let compare a b = Int.compare a.location.span.start b.location.span.start in
  List.sort compare
    (List.map header (Option.to_list program.header)
    @ List.map type_decl program.types
    @ List.map effect_group program.effects
    @ List.map capability program.capabilities
    @ List.map implementation program.implementations
    @ List.map foreign program.foreign
    @ List.map declaration program.declarations)

let parse ~filename source =
  Result.to_option
    (Result.map of_program (Parser.parse_program ~filename source))
