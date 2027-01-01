open Common
open Frontend.Ast

(* Rebuild every node at one location. In particular, a new AST alternative
   or field should require a decision here, not disappear from the check. *)
let location : Location.t =
  {
    filename = "";
    span = { start = 0; stop = 0 };
    position = { line = 1; column = 1 };
  }

let at node = mk location node
let name x = at x.node

let doc_part = function
  | Prose lines -> Prose (List.map name lines)
  | Code { fence; indentation; kind; lines; closing } ->
      Code
        {
          fence = name fence;
          indentation;
          kind;
          lines = List.map name lines;
          closing = name closing;
        }

let docs =
  Option.map (fun d ->
      {
        location;
        parts = List.map doc_part d.parts;
        stability = Option.map name d.stability;
        since = Option.map name d.since;
        deprecated = Option.map name d.deprecated;
      })

let qualified q = { qualifier = name q.qualifier; name = name q.name }

let capability_name = function
  | Constraint n -> Constraint (name n)
  | QualifiedConstraint q -> QualifiedConstraint (qualified q)

let requirement = function
  | Group n -> Group (name n)
  | QualifiedGroup q -> QualifiedGroup (qualified q)
  | EffectVariable v -> EffectVariable (name v)

let rec typ t =
  at
    (match t.node with
    | TypeVariable _ as t -> t
    | TypeName (n, args) -> TypeName (name n, List.map typ args)
    | TypeQualified (q, args) -> TypeQualified (qualified q, List.map typ args)
    | TypeFunction (ps, uses, result) ->
        TypeFunction (List.map typ ps, List.map requirement uses, typ result))

let param (p : param) =
  {
    name = name p.name;
    annotation = Option.map typ p.annotation;
    named = p.named;
  }

let bound = function
  | TypeConstraint { variable; constraint_name } ->
      TypeConstraint
        {
          variable = name variable;
          constraint_name = capability_name constraint_name;
        }
  | Fits { variable; allowance } ->
      Fits
        {
          variable = name variable;
          allowance = at (List.map requirement allowance.node);
        }

let rec pattern p =
  at
    (match p.node with
    | (PatternWildcard | PatternInt _ | PatternString _ | PatternChar _) as p ->
        p
    | PatternName n -> PatternName (name n)
    | PatternPrefix (s, rest) -> PatternPrefix (s, pattern rest)
    | PatternList ps -> PatternList (List.map pattern ps)
    | PatternCons (a, b) -> PatternCons (pattern a, pattern b)
    | PatternConstructor (n, args) ->
        PatternConstructor (name n, List.map part args)
    | PatternQualified (q, args) ->
        PatternQualified (qualified q, List.map part args))

and part = function
  | PatternPositional p -> PatternPositional (pattern p)
  | PatternField (n, p) -> PatternField (name n, pattern p)

let rec expr e =
  at
    (match e.node with
    | (Int _ | Dec _ | Float _ | String _ | Char _) as e -> e
    | Var n -> Var (name n)
    | Constructor n -> Constructor (name n)
    | QualifiedVar q -> QualifiedVar (qualified q)
    | QualifiedConstructor q -> QualifiedConstructor (qualified q)
    | List es -> List (List.map expr es)
    | Unary (op, x) -> Unary (op, expr x)
    | Binary (op, x, y) -> Binary (op, expr x, expr y)
    | If (c, y, n) -> If (expr c, expr y, expr n)
    | Call (f, args) -> Call (expr f, List.map argument args)
    | Pipe { value; callee; arguments; call = _ } ->
        Pipe
          {
            value = expr value;
            callee = expr callee;
            arguments = List.map argument arguments;
            call = location;
          }
    | Access (x, n) -> Access (expr x, name n)
    | Update { constructor; from; changes } ->
        Update
          {
            constructor = expr constructor;
            from = expr from;
            changes = List.map argument changes;
          }
    | Lambda (ps, x) -> Lambda (List.map param ps, expr x)
    | Let (bs, x) -> Let (List.map local bs, expr x)
    | Match { keyword = _; subject; branches } ->
        let arm (b : branch) =
          { pattern = pattern b.pattern; body = expr b.body }
        in
        Match
          {
            keyword = location;
            subject = expr subject;
            branches = List.map arm branches;
          }
    | Handle { keyword = _; target; state; branches } ->
        let arm b =
          {
            operation = expr b.operation;
            params = List.map name b.params;
            answer = expr b.answer;
          }
        in
        let state = Option.map (fun (n, e) -> (name n, expr e)) state in
        Handle
          {
            keyword = location;
            target = expr target;
            state;
            branches = List.map arm branches;
          })

and argument = function
  | Positional e -> Positional (expr e)
  | Named (n, e) -> Named (name n, expr e)
  | Field (n, e) -> Field (name n, expr e)

and local = function
  | Declared d -> Declared (decl d)
  | TakenApart { pattern = p; body } ->
      TakenApart { pattern = pattern p; body = expr body }
  | Fallible { pattern = p; body; arrow = _ } ->
      Fallible { pattern = pattern p; arrow = location; body = expr body }

and decl d =
  at
    (match d.node with
    | Value { doc; name = n; annotation; body } ->
        Value
          {
            doc = docs doc;
            name = name n;
            annotation = Option.map typ annotation;
            body = expr body;
          }
    | Function { doc; name = n; params; uses; return_type; constraints; body }
      ->
        Function
          {
            doc = docs doc;
            name = name n;
            params = List.map param params;
            uses = List.map requirement uses;
            return_type = Option.map typ return_type;
            constraints = List.map bound constraints;
            body = expr body;
          })

let exposed = function
  | ExposedValue n -> ExposedValue (name n)
  | ExposedUpper { name = n; members; location = _ } ->
      ExposedUpper { name = name n; members; location }

let header (h : header) =
  {
    doc = docs h.doc;
    module_name = name h.module_name;
    exposing = List.map exposed h.exposing;
    location;
  }

let import (i : import) =
  {
    module_name = name i.module_name;
    alias = Option.map name i.alias;
    exposing = List.map exposed i.exposing;
    by_default = i.by_default;
    location;
  }

let type_decl (t : type_decl) =
  let field (f : field_decl) =
    { name = Option.map name f.name; field_type = typ f.field_type }
  in
  let constructor (c : constructor_decl) =
    { name = name c.name; fields = List.map field c.fields; location }
  in
  {
    doc = docs t.doc;
    name = name t.name;
    params = List.map name t.params;
    constructors = List.map constructor t.constructors;
    location;
  }

let operation (op : operation) =
  {
    doc = docs op.doc;
    name = name op.name;
    params = List.map param op.params;
    return_type = typ op.return_type;
    location;
  }

let effect_decl (d : effect_decl) =
  {
    doc = docs d.doc;
    name = name d.name;
    operations = List.map operation d.operations;
    location;
  }

let capability (c : capability) =
  {
    doc = docs c.doc;
    name = name c.name;
    parameter = name c.parameter;
    member = operation c.member;
    location;
  }

let implementation (i : implementation) =
  {
    capability = capability_name i.capability;
    target = typ i.target;
    constraints = List.map bound i.constraints;
    provider = Option.map name i.provider;
    location;
  }

let foreign (f : foreign_decl) =
  {
    doc = docs f.doc;
    keyword = location;
    name = name f.name;
    params = List.map param f.params;
    uses = List.map requirement f.uses;
    return_type = typ f.return_type;
    constraints = List.map bound f.constraints;
    location;
  }

let program p =
  {
    header = Option.map header p.header;
    imports = List.map import p.imports;
    effects = List.map effect_decl p.effects;
    capabilities = List.map capability p.capabilities;
    implementations = List.map implementation p.implementations;
    types = List.map type_decl p.types;
    foreign = List.map foreign p.foreign;
    declarations = List.map decl p.declarations;
    eof = location;
  }

let equal a b = program a = program b
