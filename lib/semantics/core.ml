open Common
open Frontend

type id = { owner : string option; index : int }
type variable = string option * int * Types.need list

let requires (_, _, needs) = Types.covers needs

type ty =
  | Int
  | Rational
  | Float
  | String
  | Char
  | Bytes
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

type scope = Top_level | Lexical
type suspension = Immediate | May_suspend
type invocation = { handlers : bool; suspension : suspension }

let plain = { handlers = false; suspension = Immediate }
let general = { handlers = true; suspension = May_suspend }

type binding = {
  id : id;
  name : string;
  location : Location.t;
  kind : kind;
  scope : scope;
  typ : ty;
  has_plain_entry : bool;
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

module Numbers = Nodes (struct
  type t = Ast.number
end)

module Expressions = Nodes (struct
  type t = Ast.expr_node
end)

type 'a operator = Direct | Compare of 'a | Preserve of 'a | Divide of 'a * 'a

type t = {
  bindings : binding Names.t;
  references : reference Expressions.t;
  constructors : constructor Names.t;
  types : ty Expressions.t;
  numbers : (ty * Literal.t * Evidence.argument option) Numbers.t;
  fields : int Names.t;
  operators : Evidence.argument operator Expressions.t;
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

let operator file (expr : Ast.expr) =
  match expr.node with
  | Binary ((And | Or | Concat | Cons | Append | Div | Mod), _, _)
  | Unary (Not, _) ->
      Direct
  | _ -> Expressions.find file.operators expr

let comparison file expr =
  match operator file expr with
  | Direct -> None
  | Compare arg -> Some arg
  | _ -> invalid_arg "Core: not a comparison"

let number file token =
  let _, literal, _ = Numbers.find file.numbers token in
  literal

let pattern_number file token =
  let _, literal, equal = Numbers.find file.numbers token in
  (literal, equal)

let provider file name = Names.find file.providers name

let type_of file (expr : Ast.expr) =
  match expr.node with
  | Number n ->
      let ty, _, _ = Numbers.find file.numbers n in
      ty
  | String _ -> String
  | Char _ -> Char
  | Var _ | QualifiedVar _ -> (reference file expr).typ
  | Constructor name | QualifiedConstructor { name; _ } ->
      (constructor file name).typ
  | _ -> Expressions.find file.types expr

let divisor_payload file (op : Ast.binary_op) right =
  match op with
  | DivExact | Div | Mod -> (
      match type_of file right with
      | Data ("NonZero.NonZero", [ ty ]) -> Some ty
      | _ -> None)
  | _ -> None

let invocation binding = if binding.has_plain_entry then plain else general

let callee file (expr : Ast.expr) =
  match expr.node with
  | Var _ | QualifiedVar _ ->
      let use = reference file expr in
      (Named use, invocation use.binding)
  | Constructor name | QualifiedConstructor { name; _ } ->
      (Constructor (constructor file name), plain)
  | _ -> (Computed, general)

type source = Local of string Ast.located | Imported of binding

type pending = {
  definitions :
    (string Ast.located * kind * scope * Types.t * int list) Queue.t;
  uses : (Ast.expr * source * Types.t * Evidence.use) Queue.t;
  operators : (Ast.expr * Evidence.use operator) Queue.t;
  numbers : (Types.t * Evidence.use * Evidence.use) Numbers.t;
  implementations :
    (string Ast.located * int list * source * Types.t * Evidence.use) Queue.t;
  constructions : (string Ast.located * string option * bool * Types.t) Queue.t;
  expressions : (Ast.expr * Types.t) Queue.t;
  fields : (string Ast.located * int) Queue.t;
}

let create () =
  {
    definitions = Queue.create ();
    uses = Queue.create ();
    expressions = Queue.create ();
    fields = Queue.create ();
    operators = Queue.create ();
    numbers = Numbers.create 16;
    implementations = Queue.create ();
    constructions = Queue.create ();
  }

let define ~scope ?(parameters = []) p name kind ty =
  Queue.add (name, kind, scope, ty, parameters) p.definitions

let refer p expr source ty evidence =
  Queue.add (expr, source, ty, evidence) p.uses

let implement p name ~parameters source ty evidence =
  Queue.add (name, parameters, source, ty, evidence) p.implementations

let construct p name ~owner ~only ty =
  Queue.add (name, owner, only, ty) p.constructions

let operate p expr operation = Queue.add (expr, operation) p.operators

let record_number p token ty ~representation ~equal =
  Numbers.add p.numbers token (ty, representation, equal)

let pattern_key p token =
  let ty, _, _ = Numbers.find p.numbers token in
  Literal.pattern_key ty token

let field p label index = Queue.add (label, index) p.fields

let record p (expr : Ast.expr) ty =
  match expr.node with
  | Number _ | String _ | Char _ | Var _ | QualifiedVar _ | Constructor _
  | QualifiedConstructor _ ->
      ()
  | _ -> Queue.add (expr, ty) p.expressions

(* Only on the way to an error. Look up the operands already checked, without
   inferring them again or maintaining another index on the successful path. *)
let inferred_type p (expr : Ast.expr) =
  let find items at = Seq.find_map at (Queue.to_seq items) in
  match expr.node with
  | Number n -> Option.map (fun (ty, _, _) -> ty) (Numbers.find_opt p.numbers n)
  | String _ -> Some Types.String
  | Char _ -> Some Types.Char
  | Var _ | QualifiedVar _ ->
      find p.uses (fun (use, _, ty, _) -> if use == expr then Some ty else None)
  | Constructor name | QualifiedConstructor { name; _ } ->
      find p.constructions (fun (token, _, _, ty) ->
          if token == name then Some ty else None)
  | _ ->
      find p.expressions (fun (node, ty) ->
          if node == expr then Some ty else None)

let binary_parent p (expr : Ast.expr) =
  Queue.to_seq p.operators
  |> Seq.find_map (function
    | { Ast.node = Ast.Binary (op, left, right); _ }, _
      when left == expr || right == expr ->
        Some (op, left, right)
    | _ -> None)

(* Share a type even when inference made separate copies. A key contains the
   numbers of the immediate children, not their expanded types. The numbers
   and the table are only needed while freezing this file. *)
type shape =
  | Parameter of int * Types.need list
  | Applied of string * int list
  | Signature of int list * Requirements.group list * int

module Shapes = Hashtbl.Make (struct
  type t = shape

  let equal = ( = )

  (* The default hash stops after a few components. Two long signatures can
     differ only in their last parameter. *)
  let hash = function
    | Parameter (n, _) -> n
    | Applied (name, args) ->
        List.fold_left Hashtbl.seeded_hash (Hashtbl.hash name) args
    | Signature (params, groups, result) ->
        let hash = List.fold_left Hashtbl.seeded_hash result groups in
        List.fold_left Hashtbl.seeded_hash hash params
end)

let freeze ~owner ~known_as =
  let shapes = Shapes.create 64 and types = Dynarray.create () in
  let get = Dynarray.get types in
  let add ty =
    let index = Dynarray.length types in
    Dynarray.add_last types ty;
    index
  in
  let int = add Int and rational = add Rational and float = add Float in
  let string = add String and char = add Char and bytes = add Bytes in
  let intern shape =
    match Shapes.find_opt shapes shape with
    | Some index -> index
    | None ->
        let ty =
          match shape with
          | Parameter (n, needs) -> Variable (owner, n, needs)
          | Applied (name, args) -> Data (known_as name, List.map get args)
          | Signature (params, groups, result) ->
              let groups = List.map (Requirements.rename known_as) groups in
              Arrow (List.map get params, groups, get result)
        in
        let index = add ty in
        Shapes.add shapes shape index;
        index
  in
  fun requirements ->
    let rec index ty =
      match Types.resolve ty with
      | Int -> int
      | Rational -> rational
      | Float -> float
      | String -> string
      | Char -> char
      | Bytes -> bytes
      | Variable
          { contents = Unsolved (_, p) | Rigid (_, _, p) | Quantified (_, p) }
        ->
          intern (Parameter (p.number, p.needs))
      | Variable _ -> assert false
      | Named (name, args) -> intern (Applied (name, List.map index args))
      | Function (params, invocation, result) ->
          let groups =
            match invocation with
            | Uses (groups, _) -> groups
            | Row row -> requirements row.id
          in
          intern (Signature (List.map index params, groups, index result))
    in
    fun ty -> get (index ty)

let finish ~owner ~known_as ~pure pending =
  let freeze = freeze ~owner ~known_as in
  let pure =
    Names.of_seq (Seq.map (fun name -> (name, ())) (List.to_seq pure))
  in
  (* Size each index once. Release inference cells as we freeze them rather
     than keeping two copies of the file live until the last use. *)
  let count select =
    List.fold_left (fun n (p, _, _) -> n + Queue.length (select p)) 0 pending
  in
  let consume f q =
    while not (Queue.is_empty q) do
      f (Queue.take q)
    done
  in
  let file =
    {
      bindings = Names.create (count (fun p -> p.definitions));
      references = Expressions.create (count (fun p -> p.uses));
      constructors = Names.create (count (fun p -> p.constructions));
      types = Expressions.create (count (fun p -> p.expressions));
      numbers =
        Numbers.create
          (List.fold_left
             (fun n (p, _, _) -> n + Numbers.length p.numbers)
             0 pending);
      fields = Names.create (count (fun p -> p.fields));
      operators = Expressions.create (count (fun p -> p.operators));
      providers = Names.create (count (fun p -> p.implementations));
    }
  in
  let declare copy ((name : string Ast.located), kind, scope, ty, parameters) =
    let id = { owner; index = Names.length file.bindings } in
    let location = name.location in
    let has_plain_entry =
      match kind with
      (* A value with a pure arrow can hold a general implementation. *)
      | Value | Operation _ -> false
      | Function | Foreign _ -> Names.mem pure name
    in
    Names.add file.bindings name
      {
        id;
        name = name.node;
        location;
        kind;
        scope;
        typ = copy ty;
        has_plain_entry;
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
      consume (declare copy) p.definitions;
      consume
        (fun (expr, source, ty, use) ->
          Expressions.add file.references expr (resolve source ty use))
        p.uses;
      consume
        (fun (name, parameters, source, ty, use) ->
          Names.add file.providers name (parameters, resolve source ty use))
        p.implementations;
      consume
        (fun (token, owner, only, ty) ->
          Names.add file.constructors token
            { owner; name = token.node; only; typ = copy ty })
        p.constructions;
      let comparison use =
        match Evidence.arguments evidence use with
        | [] -> None
        | [ operation ] -> Some operation
        | _ -> invalid_arg "Core: multiple operations for one comparison"
      in
      let representation use =
        match Evidence.arguments evidence use with
        | [ ((Representation _ | Bound _) as arg) ] -> arg
        | _ -> invalid_arg "Core: expected one numeric representation"
      in
      consume
        (fun (expr, op) ->
          let resolved =
            match op with
            | Direct -> Direct
            | Compare use -> (
                match comparison use with
                | None -> Direct
                | Some arg -> Compare arg)
            | Preserve use -> Preserve (representation use)
            | Divide (a, b) -> Divide (representation a, representation b)
          in
          Expressions.add file.operators expr resolved)
        p.operators;
      Numbers.iter
        (fun token (ty, kind, equal) ->
          let value = Literal.number token (representation kind) in
          Numbers.add file.numbers token (copy ty, value, comparison equal))
        p.numbers;
      Numbers.clear p.numbers;
      consume (fun (label, index) -> Names.add file.fields label index) p.fields;
      consume
        (fun (expr, ty) -> Expressions.add file.types expr (copy ty))
        p.expressions)
    pending;
  file
