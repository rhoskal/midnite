open Common
open Frontend

type name =
  | Source of Core.binding
  | Temporary of { index : int; typ : Core.ty }

let name_type = function Source b -> b.typ | Temporary t -> t.typ

let compare_name a b =
  match (a, b) with
  | Source x, Source y -> compare x.id y.id
  | Temporary x, Temporary y -> Int.compare x.index y.index
  | Source _, Temporary _ -> -1
  | Temporary _, Source _ -> 1

type 'a typed = { node : 'a; typ : Core.ty; location : Location.t }
type literal = Literal.t

type operand =
  | Literal of literal
  | Read of name
  | Constructor of Core.constructor

type atom = operand typed

type target =
  | Named of Core.reference
  | Construct of Core.constructor
  | Computed of atom

type call = {
  site : int;
  target : target;
  arguments : atom list;
  invocation : Core.invocation;
}

let target_type = function
  | Named use -> use.typ
  | Construct constructor -> constructor.typ
  | Computed value -> value.typ

type pattern =
  | Wildcard
  | Name of Core.binding
  | Constant of literal * Evidence.argument option
  | Prefix of string * pattern
  | List_pattern of pattern list
  | Cons of pattern * pattern
  | Constructed of Core.constructor * pattern list

let fold_bindings ?(constant = fun acc _ _ -> acc) f =
  let rec visit acc = function
    | Wildcard -> acc
    | Constant (literal, equal) -> constant acc literal equal
    | Name binding -> f acc binding
    | Prefix (_, rest) -> visit acc rest
    | Cons (first, rest) -> visit (visit acc first) rest
    | List_pattern parts | Constructed (_, parts) ->
        List.fold_left visit acc parts
  in
  visit

let rec pattern core (p : Ast.pattern) =
  match p.node with
  | PatternWildcard -> Wildcard
  | PatternName token -> Name (Core.binding core token)
  | PatternNumber n ->
      let value, equal = Core.pattern_number core n in
      Constant (value, equal)
  | PatternString s -> Constant (String s, None)
  | PatternChar c -> Constant (Char c, None)
  | PatternPrefix (s, rest) -> Prefix (s, pattern core rest)
  | PatternList parts -> List_pattern (List.map (pattern core) parts)
  | PatternCons (first, rest) -> Cons (pattern core first, pattern core rest)
  | PatternConstructor (name, args) | PatternQualified ({ name; _ }, args) ->
      let part arg = pattern core (Ast.pattern_argument_value arg) in
      Constructed (Core.constructor core name, List.map part args)

type body =
  | Bind of name * operation typed * body
  | Block of name * body typed * body
  | Define of Core.binding * func * body
  | Unpack of pattern * atom * body
  | Assert of { condition : atom; message : string; next : body }
  | On_success of {
      value : atom;
      success : Core.constructor;
      payload : pattern;
      next : body;
    }
  | If of atom * body * body
  | Match of atom * (pattern * body) list
  | Finish of operation typed
  | Recur of {
      location : Location.t;
      callee : Core.reference;
      arguments : atom list;
    }

and operation =
  | Atom of operand
  | Call of call
  | Bind_evidence of Core.reference
  | Not of atom
  | Negate of atom * Evidence.argument
  | Binary of Ast.binary_op * atom * atom * Evidence.argument Core.operator
  | List of atom list
  | Field of atom * int
  | Update of Core.constructor * atom * (int * atom) list
  | Lambda of func
  | Handle of {
      initial : (Core.binding * atom) option;
      target : body typed;
      answers : (Core.reference * func) list;
    }

and func = {
  index : int;
  entry : Core.invocation;
  params : Core.binding option list;
  result : body typed;
  loop : bool;
}

type definition =
  | Function of Core.binding * func
  | Value of Core.binding * body typed

let entry = function Function (_, fn) -> fn.entry | Value _ -> Core.plain

let counter () =
  let n = ref 0 in
  fun () ->
    incr n;
    !n

let lower core decl =
  let temporary = counter () and site = counter () in
  let parameter (name : string Ast.located) =
    if name.node = Ast.unused then None else Some (Core.binding core name)
  in
  let parameters params =
    List.map (fun (p : Ast.param) -> parameter p.name) params
  in
  let at (expr : Ast.expr) typ node = { node; location = expr.location; typ } in
  let typed expr node = at expr (Core.type_of core expr) node in
  (* Only a computation used as an input needs a new name. Use a source
     binding directly when there is one, even if its result is unused. *)
  let rec input ?binding expr next =
    let name typ =
      match binding with
      | Some b -> Source b
      | None -> Temporary { index = temporary (); typ }
    in
    let bind step =
      match (binding, step.node) with
      | None, Atom value -> next { step with node = value }
      | _ ->
          let result = name step.typ in
          Bind (result, step, next { step with node = Read result })
    in
    match Control.expression expr with
    | Return e -> operation e bind
    | Call call -> invoke call bind
    | path ->
        (* Lower the paths to their own destination, not to [next]. This is
           what keeps the rest of a long chain of choices from multiplying. *)
        let block = typed expr (body path) in
        let result = name block.typ in
        Block (result, block, next { block with node = Read result })
  and inputs expressions next =
    let rec collect rev = function
      | [] -> next (List.rev rev)
      | expr :: rest -> input expr (fun a -> collect (a :: rev) rest)
    in
    collect [] expressions
  and invoke (call : Control.call) finish =
    let target, invocation = Core.callee core call.callee in
    let apply target =
      let typ =
        match target_type target with
        | Arrow (_, _, result) -> result
        | _ -> invalid_arg "Ordered: checked call without an arrow"
      in
      inputs call.arguments (fun arguments ->
          let node = Call { site = site (); target; arguments; invocation } in
          finish { node; typ; location = call.location })
    in
    match target with
    | Named use -> apply (Named use)
    | Constructor c -> apply (Construct c)
    | Computed -> input call.callee (fun fn -> apply (Computed fn))
  and operation (expr : Ast.expr) finish =
    let emit op = finish (typed expr op) in
    let literal x = emit (Atom (Literal x)) in
    match expr.node with
    | Number n -> literal (Core.number core n)
    | Unary (Negate, { node = Number n; _ }) ->
        literal (Literal.negate (Core.number core n))
    | String s -> literal (String s)
    | Char c -> literal (Char c)
    | Var _ | QualifiedVar _ ->
        let use = Core.reference core expr in
        let value =
          match use.evidence with
          | [] -> Atom (Read (Source use.binding))
          | _ -> Bind_evidence use
        in
        finish (at expr use.typ value)
    | Constructor name | QualifiedConstructor { name; _ } ->
        let c = Core.constructor core name in
        finish (at expr c.typ (Atom (Constructor c)))
    | List elements -> inputs elements (fun atoms -> emit (List atoms))
    | Unary (Not, value) -> input value (fun a -> emit (Not a))
    | Unary (Negate, value) -> (
        match Core.operator core expr with
        | Preserve kind -> input value (fun a -> emit (Negate (a, kind)))
        | _ -> invalid_arg "Ordered: expected a numeric negation")
    | Binary ((And | Or), _, _) | Call _ | Pipe _ | If _ | Let _ | Match _ ->
        invalid_arg "Ordered: expected Control to handle this expression"
    | Binary (op, left, right) ->
        let selection = Core.operator core expr in
        input left (fun a ->
            input right (fun b ->
                let apply b = emit (Binary (op, a, b, selection)) in
                match Core.divisor_payload core op right with
                | Some typ ->
                    let payload = Temporary { index = temporary (); typ } in
                    let field = at right typ (Field (b, 0)) in
                    Bind (payload, field, apply (at right typ (Read payload)))
                | None -> apply b))
    | Access (value, field) ->
        input value (fun a -> emit (Field (a, Core.field_index core field)))
    | Update { constructor; from; changes } ->
        let constructor =
          match constructor.node with
          | Constructor token | QualifiedConstructor { name = token; _ } ->
              Core.constructor core token
          | _ -> invalid_arg "Ordered: checked update without a constructor"
        in
        let field = function
          | Ast.Field (label, _) | Positional { node = Var label; _ } ->
              Core.field_index core label
          | _ -> invalid_arg "Ordered: checked update without a field"
        in
        input from (fun base ->
            inputs (List.map Ast.argument_value changes) (fun values ->
                let fields = List.combine (List.map field changes) values in
                emit (Update (constructor, base, fields))))
    | Lambda (params, result) ->
        emit (Lambda (anonymous (parameters params) result))
    | Handle { target; state; branches; _ } -> (
        let install initial =
          let target = block target in
          let answer (branch : Ast.handler_branch) =
            let op = Core.reference core branch.operation in
            (op, anonymous (List.map parameter branch.params) branch.answer)
          in
          let answers = List.map answer branches in
          emit (Handle { initial; target; answers })
        in
        match state with
        | None -> install None
        | Some (name, seed) ->
            input seed (fun initial ->
                install (Some (Core.binding core name, initial))))
  and body = function
    | Control.Return expr -> operation expr (fun step -> Finish step)
    | Call call -> invoke call (fun step -> Finish step)
    | Recur { callee; arguments; location } ->
        let callee = Core.reference core callee in
        inputs arguments (fun arguments ->
            Recur { location; callee; arguments })
    | Define (decl, next) -> (
        let binding = Core.binding core (Ast.decl_name decl) in
        match decl.node with
        | Value { body = value; _ } -> input ~binding value (fun _ -> body next)
        | Function { params; body = result; _ } ->
            let fn = named binding params result in
            Define (binding, fn, body next))
    | Unpack (p, value, next) ->
        input value (fun a -> Unpack (pattern core p, a, body next))
    | Assert { condition; message; next } ->
        input condition (fun condition ->
            Assert { condition; message; next = body next })
    | On_success { value; success; payload; next } ->
        input value (fun value ->
            let success = Core.constructor core success in
            On_success
              {
                value;
                success;
                payload = pattern core payload;
                next = body next;
              })
    | If (condition, yes, no) ->
        input condition (fun test ->
            let yes = body yes in
            If (test, yes, body no))
    | Short_circuit { left; stop_on; otherwise } ->
        input left (fun test ->
            let stop = Finish { test with node = Atom test.node } in
            let right = body otherwise in
            if stop_on then If (test, stop, right) else If (test, right, stop))
    | Match (subject, branches) ->
        input subject (fun value ->
            let branch (p, path) = (pattern core p, body path) in
            Match (value, List.map branch branches))
  and block expr = typed expr (body (Control.expression expr))
  and anonymous params expr =
    let result = block expr in
    { index = site (); entry = Core.general; params; result; loop = false }
  and named (binding : Core.binding) params expr =
    let path, turns = Control.function_body core ~self:binding.id expr in
    let result = typed expr (body path) in
    {
      index = site ();
      entry = Core.invocation binding;
      params = parameters params;
      result;
      loop = turns <> [];
    }
  in
  let binding = Core.binding core (Ast.decl_name decl) in
  match decl.node with
  | Function { params; body; _ } -> Function (binding, named binding params body)
  | Value { body; _ } -> Value (binding, block body)
