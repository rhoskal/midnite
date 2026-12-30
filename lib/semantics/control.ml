open Common
open Frontend

type call = {
  location : Location.t;
  callee : Ast.expr;
  arguments : Ast.expr list;
}

type t =
  | Return of Ast.expr
  | Call of call
  | Recur of call
  | Define of Ast.decl * t
  | Unpack of Ast.pattern * Ast.expr * t
  | On_success of {
      value : Ast.expr;
      success : string Ast.located;
      payload : Ast.pattern;
      next : t;
    }
  | If of Ast.expr * t * t
  | Short_circuit of { left : Ast.expr; stop_on : bool; otherwise : t }
  | Match of Ast.expr * (Ast.pattern * t) list

(* The rest of a [let] is the success branch of each [<-]. The checker has
   established that only the outer constructor needs testing. *)
let binding (local : Ast.local) next =
  match local with
  | Declared decl -> Define (decl, next)
  | TakenApart { pattern; body } -> Unpack (pattern, body, next)
  | Fallible { pattern; body; _ } -> (
      match pattern.node with
      | PatternConstructor (success, [ argument ])
      | PatternQualified ({ name = success; _ }, [ argument ]) ->
          let payload = Ast.pattern_argument_value argument in
          On_success { value = body; success; payload; next }
      | _ -> invalid_arg "Control: unchecked fallible binding")

let rec answer core call (expr : Ast.expr) =
  let follow = answer core call in
  match (Ast.call_inputs expr, expr.node) with
  | Some (callee, arguments), _ ->
      call { location = expr.location; callee; arguments }
  | None, Arithmetic _ -> follow (Core.arithmetic core expr)
  | None, Let (locals, body) -> List.fold_right binding locals (follow body)
  | None, If (condition, yes, no) ->
      let yes = follow yes in
      If (condition, yes, follow no)
  | None, Binary ({ node = (And | Or) as op; _ }, left, right) ->
      Short_circuit { left; stop_on = op = Or; otherwise = follow right }
  | None, Match { subject; branches; _ } ->
      let branch (b : Ast.branch) = (b.pattern, follow b.body) in
      Match (subject, List.map branch branches)
  | _ -> Return expr

let expression core expr = answer core (fun call -> Call call) expr

let function_body core ~self body =
  let turns = ref [] in
  let call site =
    match Core.callee core site.callee with
    | Named use, _ when use.binding.id = self ->
        turns := site :: !turns;
        Recur site
    | _ -> Call site
  in
  let body = answer core call body in
  (body, List.rev !turns)
