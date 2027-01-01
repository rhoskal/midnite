open Common
open Frontend

(* A set of possible signs. For a polymorphic number these describe only
   its exact instantiations. A Float neither needs a proof nor supplies one.
   In particular, never discard a branch based on a computed sign. *)
module Sign = struct
  type t = { neg : bool; zero : bool; pos : bool }

  let unknown = { neg = true; zero = true; pos = true }
  let nonnegative = { unknown with neg = false }
  let nonpositive = { unknown with pos = false }
  let nonzero = { unknown with zero = false }
  let positive = { nonnegative with zero = false }
  let negative = { nonpositive with zero = false }
  let zero = { nonnegative with pos = false }
  let of_int n = if n < 0 then negative else if n > 0 then positive else zero
  let negate x = { x with neg = x.pos; pos = x.neg }

  let join a b =
    { neg = a.neg || b.neg; zero = a.zero || b.zero; pos = a.pos || b.pos }

  let refine a b =
    let neg = a.neg && b.neg
    and zero = a.zero && b.zero
    and pos = a.pos && b.pos in
    (* Even a contradictory assertion isn't a proof of every precondition. *)
    if neg || zero || pos then { neg; zero; pos } else a

  let add a b =
    {
      neg = a.neg || b.neg;
      zero = (a.zero && b.zero) || (a.neg && b.pos) || (a.pos && b.neg);
      pos = a.pos || b.pos;
    }

  let multiply a b =
    {
      neg = (a.neg && b.pos) || (a.pos && b.neg);
      zero = a.zero || b.zero;
      pos = (a.neg && b.neg) || (a.pos && b.pos);
    }

  let floor_quotient a b =
    (* Rounding down can turn a positive quotient into zero, never a
       negative one. The divisor has already been checked. *)
    let q = multiply a b in
    { q with zero = q.zero || q.pos }

  let square a = { neg = false; zero = a.zero; pos = a.neg || a.pos }

  let power base exponent ~even =
    if exponent = zero then positive
    else
      let result =
        if even then square base else { base with pos = base.pos || base.neg }
      in
      if exponent.zero then join result positive else result
end

module Ids = Map.Make (struct
  type t = Core.id

  let compare = compare
end)

type constant = Core.id * Sign.t
type signs = Sign.t Ids.t

(* An alias denotes the very same immutable value, so a guard on either
   name refines both. Store the original id, not a chain of names. *)
type facts = {
  aliases : Core.id Ids.t;
  signs : signs;
  alternatives : (signs * signs) list;
}

let original_id facts id =
  Option.value (Ids.find_opt id facts.aliases) ~default:id

(* Export the sign under the public binding's own id. Its source can be
   private or even an import that the client doesn't know about. *)
let constant facts (binding : Core.binding) =
  match binding.typ with
  | Int | Rational ->
      Option.map
        (fun known -> (binding.id, known))
        (Ids.find_opt (original_id facts binding.id) facts.signs)
  | _ -> None

let binding core facts (expr : Ast.expr) =
  match expr.node with
  | Var _ | QualifiedVar _ ->
      Some (original_id facts (Core.reference core expr).binding.id)
  | _ -> None

let sign signs id = Option.value (Ids.find_opt id signs) ~default:Sign.unknown

let assume facts id known =
  let before = sign facts.signs id in
  let after = Sign.refine before known in
  if before = after then facts
  else { facts with signs = Ids.add id after facts.signs }

let narrow facts original known =
  match original with None -> facts | Some id -> assume facts id known

let bind core facts name original known =
  let id = (Core.binding core name).id in
  match original with
  | Some source -> { facts with aliases = Ids.add id source facts.aliases }
  | None -> assume facts id known

(* The two outcomes of a condition have the same bindings. Keep only
   guarantees common to both paths to an outcome of [and] or [or]. *)
let common before a b =
  if a == b then a
  else if a == before || b == before then before
  else
    let merge _ x y =
      match (x, y) with Some x, Some y -> Some (Sign.join x y) | _ -> None
    in
    {
      before with
      signs = Ids.merge merge a.signs b.signs;
      alternatives = (a.signs, b.signs) :: before.alternatives;
    }

(* A rational power has two ways to be safe. After [n >= 0 or x /= 0],
   neither sign alone suffices, but both paths establish the precondition.
   Check the two summaries at a join, not every combination of paths. *)
let guarded_power core facts base exponent =
  match (binding core facts base, binding core facts exponent) with
  | Some x, Some n ->
      let safe signs = (not (sign signs x).zero) || not (sign signs n).neg in
      List.exists (fun (a, b) -> safe a && safe b) facts.alternatives
  | _ -> false

(* Possible signs of [left - right] for each outcome of a comparison. *)
let comparison (op : Ast.binary_op) =
  let open Sign in
  match op with
  | Eq -> (zero, nonzero)
  | NotEq -> (nonzero, zero)
  | Lt -> (negative, nonnegative)
  | LtEq -> (nonpositive, positive)
  | Gt -> (positive, nonpositive)
  | GtEq -> (nonnegative, negative)
  | _ -> assert false

let exact_literal (n : Literal.t) =
  match n with
  | Int x -> Some (Q.of_bigint x)
  | Rational q | Generic { rational = q; _ } -> Some q
  | Float _ -> None
  | Char _ | String _ -> assert false

let literal n =
  match exact_literal n with
  | Some q -> Sign.of_int (Q.sign q)
  | None -> Sign.unknown

(* Compare two signed literals directly. Don't recursively fold arithmetic:
   even a short power could require an enormous intermediate value. *)
let literals core left right f ~otherwise =
  let value (expr : Ast.expr) =
    match expr.node with
    | Number n -> exact_literal (Core.number core n)
    | Unary (Negate, { node = Number n; _ }) ->
        Option.map Q.neg (exact_literal (Core.number core n))
    | _ -> None
  in
  match (value left, value right) with
  | Some x, Some y -> f x y
  | _ -> otherwise

let guard (expr : Ast.expr) relation =
  match expr.node with
  | Var name -> Printf.sprintf "check `%s %s 0`" name.node relation
  | QualifiedVar name ->
      Printf.sprintf "check `%s %s 0`" (Ast.qualified_source name) relation
  | _ -> Printf.sprintf "bind this value once and check it with `%s 0`" relation

let check_divisor op (right : Ast.expr) (b : Sign.t) =
  if b.zero then
    let fn =
      match (op : Ast.binary_op) with
      | Div -> "Int.divide"
      | Mod -> "Int.modulo"
      | DivExact -> "Rational.divide"
      | _ -> assert false
    in
    let problem, hint =
      if b = Sign.zero then
        ( "is zero",
          Printf.sprintf "use a nonzero divisor or handle `None` from `%s(…)`"
            fn )
      else
        ( "might be zero",
          Printf.sprintf
            "%s or use `%s(…)` to handle zero; use `assert` only for an \
             internal invariant"
            (guard right "/=") fn )
    in
    Diagnostics.fail right.location ~hint
      (Printf.sprintf "the divisor of `%s` %s" (Ast.binary_op_symbol op) problem)

let check_power core facts (left : Ast.expr) (right : Ast.expr) (a : Sign.t)
    (b : Sign.t) =
  if b.neg then
    let negative = b = Sign.negative in
    let integer ~generic =
      let problem = if negative then "is negative" else "might be negative" in
      let reason =
        if generic then "the base could be an Int"
        else "an Int base needs a nonnegative exponent"
      in
      let hint =
        if negative then
          "use a Rational base for a reciprocal or handle `None` from \
           `Numeric.power(…)`"
        else
          Printf.sprintf
            "%s or use `Numeric.power(…)`; use `assert` only for an internal \
             invariant"
            (guard right ">=")
      in
      Diagnostics.fail right.location ~hint
        (Printf.sprintf "this exponent %s, but %s" problem reason)
    in
    match Core.type_of core left with
    | Float -> ()
    | Int -> integer ~generic:false
    | Variable v when not (Core.requires v Fractional) -> integer ~generic:true
    | (Rational | Variable _)
      when a.zero && not (guarded_power core facts left right) ->
        let at, problem =
          if negative then
            ( left,
              if a = Sign.zero then
                "rational zero cannot be raised to a negative power"
              else "this base might be zero, but the exponent is negative" )
          else (right, "this exponent might be negative when the base is zero")
        in
        Diagnostics.fail at.location
          ~hint:
            "use `Numeric.power(…)` or make sure the base is nonzero or the \
             exponent is nonnegative"
          problem
    | Rational | Variable _ -> ()
    | _ -> assert false

let unwraps_divisor core callee =
  match Core.callee core callee with
  | Named { binding; _ }, _ ->
      binding.scope = Top_level
      && binding.id.owner = Some "NonZero"
      && binding.name = "value"
  | _ -> false

let check core ~imports ~values ~functions =
  let open Sign in
  let rec evaluate facts (expr : Ast.expr) =
    let visit = evaluate facts in
    let source = binding core facts in
    match expr.node with
    | Number n -> literal (Core.number core n)
    | Var _ | QualifiedVar _ -> sign facts.signs (Option.get (source expr))
    | Unary (Negate, x) -> negate (visit x)
    | Binary ((And | Or), _, _) ->
        ignore (condition facts expr);
        unknown
    | Binary
        (((Add | Sub | Mul | DivExact | Div | Mod | Pow) as op), left, right)
      -> (
        let a = visit left in
        let b = visit right in
        let same () =
          match source left with
          | None -> false
          | Some id -> source right = Some id
        in
        if Core.type_of core expr = Float then unknown
        else
          match op with
          | Add ->
              literals core left right
                (fun x y -> of_int (Q.compare x (Q.neg y)))
                ~otherwise:(add a b)
          | Sub when same () -> zero
          | Sub ->
              literals core left right
                (fun x y -> of_int (Q.compare x y))
                ~otherwise:(add a (negate b))
          | Mul -> if same () then square a else multiply a b
          | DivExact | Div | Mod ->
              let b =
                match Core.divisor_payload core op right with
                | Some _ -> nonzero
                | None -> b
              in
              check_divisor op right b;
              if op = DivExact then multiply a b
              else if op = Mod then
                literals core left right
                  (fun x y ->
                    if Z.divisible (Q.num x) (Q.num y) then zero else b)
                  ~otherwise:(join b zero)
              else
                literals core left right
                  (fun x y -> of_int (Z.sign (Z.fdiv (Q.num x) (Q.num y))))
                  ~otherwise:(floor_quotient a b)
          | Pow ->
              check_power core facts left right a b;
              let even =
                match right.node with
                | Number { node = Integer { value; _ }; _ } -> Z.is_even value
                | _ -> false
              in
              power a b ~even
          | _ -> assert false)
    | Let (locals, body) ->
        let step facts = function
          | Ast.Assert { condition = test; _ } -> fst (condition facts test)
          | Declared decl -> declaration facts decl
          | Fallible { body; _ } | TakenApart { body; _ } ->
              ignore (evaluate facts body);
              facts
        in
        evaluate (List.fold_left step facts locals) body
    | If (test, yes, no) ->
        let y, n = condition facts test in
        let a = evaluate y yes in
        join a (evaluate n no)
    | Match { subject; branches; _ } ->
        let initial = visit subject and original = source subject in
        let rec arms facts remaining = function
          | [] -> assert false
          | (branch : Ast.branch) :: rest ->
              let here, later =
                match branch.pattern.node with
                | PatternNumber n ->
                    let value, _ = Core.pattern_number core n in
                    let known = literal value in
                    ( narrow facts original known,
                      if known = zero then nonzero else unknown )
                | PatternName name ->
                    (bind core facts name original remaining, unknown)
                | _ -> (facts, unknown)
              in
              let answer = evaluate here branch.body in
              if rest = [] then answer
              else
                join answer
                  (arms
                     (narrow facts original later)
                     (refine remaining later) rest)
        in
        arms facts initial branches
    | Call _ | Pipe _ ->
        let callee, args = Option.get (Ast.call_inputs expr) in
        ignore (visit callee);
        List.iter (fun x -> ignore (visit x)) args;
        if unwraps_divisor core callee then nonzero else unknown
    | _ ->
        List.iter (fun child -> ignore (visit child)) (Ast.children expr);
        unknown
  and condition facts (expr : Ast.expr) =
    match expr.node with
    | Unary (Not, test) ->
        let yes, no = condition facts test in
        (no, yes)
    | Binary (And, left, right) ->
        let yes, no = condition facts left in
        let both, other = condition yes right in
        (both, common facts no other)
    | Binary (Or, left, right) ->
        let yes, no = condition facts left in
        let other, neither = condition no right in
        (common facts yes other, neither)
    | If (test, yes, no) ->
        let y, n = condition facts test in
        let yy, yn = condition y yes in
        let ny, nn = condition n no in
        (common facts yy ny, common facts yn nn)
    | Binary (((Eq | NotEq | Lt | LtEq | Gt | GtEq) as op), left, right) ->
        let a = evaluate facts left in
        let b = evaluate facts right in
        let x = binding core facts left and y = binding core facts right in
        (* For exact operands, if d = x - y then x = y + d and y = x - d.
           Use the original signs on both sides, without computing a value. *)
        let branch d =
          let facts = narrow facts x (add b d) in
          narrow facts y (add a (negate d))
        in
        let yes, no = comparison op in
        (branch yes, branch no)
    | _ ->
        ignore (evaluate facts expr);
        (facts, facts)
  and declaration facts (decl : Ast.decl) =
    match decl.node with
    | Value { name; body; _ } ->
        let known = evaluate facts body in
        bind core facts name (binding core facts body) known
    | Function { body; _ } ->
        ignore (evaluate facts body);
        facts
  in
  let initial =
    { aliases = Ids.empty; signs = Ids.of_list imports; alternatives = [] }
  in
  let constants = List.fold_left declaration initial values in
  List.iter (fun fn -> ignore (declaration constants fn)) functions;
  constants
