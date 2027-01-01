open Frontend
open Semantics
open Ordered

module Env = Map.Make (struct
  type t = name

  let compare = compare_name
end)

type value =
  | Scalar of literal
  | Representation of Evidence.representation
  | Elements of value list
  | Data of (string option * string) * value list
  | Fn of (handlers -> value list -> value)

and handlers = (Core.id * value) list list

let rec show = function
  | Scalar (Int n) -> Z.to_string n
  | Scalar (Rational q) -> Q.to_string q
  | Scalar (Generic _) -> failwith "unresolved numeric literal"
  | Representation _ -> "<numeric representation>"
  | Scalar (Float n) -> string_of_float n
  | Scalar (Char c) -> Printf.sprintf "U+%04X" (Uchar.to_int c)
  | Scalar (String s) -> Printf.sprintf "%S" s
  | Elements xs -> "[" ^ show_all xs ^ "]"
  | Data ((_, name), []) -> name
  | Data ((_, name), xs) -> name ^ "(" ^ show_all xs ^ ")"
  | Fn _ -> "<function>"

and show_all xs = String.concat ", " (List.map show xs)

type frame = {
  owner : string option;
  locals : value Env.t;
  implicit : (int * value) list;
}

let empty owner = { owner; locals = Env.empty; implicit = [] }
let add name value env = { env with locals = Env.add name value env.locals }
let supply env id value = { env with implicit = (id, value) :: env.implicit }

let local env name =
  match Env.find_opt name env.locals with
  | Some value -> value
  | None ->
      let label =
        match name with
        | Source b -> b.name
        | Temporary t -> Printf.sprintf "%%%d" t.index
      in
      Alcotest.failf "lost local %s" label

(* Build a fresh environment. In particular, a block must not restore an
   earlier copy of the environment when it gives its result to the caller. *)
let keep env names =
  Liveness.Values.fold
    (fun item kept ->
      match item with
      | Local name -> add name (local env name) kept
      | Evidence id -> supply kept id (List.assoc id env.implicit))
    names (empty env.owner)

let tag (c : Core.constructor) = (c.owner, c.name)
let pair a b = Data ((Some "Pair", "Pair"), [ a; b ])
let bool b = Data ((None, if b then "True" else "False"), [])

let truth = function
  | Data ((None, "True"), []) -> true
  | Data ((None, "False"), []) -> false
  | _ -> failwith "expected Bool"

(* Z.pow takes a machine-sized exponent. Handle the bases whose answer
   stays small for arbitrarily large exponents before that boundary. *)
let power base exponent =
  if Z.sign exponent < 0 then failwith "negative exponent"
  else if Z.equal exponent Z.zero then Z.one
  else if Z.equal base Z.zero || Z.equal base Z.one then base
  else if Z.equal base Z.minus_one then
    if Z.is_odd exponent then Z.minus_one else Z.one
  else if Z.fits_int exponent then Z.pow base (Z.to_int exponent)
  else failwith "power too large for the test evaluator"

let rational_power base exponent =
  let base = if Z.sign exponent < 0 then Q.inv base else base in
  if not (Q.is_real base) then failwith "zero to a negative power";
  let n = Z.abs exponent in
  Q.make (power (Q.num base) n) (power (Q.den base) n)

(* Fixed-point bounds independent of the backend's significand and exponent.
   Keep every possible binary64 midpoint. Beyond 2^1075 even the reciprocal
   will round to zero. *)
let float_power base exponent =
  let sign = if Float.sign_bit base && Z.is_odd exponent then -1. else 1. in
  let x = Float.abs base in
  if Z.equal exponent Z.zero then 1.
  else if Float.is_nan x then Float.nan
  else if x = 1. then sign
  else if x = 0. || Float.is_infinite x then
    sign *. if x = 0. = (Z.sign exponent < 0) then infinity else 0.
  else
    let q = Q.of_float x in
    let rec at_precision bits =
      let one = Z.shift_left Z.one bits in
      let limit = Z.shift_left one 1076 in
      let bound divide =
        let mul a b = divide (Z.mul a b) one in
        let rec loop n acc factor =
          if Z.equal n Z.zero then acc
          else if Z.geq factor limit then limit
          else if Z.equal factor Z.zero then Z.zero
          else
            let acc = if Z.is_odd n then mul acc factor else acc in
            loop (Z.shift_right n 1) acc (mul factor factor)
        in
        let start = divide (Z.mul (Q.num q) one) (Q.den q) in
        let value = loop (Z.abs exponent) one start in
        Q.to_float
          (if Z.sign exponent < 0 then Q.make one value else Q.make value one)
      in
      let lo = bound Z.fdiv and hi = bound Z.cdiv in
      if lo = hi then sign *. lo else at_precision (bits * 2)
    in
    at_precision 1152

let numeric kind value =
  match (kind, value) with
  | Representation Integers, Scalar (Int _ as n)
  | Representation Rationals, Scalar (Rational _ as n)
  | Representation Floats, Scalar (Float _ as n) ->
      n
  | _ -> failwith "wrong numeric representation"

let exact (n : literal) =
  match n with
  | Int x -> Q.of_bigint x
  | Rational x -> x
  | Float x -> Q.of_float x
  | _ -> failwith "expected a number"

let quotient op left right =
  let divide () = Q.div (exact left) (exact right) in
  match (op : Ast.binary_op) with
  | DivExact ->
      let q = divide () in
      if not (Q.is_real q) then failwith "division by zero";
      Scalar (Rational q)
  | DivFloat ->
      (* A rational alone can't distinguish the two floating zeros. *)
      let signed (n : literal) =
        match n with Float x -> x | _ -> float_of_int (Q.sign (exact n))
      in
      let a = signed left and b = signed right in
      let x =
        if a = 0. || b = 0. || not (Float.is_finite a && Float.is_finite b) then
          a /. b
        else
          (* Q.to_float can lose the sign of an underflowed quotient. *)
          let q = divide () in
          let magnitude = Q.to_float (Q.abs q) in
          if Q.sign q < 0 then -.magnitude else magnitude
      in
      Scalar (Float x)
  | _ -> failwith "expected a quotient"

let arithmetic (op : Ast.binary_op) kind a b =
  let left = numeric kind a in
  let right =
    if op = Pow then numeric (Representation Integers) b else numeric kind b
  in
  let result : literal =
    match (op, left, right) with
    | Add, Int x, Int y -> Int (Z.add x y)
    | Sub, Int x, Int y -> Int (Z.sub x y)
    | Mul, Int x, Int y -> Int (Z.mul x y)
    | Pow, Int x, Int n -> Int (power x n)
    | Add, Rational x, Rational y -> Rational (Q.add x y)
    | Sub, Rational x, Rational y -> Rational (Q.sub x y)
    | Mul, Rational x, Rational y -> Rational (Q.mul x y)
    | Pow, Rational x, Int n -> Rational (rational_power x n)
    | Add, Float x, Float y -> Float (x +. y)
    | Sub, Float x, Float y -> Float (x -. y)
    | Mul, Float x, Float y -> Float (x *. y)
    | Pow, Float x, Int n -> Float (float_power x n)
    | _ -> failwith "invalid arithmetic operands"
  in
  Scalar result

let integer (op : Ast.binary_op) a b =
  let number n = Scalar (Int n) in
  match op with
  | Div -> number (Z.fdiv a b)
  | Mod -> number Z.(a - (b * fdiv a b))
  | Lt -> bool (Z.lt a b)
  | LtEq -> bool (Z.leq a b)
  | Gt -> bool (Z.gt a b)
  | GtEq -> bool (Z.geq a b)
  | _ -> failwith ("unsupported integer operator " ^ Ast.binary_op_symbol op)

let scalar_equal a b =
  match (a, b) with
  | Scalar x, Scalar y -> x = y
  | Data ((None, x), []), Data ((None, y), []) -> x = y
  | _ -> failwith "expected two scalars"

let binary (op : Ast.binary_op) a b =
  match (op, a, b) with
  | Eq, _, _ -> bool (scalar_equal a b)
  | NotEq, _, _ -> bool (not (scalar_equal a b))
  | _, Scalar (Int x), Scalar (Int y) -> integer op x y
  | Lt, Scalar (Float x), Scalar (Float y) -> bool (x < y)
  | LtEq, Scalar (Float x), Scalar (Float y) -> bool (x <= y)
  | Gt, Scalar (Float x), Scalar (Float y) -> bool (x > y)
  | GtEq, Scalar (Float x), Scalar (Float y) -> bool (x >= y)
  | Concat, Scalar (String x), Scalar (String y) -> Scalar (String (x ^ y))
  | Cons, x, Elements xs -> Elements (x :: xs)
  | Append, Elements xs, Elements ys -> Elements (xs @ ys)
  | _ -> failwith ("unsupported operator " ^ Ast.binary_op_symbol op)

let literal env (value : literal) =
  match value with
  | Generic n -> (
      match List.assoc n.parameter env.implicit with
      | Representation Integers -> Scalar (Int (Option.get n.integer))
      | Representation Rationals -> Scalar (Rational n.rational)
      | Representation Floats -> Scalar (Float (Option.get n.float))
      | _ -> failwith "expected a numeric representation")
  | x -> Scalar x

let rec matches compare env pattern value =
  let matches = matches compare in
  let ( let* ) = Option.bind in
  let rec parts env ps xs =
    match (ps, xs) with
    | [], [] -> Some env
    | p :: ps, x :: xs ->
        let* env = matches env p x in
        parts env ps xs
    | _ -> None
  in
  match (pattern, value) with
  | Wildcard, _ -> Some env
  | Name b, _ -> Some (add (Source b) value env)
  | Constant (x, equal), _ ->
      let x = literal env x in
      let same =
        match equal with
        | None -> scalar_equal value x
        | Some arg -> compare env arg value x
      in
      if same then Some env else None
  | Prefix (prefix, p), Scalar (String s) when String.starts_with ~prefix s ->
      let n = String.length prefix in
      matches env p (Scalar (String (String.sub s n (String.length s - n))))
  | Cons (head, tail), Elements (x :: xs) ->
      let* env = matches env head x in
      matches env tail (Elements xs)
  | List_pattern ps, Elements xs -> parts env ps xs
  | Constructed (c, ps), Data (t, xs) when tag c = t -> parts env ps xs
  | _ -> None

let apply handlers fn args =
  match fn with Fn f -> f handlers args | _ -> failwith "expected a function"

let rec perform id handlers args =
  match handlers with
  | [] -> failwith "unhandled operation"
  | answers :: parent -> (
      match List.assoc_opt id answers with
      | Some answer -> apply parent answer args
      | None -> perform id parent args)

(* Only narrow the count after handling shifts whose result stays small. *)
let shift_left n by =
  if Z.equal n Z.zero then n
  else if Z.sign by >= 0 then Z.shift_left n (Z.to_int by)
  else
    let count = Z.min (Z.neg by) (Z.of_int (Z.numbits n)) in
    Z.shift_right n (Z.to_int count)

(* The fixtures run just one job. We trim at every possible wait, whether or
   not that call reaches pause. No timing or queueing is simulated here. *)
let foreign (b : Core.binding) handlers args =
  let some x = Data ((Some "Option", "Some"), [ x ]) in
  let none = Data ((Some "Option", "None"), []) in
  match (b.id.owner, b.name, args) with
  | Some "Bitwise", "bnot", [ Scalar (Int n) ] -> Scalar (Int (Z.lognot n))
  | Some "Bitwise", name, [ Scalar (Int x); Scalar (Int y) ] ->
      let result =
        match name with
        | "band" -> Z.logand x y
        | "bor" -> Z.logor x y
        | "bxor" -> Z.logxor x y
        | "shift_left" -> shift_left x y
        | "shift_right" -> shift_left x (Z.neg y)
        | _ -> failwith ("unsupported foreign function Bitwise." ^ name)
      in
      Scalar (Int result)
  | Some "Int", "to_float", [ Scalar (Int n) ] ->
      let x = Z.to_float n in
      if Float.is_finite x && Z.equal (Z.of_float x) n then
        some (Scalar (Float x))
      else none
  | Some "Float", "read_ratio", [ Scalar (Float x); ratio; invalid ] ->
      if not (Float.is_finite x) then invalid
      else
        let q = Q.of_float x in
        apply handlers ratio [ Scalar (Int (Q.num q)); Scalar (Int (Q.den q)) ]
  | Some "Rational", "fixed", [ Scalar (Int n); Scalar (Int places) ] ->
      let text =
        if Z.sign places <= 0 then Z.to_string n
        else
          let count = Z.to_int places in
          let units, digits = Z.div_rem (Z.abs n) (Z.pow (Z.of_int 10) count) in
          let fraction = Z.to_string digits in
          (if Z.sign n < 0 then "-" else "")
          ^ Z.to_string units ^ "."
          ^ String.make (count - String.length fraction) '0'
          ^ fraction
      in
      Scalar (String text)
  | Some "Float", "pow", [ Scalar (Float x); Scalar (Float y) ] ->
      Scalar (Float (x ** y))
  | Some "Float", "atan2", [ Scalar (Float y); Scalar (Float x) ] ->
      Scalar (Float (atan2 y x))
  | Some "Float", "to_string", [ Scalar (Float x) ] when not (Float.is_finite x)
    ->
      Scalar
        (String
           (if Float.is_nan x then "NaN"
            else if x < 0. then "-Infinity"
            else "Infinity"))
  | Some "Float", name, [ Scalar (Float x) ] ->
      let f =
        match name with
        | "sqrt" -> sqrt
        | "exp" -> exp
        | "log" -> log
        | "sin" -> sin
        | "cos" -> cos
        | "tan" -> tan
        | "asin" -> asin
        | "acos" -> acos
        | "atan" -> atan
        | _ -> failwith ("unsupported foreign function Float." ^ name)
      in
      Scalar (Float (f x))
  | Some "Int", "to_rational", [ Scalar (Int n) ] ->
      Scalar (Rational (Q.of_bigint n))
  | Some "NonZero", "zero?", [ kind; x ] ->
      bool (Q.sign (exact (numeric kind x)) = 0)
  | Some "Rational", "fraction", [ kind; x ] ->
      Scalar (Rational (exact (numeric kind x)))
  | Some "Numeric", "power", [ kind; x; (Scalar (Int n) as exponent) ] ->
      let invalid =
        match numeric kind x with
        | Int _ -> Z.sign n < 0
        | Rational q -> Q.sign q = 0 && Z.sign n < 0
        | Float _ -> false
        | _ -> assert false
      in
      if invalid then none else some (arithmetic Pow kind x exponent)
  | Some "Rational", "reduced", [ Scalar (Int n); Scalar (Int d) ] ->
      (* Don't let Q.make silently repair a broken library invariant. *)
      let q = Q.make n d in
      if Z.sign d <= 0 || not (Z.equal (Q.num q) n && Z.equal (Q.den q) d) then
        failwith "expected a reduced fraction with a positive denominator";
      Scalar (Rational q)
  | Some "Rational", "numerator", [ Scalar (Rational q) ] ->
      Scalar (Int (Q.num q))
  | Some "Rational", "denominator", [ Scalar (Rational q) ] ->
      Scalar (Int (Q.den q))
  | Some "Task", "schedule", [ job ] -> apply [] job []
  | Some "Task", "pause", [ answer ] -> answer
  | _ -> failwith ("unsupported foreign function " ^ b.name)

let no_turn _ = failwith "turn outside a function"

let load (program : Type_checker.program) =
  let globals = Hashtbl.create 128 in
  let read env = function
    | Source ({ scope = Top_level; _ } as b) -> (
        match b.kind with
        | Operation _ -> Fn (perform b.id)
        | Foreign _ -> Fn (foreign b)
        | Value | Function -> Hashtbl.find globals b.id)
    | name -> local env name
  in
  let providers = Hashtbl.create 16 in
  let predicate f =
    Fn
      (fun _ -> function
        | [ a; b ] -> bool (f a b)
        | _ -> failwith "equality needs two arguments")
  in
  let equal fn a b = truth (apply [] fn [ a; b ]) in
  let rec evidence env (arg : Evidence.argument) =
    match arg with
    | Representation kind -> Representation kind
    | Bound id -> List.assoc id env.implicit
    | Equal Fraction ->
        predicate (fun a b ->
            match (a, b) with
            | Scalar (Rational x), Scalar (Rational y) -> Q.equal x y
            | _ -> failwith "expected two rationals")
    | Equal _ -> predicate scalar_equal
    | Elements item ->
        let eq = evidence env item in
        predicate (fun x y ->
            match (x, y) with
            | Elements xs, Elements ys -> List.equal (equal eq) xs ys
            | _ -> failwith "expected lists")
    | Let (bindings, result) ->
        let bind env (id, arg) = supply env id (evidence env arg) in
        evidence (List.fold_left bind env bindings) result
    | Provided { from_module; provider; arguments } ->
        let owner = if from_module = None then env.owner else from_module in
        let make = Hashtbl.find providers (owner, provider) in
        make (List.map (evidence env) arguments)
    | Primitive | Rational_order ->
        Fn
          (fun _ args ->
            let sign =
              match (arg, args) with
              | Primitive, [ Scalar (Int x); Scalar (Int y) ] -> Z.compare x y
              | Primitive, [ Scalar (Float x); Scalar (Float y) ] ->
                  if Float.is_nan x then if Float.is_nan y then 0 else 1
                  else if Float.is_nan y then -1
                  else Float.compare x y
              | Rational_order, [ Scalar (Rational x); Scalar (Rational y) ] ->
                  Q.compare x y
              | _ -> failwith "unsupported primitive order"
            in
            let tag =
              if sign < 0 then "Less"
              else if sign > 0 then "Greater"
              else "Equal"
            in
            Data ((Some "Order", tag), []))
  in
  let matches = matches (fun env arg -> equal (evidence env arg)) in
  let reference env (use : Core.reference) =
    let fn = read env (Source use.binding) in
    match List.map (evidence env) use.evidence with
    | [] -> fn
    | inputs -> Fn (fun handlers args -> apply handlers fn (inputs @ args))
  in
  let operand env = function
    | Literal x -> literal env x
    | Read name -> read env name
    | Constructor c -> (
        match c.typ with
        | Arrow _ -> Fn (fun _ args -> Data (tag c, args))
        | _ -> Data (tag c, []))
  in
  let rec body live frame handlers again path =
    let next = body live frame handlers again in
    let at a = operand !frame a.node in
    let bind name value rest =
      frame := add name value !frame;
      next rest
    in
    let unpack p v rest =
      match matches !frame p v with
      | None -> Alcotest.failf "irrefutable pattern rejected %s" (show v)
      | Some env ->
          frame := env;
          next rest
    in
    match path with
    | Bind (name, op, rest) -> bind name (step live frame handlers op.node) rest
    | Block (name, block, rest) ->
        bind name (body live frame handlers no_turn block.node) rest
    | Define (b, fn, rest) ->
        bind (Source b) (closure live !frame ~self:b fn) rest
    | Unpack (p, a, rest) -> unpack p (at a) rest
    | On_success { value; success; payload; next = rest } -> (
        match at value with
        | Data (t, [ x ]) when t = tag success -> unpack payload x rest
        | ( Data ((Some "Option", "None"), [])
          | Data ((Some "Result", "Err"), [ _ ]) ) as error ->
            error
        | _ -> failwith "invalid fallible binding")
    | Assert { condition; message; next = rest } ->
        if not (truth (at condition)) then failwith message;
        next rest
    | If (test, yes, no) -> next (if truth (at test) then yes else no)
    | Match (subject, arms) -> (
        let value = at subject in
        let arm (p, path) =
          Option.map (fun env -> (env, path)) (matches !frame p value)
        in
        match List.find_map arm arms with
        | None -> Alcotest.failf "no match arm for %s" (show value)
        | Some (env, path) ->
            frame := env;
            next path)
    | Finish op -> step live frame handlers op.node
    | Recur { callee; arguments; _ } ->
        again
          (List.map (evidence !frame) callee.evidence @ List.map at arguments)
  and closure live env ?self ?state fn =
    let captures = Liveness.captures live fn in
    let lexical = keep env captures in
    let rec invoke handlers args =
      let handlers = if fn.entry.handlers then handlers else [] in
      let env =
        match self with
        | None -> lexical
        | Some b -> add (Source b) (Fn invoke) lexical
      in
      let env =
        match state with
        | None -> env
        | Some (b, current) -> add (Source b) !current env
      in
      let param env p v =
        match p with None -> env | Some b -> add (Source b) v env
      in
      let ids = match self with None -> [] | Some b -> b.parameters in
      let rec turn env args =
        let n = List.length ids in
        let env = List.fold_left2 supply env ids (List.take n args) in
        let frame =
          ref (List.fold_left2 param env fn.params (List.drop n args))
        in
        let again args =
          (* The next turn gets what survived, not a new copy of [lexical]. *)
          let kept = keep !frame captures in
          let kept =
            match self with
            | Some b when Env.mem (Source b) !frame.locals ->
                add (Source b) (local !frame (Source b)) kept
            | _ -> kept
          in
          turn kept args
        in
        body live frame handlers again fn.result.node
      in
      let answer = turn env args in
      match (state, answer) with
      | None, _ -> answer
      | Some (_, current), Data ((Some "Pair", "Pair"), [ result; updated ]) ->
          current := updated;
          result
      | Some _, _ -> failwith "expected an answer and new state"
    in
    Fn invoke
  and step live frame handlers op =
    let at a = operand !frame a.node in
    let fields a =
      match at a with Data (_, xs) -> xs | _ -> failwith "expected fields"
    in
    match op with
    | Atom x -> operand !frame x
    | Not a -> bool (not (truth (at a)))
    | Negate (a, kind) ->
        Scalar (Literal.negate (numeric (evidence !frame kind) (at a)))
    | Binary (op, a, b, Direct) -> binary op (at a) (at b)
    | Binary (op, a, b, Preserve kind) ->
        arithmetic op (evidence !frame kind) (at a) (at b)
    | Binary (op, a, b, Divide (x, y)) ->
        quotient op
          (numeric (evidence !frame x) (at a))
          (numeric (evidence !frame y) (at b))
    | Bind_evidence use -> reference !frame use
    | Binary (((Eq | NotEq) as op), a, b, Compare arg) ->
        bool (equal (evidence !frame arg) (at a) (at b) = (op = Eq))
    | Binary (((Lt | LtEq | Gt | GtEq) as op), a, b, Compare arg) -> (
        let nan = function Scalar (Float x) -> Float.is_nan x | _ -> false in
        if nan (at a) || nan (at b) then bool false
        else
          match apply [] (evidence !frame arg) [ at a; at b ] with
          | Data ((Some "Order", "Less"), []) -> bool (op = Lt || op = LtEq)
          | Data ((Some "Order", "Equal"), []) -> bool (op = LtEq || op = GtEq)
          | Data ((Some "Order", "Greater"), []) -> bool (op = Gt || op = GtEq)
          | _ -> failwith "expected Order")
    | Binary (_, _, _, Compare _) -> failwith "unexpected comparison evidence"
    | List xs -> Elements (List.map at xs)
    | Field (a, i) -> List.nth (fields a) i
    | Update (c, base, changes) ->
        let update i x =
          match List.assoc_opt i changes with Some a -> at a | None -> x
        in
        Data (tag c, List.mapi update (fields base))
    | Lambda fn -> closure live !frame fn
    | Call call ->
        let fn =
          match call.target with
          | Named use -> reference !frame use
          | Construct c -> operand !frame (Constructor c)
          | Computed a -> at a
        in
        let args = List.map at call.arguments in
        (match Liveness.at_call live call with
        | Immediate -> ()
        | Forward -> frame := empty !frame.owner
        | Resume names -> frame := keep !frame names);
        apply (if call.invocation.handlers then handlers else []) fn args
    | Handle { initial; target; answers } -> (
        let state = Option.map (fun (b, a) -> (b, ref (at a))) initial in
        let answer ((op : Core.reference), fn) =
          (op.binding.id, closure live !frame ?state fn)
        in
        let installed = List.map answer answers :: handlers in
        let result = body live frame installed no_turn target.node in
        match state with
        | None -> result
        | Some (_, current) -> pair result !current)
  in
  let install (file : Type_checker.checked) =
    let initial = empty file.name in
    let register name params make =
      Hashtbl.add providers (file.name, name) (fun args ->
          make (List.fold_left2 supply initial params args))
    in
    let member (decl : Ast.capability) =
      let b = Core.binding file.core decl.member.name in
      (* The first operation implements this member. A promise like
         Comparable also supplies other operations, not ordinary arguments. *)
      let invoke _ args =
        apply [] (List.hd args) (List.drop (List.length b.parameters) args)
      in
      Hashtbl.add globals b.id (Fn invoke)
    in
    let implement ((i : Type_checker.implementation), provider) =
      let ids, use = Core.provider file.core provider in
      (* The adapter can pass itself to the generic function. Resolve that
         reference at invocation, not when binding its prerequisites. *)
      register i.binding ids (fun env ->
          Fn (fun _ args -> apply [] (reference env use) args))
    in
    let derive (eq : Equality.t) =
      register eq.instance.provider eq.parameters (fun env ->
          let rec same a b =
            match (a, b) with
            | Data (tag, xs), Data (other, ys) ->
                tag = other && fields (List.assoc (snd tag) eq.branches) xs ys
            | _ -> failwith "expected constructed values"
          and fields plan xs ys =
            match (plan, xs, ys) with
            | Equality.Same, [], [] -> true
            | Check (arg, rest), x :: xs, y :: ys ->
                equal (evidence env arg) x y && fields rest xs ys
            | Tail arg, [ x ], [ y ] -> equal (evidence env arg) x y
            | Recur, [ x ], [ y ] -> same x y
            | _ -> failwith "wrong number of fields"
          in
          predicate same)
    in
    List.iter member file.capabilities;
    List.iter derive file.equalities;
    List.iter implement (Type_checker.providers file);
    let declare decl =
      let definition = lower file.core decl in
      let live = Liveness.analyze definition in
      match definition with
      | Function (b, fn) ->
          Hashtbl.add globals b.id (closure live initial ~self:b fn)
      | Value (b, result) ->
          Hashtbl.add globals b.id
            (body live (ref initial) [] no_turn result.node)
    in
    List.iter declare file.functions;
    List.iter declare file.values
  in
  List.iter install program.modules;
  let entry = List.hd (List.rev program.modules) in
  fun name implicit ->
    let decl =
      List.find (fun d -> (Ast.decl_name d).node = name) entry.functions
    in
    let fn = Core.binding entry.core (Ast.decl_name decl) in
    let callee = Hashtbl.find globals fn.id in
    let args = List.map (evidence (empty entry.name)) implicit in
    fun inputs -> apply [] callee (args @ inputs)

let call program name =
  let invoke = load program name [] in
  fun inputs -> ignore (invoke (List.map (fun x -> Scalar x) inputs))

let run program =
  let invoke = load program in
  let test (test : Type_checker.test) =
    Printf.printf "Running %s\n%!" (Type_checker.test_id test);
    match invoke test.runs test.evidence [] with
    | Data ((Some "Test", "Pass"), []) -> ()
    | other -> Alcotest.failf "%s: %s" (Type_checker.test_id test) (show other)
  in
  if program.tests = [] then Alcotest.fail "no evaluation tests registered";
  List.iter test program.tests
