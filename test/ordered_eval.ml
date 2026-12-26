open Frontend
open Semantics
open Ordered

module Env = Map.Make (struct
  type t = name

  let compare = compare_name
end)

type value =
  | Scalar of literal
  | Elements of value list
  | Data of (string option * string) * value list
  | Fn of (handlers -> value list -> value)

and handlers = (Core.id * value) list list

let rec show = function
  | Scalar (Int n) -> Int64.to_string n
  | Scalar (Float n) -> string_of_float n
  | Scalar (Char c) -> Printf.sprintf "U+%04X" (Uchar.to_int c)
  | Scalar (String s) -> Printf.sprintf "%S" s
  | Elements xs -> "[" ^ show_all xs ^ "]"
  | Data ((_, name), []) -> name
  | Data ((_, name), xs) -> name ^ "(" ^ show_all xs ^ ")"
  | Fn _ -> "<function>"

and show_all xs = String.concat ", " (List.map show xs)

let local env name =
  match Env.find_opt name env with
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
      | Local name -> Env.add name (local env name) kept
      | Evidence _ -> failwith "unsupported implicit argument")
    names Env.empty

let tag (c : Core.constructor) =
  (Option.map Common.Module_id.key c.owner, c.name)

let pair a b = Data ((Some "Pair", "Pair"), [ a; b ])
let bool b = Data ((None, if b then "True" else "False"), [])

let truth = function
  | Data ((None, "True"), []) -> true
  | Data ((None, "False"), []) -> false
  | _ -> failwith "expected Bool"

let integer (op : Ast.binary_op) a b =
  let checked n overflow =
    if overflow then failwith "integer overflow";
    Scalar (Int n)
  in
  match op with
  | Add ->
      let n = Int64.add a b in
      checked n (n < a <> (b < 0L))
  | Sub ->
      let n = Int64.sub a b in
      checked n (n > a <> (b < 0L))
  | Mul ->
      let n = Int64.mul a b in
      checked n
        ((a = -1L && b = Int64.min_int) || (a <> 0L && Int64.div n a <> b))
  | Mod ->
      let n = Int64.rem a b in
      Scalar (Int (if n <> 0L && n < 0L <> (b < 0L) then Int64.add n b else n))
  | _ -> failwith ("unsupported integer operator " ^ Ast.binary_op_symbol op)

let binary (op : Ast.binary_op) a b =
  match (op, a, b) with
  | Eq, _, _ -> bool (a = b)
  | NotEq, _, _ -> bool (a <> b)
  | _, Scalar (Int x), Scalar (Int y) -> integer op x y
  | Concat, Scalar (String x), Scalar (String y) -> Scalar (String (x ^ y))
  | Cons, x, Elements xs -> Elements (x :: xs)
  | Append, Elements xs, Elements ys -> Elements (xs @ ys)
  | _ -> failwith ("unsupported operator " ^ Ast.binary_op_symbol op)

let rec matches env pattern value =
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
  | Name b, _ -> Some (Env.add (Source b) value env)
  | Constant x, Scalar y when x = y -> Some env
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

(* The fixtures run just one job. We trim at every possible wait, whether or
   not that call reaches pause. No timing or queueing is simulated here. *)
let foreign (b : Core.binding) _ args =
  match (Option.map Common.Module_id.key b.id.owner, b.name, args) with
  | Some "Task", "schedule", [ job ] -> apply [] job []
  | Some "Task", "pause", [ answer ] -> answer
  | _ -> failwith ("unsupported foreign function " ^ b.name)

let no_turn _ = failwith "turn outside a function"

let run (program : Type_checker.program) =
  let globals = Hashtbl.create 128 in
  let read env = function
    | Source ({ scope = Top_level; _ } as b) -> (
        match b.kind with
        | Operation _ -> Fn (perform b.id)
        | Foreign _ -> Fn (foreign b)
        | Value | Function -> Hashtbl.find globals b.id)
    | name -> local env name
  in
  let operand env = function
    | Literal x -> Scalar x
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
      frame := Env.add name value !frame;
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
        if callee.evidence <> [] then failwith "unsupported evidence transfer";
        again (List.map at arguments)
  and closure live env ?self ?state fn =
    let captures = Liveness.captures live fn in
    let lexical = keep env captures in
    let rec invoke handlers args =
      let handlers = if fn.entry.handlers then handlers else [] in
      let env =
        match self with
        | None -> lexical
        | Some b -> Env.add (Source b) (Fn invoke) lexical
      in
      let env =
        match state with
        | None -> env
        | Some (b, current) -> Env.add (Source b) !current env
      in
      let param env p v =
        match p with None -> env | Some b -> Env.add (Source b) v env
      in
      let rec turn env args =
        let frame = ref (List.fold_left2 param env fn.params args) in
        let again args =
          (* The next turn gets what survived, not a new copy of [lexical]. *)
          let kept = keep !frame captures in
          let kept =
            match self with
            | Some b when Env.mem (Source b) !frame ->
                Env.add (Source b) (local !frame (Source b)) kept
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
    | Unary (Not, a) -> bool (not (truth (at a)))
    | Unary (Negate, a) ->
        integer Sub 0L
          (match at a with Scalar (Int n) -> n | _ -> failwith "expected Int")
    | Unary (NegateFloat, _) -> failwith "unsupported float arithmetic"
    | Binary (op, a, b, None) -> binary op (at a) (at b)
    | Bind_evidence _ | Binary (_, _, _, Some _) ->
        failwith "unsupported evidence"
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
          | Named { evidence = []; binding; _ } -> read !frame (Source binding)
          | Named _ -> failwith "unsupported implicit argument"
          | Construct c -> operand !frame (Constructor c)
          | Computed a -> at a
        in
        let args = List.map at call.arguments in
        (match Liveness.at_call live call with
        | Immediate -> ()
        | Forward -> frame := Env.empty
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
    let declare decl =
      let definition = lower file.core decl in
      let live = Liveness.analyze definition in
      match definition with
      | Function (b, fn) -> Hashtbl.add globals b.id (closure live Env.empty fn)
      | Value (b, result) ->
          Hashtbl.add globals b.id
            (body live (ref Env.empty) [] no_turn result.node)
    in
    List.iter declare file.functions;
    List.iter declare file.values
  in
  List.iter install program.modules;
  let entry = List.hd (List.rev program.modules) in
  let test (test : Type_checker.test) =
    let decl =
      List.find (fun d -> (Ast.decl_name d).node = test.runs) entry.functions
    in
    let fn = Core.binding entry.core (Ast.decl_name decl) in
    Printf.printf "Running %s\n%!" (Type_checker.test_id test);
    match apply [] (Hashtbl.find globals fn.id) [] with
    | Data ((Some "Test", "Pass"), []) -> ()
    | other -> Alcotest.failf "%s: %s" (Type_checker.test_id test) (show other)
  in
  if program.tests = [] then Alcotest.fail "no evaluation tests registered";
  List.iter test program.tests
