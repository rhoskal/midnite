open Ordered

type item = Local of Ordered.name | Evidence of int

module Values = Set.Make (struct
  type t = item

  let compare a b =
    match (a, b) with
    | Local x, Local y -> compare_name x y
    | Evidence x, Evidence y -> Int.compare x y
    | Local _, Evidence _ -> -1
    | Evidence _, Local _ -> 1
end)

type wait = Immediate | Forward | Resume of Values.t

type t = {
  calls : (int, wait) Hashtbl.t;
  functions : (int, Values.t) Hashtbl.t;
}

let at_call t call = Hashtbl.find t.calls call.site
let captures t fn = Hashtbl.find t.functions fn.index
let forget live b = Values.remove (Local (Source b)) live

let use live = function
  | Source { scope = Top_level; _ } -> live
  | name -> Values.add (Local name) live

let rec evidence live (arg : Evidence.argument) =
  match arg with
  | Representation _ | Primitive | Rational_order | Equal _ -> live
  | Elements part -> evidence live part
  | Bound id -> Values.add (Evidence id) live
  | Provided { arguments; _ } -> List.fold_left evidence live arguments
  | Let (bindings, result) ->
      let bind (id, arg) live =
        evidence (Values.remove (Evidence id) live) arg
      in
      List.fold_right bind bindings (evidence live result)

let reference live (r : Core.reference) =
  List.fold_left evidence (use live (Source r.binding)) r.evidence

let literal live (value : literal) =
  match value with
  | Generic { parameter; _ } -> Values.add (Evidence parameter) live
  | Int _ | Rational _ | Float _ | String _ | Char _ -> live

let constant live value equal =
  let live = literal live value in
  match equal with None -> live | Some arg -> evidence live arg

let operand live = function
  | Read name -> use live name
  | Literal value -> literal live value
  | Constructor _ -> live

let atom live a = operand live a.node
let atoms = List.fold_left atom

type caller = { suspension : Core.suspension; turn : Values.t }
type destination = Return | Continue of Values.t

(* [here] is used on the paths to this destination; [all] also includes
   whatever comes after it. Extend both incrementally. A wait can share
   [all] as is, and joining branches only needs to add the other arm's
   [here], never merge two copies of the same large continuation. *)
type inputs = { here : Values.t; all : Values.t; joins : int }

let start destination =
  let all =
    match destination with Return -> Values.empty | Continue all -> all
  in
  { here = Values.empty; all; joins = 0 }

let map f inputs =
  let here = f inputs.here in
  let all = if inputs.here == inputs.all then here else f inputs.all in
  { inputs with here; all }

let add_names inputs names = map (Values.union names) inputs

(* Both arms already include the same destination. Keep the [all] of the
   arm with more joins, so we don't repeatedly merge a growing [here] with
   that destination along a chain of nested choices. Each time an arm is
   added to another, its weight (joins + 1) at least doubles. Counting the
   names themselves would require walking the sets. *)
let join a b =
  let inputs =
    if a.joins >= b.joins then add_names a b.here else add_names b a.here
  in
  { inputs with joins = a.joins + b.joins + 1 }

(* The inner paths already include the rest in [all]. Names bound on those
   paths are fresh, so removing them cannot remove an input of the rest. *)
let precede rest inner =
  let here =
    if rest.here == rest.all then inner.all
    else Values.union rest.here inner.here
  in
  { here; all = inner.all; joins = rest.joins + inner.joins }

let analyze definition =
  let t = { calls = Hashtbl.create 16; functions = Hashtbl.create 4 } in
  let rec body caller destination path =
    let next = body caller destination in
    let before name rest = map (Values.remove (Local name)) (next rest) in
    let branch (pattern, path) =
      map (fun live -> fold_bindings ~constant forget live pattern) (next path)
    in
    match path with
    | Bind (name, step, rest) ->
        operation caller ~tail:false (before name rest) step.node
    | Block (name, block, rest) ->
        let rest = before name rest in
        precede rest (body caller (Continue rest.all) block.node)
    | Finish step ->
        operation caller ~tail:(destination = Return) (start destination)
          step.node
    | Recur { callee; arguments; _ } ->
        let live = List.fold_left evidence caller.turn callee.evidence in
        let here = atoms live arguments in
        { here; all = here; joins = 0 }
    | Define (binding, fn, rest) ->
        add_names (before (Source binding) rest) (named binding fn)
    | Unpack (p, value, rest)
    | On_success { payload = p; value; next = rest; _ } ->
        (* A failure needs only [value] and the shared destination. *)
        map (fun live -> atom live value) (branch (p, rest))
    | Assert { condition; next = rest; _ } ->
        map (fun live -> atom live condition) (next rest)
    | If (test, yes, no) ->
        let inputs = join (next yes) (next no) in
        map (fun live -> atom live test) inputs
    | Match (value, branches) ->
        let add inputs b = join (branch b) inputs in
        let inputs = List.fold_left add (start destination) branches in
        map (fun live -> atom live value) inputs
  and operation caller ~tail inputs op =
    let read f = map f inputs in
    match op with
    | Atom value -> read (fun live -> operand live value)
    | Bind_evidence r -> read (fun live -> reference live r)
    | Not a | Field (a, _) -> read (fun live -> atom live a)
    | Negate (a, kind) -> read (fun live -> evidence (atom live a) kind)
    | Binary (_, a, b, selection) ->
        read (fun live ->
            let live = atom (atom live a) b in
            match selection with
            | Direct -> live
            | Compare arg | Preserve arg -> evidence live arg
            | Divide (x, y) -> evidence (evidence live x) y)
    | List xs -> read (fun live -> atoms live xs)
    | Update (_, base, changes) ->
        read (fun live ->
            List.fold_left
              (fun live (_, a) -> atom live a)
              (atom live base) changes)
    | Call call ->
        (* The callee's convention is unchanged. A plain caller cannot pass a
           wait out, even through a general entry. Record only the work after
           the call, before adding the callee and its arguments. *)
        let wait =
          match (caller.suspension, call.invocation.suspension) with
          | Immediate, _ | _, Immediate -> Immediate
          | May_suspend, May_suspend ->
              if tail then Forward else Resume inputs.all
        in
        Hashtbl.replace t.calls call.site wait;
        read (fun live ->
            let live = atoms live call.arguments in
            match call.target with
            | Named r -> reference live r
            | Construct _ -> live
            | Computed fn -> atom live fn)
    | Lambda fn -> add_names inputs (function_ Values.empty Return fn)
    | Handle { initial; target; answers } ->
        (* The frame holds the answers' captures independently of the caller.
           Only a stateful handler needs to pair the target with the final
           state and to commit each answer before returning. *)
        let destination =
          if tail && initial = None then Return else Continue inputs.all
        in
        let inputs = precede inputs (body caller destination target.node) in
        let inputs, bound, finish =
          match initial with
          | None -> (inputs, Values.empty, Return)
          | Some (state, seed) ->
              ( map (fun live -> atom live seed) inputs,
                Values.singleton (Local (Source state)),
                Continue Values.empty )
        in
        let answer inputs (_, fn) =
          add_names inputs (function_ bound finish fn)
        in
        List.fold_left answer inputs answers
  and named (binding : Core.binding) fn =
    let parameter bound id = Values.add (Evidence id) bound in
    let bound = List.fold_left parameter Values.empty binding.parameters in
    function_ ~self:binding bound Return fn
  and function_ ?self bound finish fn =
    match Hashtbl.find_opt t.functions fn.index with
    | Some free -> free
    | None ->
        let parameter bound = function
          | None -> bound
          | Some b -> Values.add (Local (Source b)) bound
        in
        let bound = List.fold_left parameter bound fn.params in
        let visit turn =
          let caller = { suspension = fn.entry.suspension; turn } in
          (body caller finish fn.result.node).here
        in
        let turn = Values.diff (visit Values.empty) bound in
        (* A back edge preserves the lexical inputs, not this turn's old
           arguments. They can't add new inputs, so one more walk suffices.
           A local function can use itself as a value without capturing it. *)
        if fn.loop && not (Values.is_empty turn) then ignore (visit turn);
        let free = match self with None -> turn | Some b -> forget turn b in
        Hashtbl.add t.functions fn.index free;
        free
  in
  (match definition with
  | Function (binding, fn) -> ignore (named binding fn)
  | Value (_, result) ->
      let caller =
        { suspension = (entry definition).suspension; turn = Values.empty }
      in
      ignore (body caller Return result.node));
  t
