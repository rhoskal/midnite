type need = Eq | Comparable | Custom of string

let constraint_name = function
  | Eq -> "Eq"
  | Comparable -> "Comparable"
  | Custom name -> name

type row = { id : Requirements.variable; level : int }

type invocation =
  | Uses of Requirements.group list * Common.Location.t option
  | Row of row

let pure = Uses ([], None)
let uses = function [] -> "" | names -> " uses " ^ String.concat ", " names

type binder = { spelling : string; declared_by : string option }
type supply = int ref
type domain = Any | Number | Fractional
type number_scope = { depth : int; mutable closed : bool }

type parameter = {
  number : int;
  needs : need list;
  default_at : number_scope option;
  domain : domain;
  rank : int;
}

let supply () = ref 0

let parameter ?default_at ?(domain = Any) supply needs =
  let number = !supply in
  incr supply;
  { number; needs; default_at; domain; rank = 0 }

(* An ordinary unknown, e.g. the element of [], doesn't delay a numeric
   choice. An enclosing parameter or calculation does, even through data
   or a callback. A variable can outlive that callback, though: once its
   definition closes, it is an ordinary unknown again. *)
let outer a b =
  let live = function Some { closed = true; _ } -> None | scope -> scope in
  match (live a, live b) with
  | None, scope | scope, None -> scope
  | Some x, Some y -> if x.depth <= y.depth then a else b

type t =
  | Int
  | Dec
  | Float
  | String
  | Char
  | Bytes
  | Named of string * t list
  | Function of t list * invocation * t
  | Variable of variable ref

and variable =
  | Unsolved of int * parameter
  | Solved of int * t
  | Separate of t
  | Rigid of binder * int * parameter
  | Quantified of binder option * parameter

let bool = Named ("Bool", [])
let list element = Named ("List", [ element ])

let fresh ?default_at ?domain supply ~level =
  Variable (ref (Unsolved (level, parameter ?default_at ?domain supply [])))

(* Moving an ordinary unknown out to the level of a capture does not move
   this occurrence's future arrows. A local parameter joined with a capture
   still gets its own invocation requirements at every use. *)
let move ~level own p = Solved (own, Variable (ref (Unsolved (level, p))))

let rigid supply ~level ~owner spelling =
  let name = { spelling; declared_by = Some owner } in
  Variable (ref (Rigid (name, level, parameter supply [])))

let quantified supply spelling =
  let name = { spelling; declared_by = None } in
  Variable (ref (Quantified (Some name, parameter supply [])))

let operations = function Comparable -> [ Comparable; Eq ] | need -> [ need ]

let covers held need =
  List.exists (fun promise -> List.mem need (operations promise)) held

let including held need =
  if covers held need then held
  else List.filter (fun other -> not (covers [ need ] other)) held @ [ need ]

let rename_need name = function
  | Custom n -> Custom (name n)
  | (Eq | Comparable) as need -> need

let rec resolve ty =
  match ty with
  | Variable { contents = Solved (_, ty) | Separate ty } -> resolve ty
  | _ -> ty

let numeric_default ty =
  match resolve ty with
  | Variable { contents = Unsolved (_, { domain = Number; _ }) } -> Some Int
  | Variable { contents = Unsolved (_, { domain = Fractional; _ }) } -> Some Dec
  | _ -> None

let preview ty =
  match numeric_default ty with Some t -> t | None -> resolve ty

let rec fully_known ?(defaults = false) ty =
  let fully_known = fully_known ~defaults in
  match if defaults then preview ty else resolve ty with
  | Variable { contents = Unsolved _ } | Function (_, Row _, _) -> false
  | Named (_, args) -> List.for_all fully_known args
  | Function (params, Uses _, result) ->
      List.for_all fully_known params && fully_known result
  | Int | Dec | Float | Char | String | Bytes | Variable _ -> true

let distinct ~level ty = Variable (ref (Solved (level, ty)))

(* Unifying x and y in [if flag then x else y] says nothing about which
   calls need x, y or both. In particular x and y need not be functions
   yet. Keep their ordinary link until an arrow (or a type containing one)
   is needed. Its parts still link to the same ordinary variables. *)
let expose ~fresh ty =
  match ty with
  | Variable { contents = Separate part } -> part
  | Variable ({ contents = Solved (level, _) } as variable) -> (
      let separate part =
        variable := Separate part;
        part
      in
      let child = distinct ~level in
      match resolve ty with
      | Function (params, _, result) ->
          separate
            (Function (List.map child params, fresh ~level, child result))
      | Named (name, arguments) ->
          separate (Named (name, List.map child arguments))
      | Variable _ -> ty
      | (Int | Dec | Float | String | Char | Bytes) as part -> part)
  | _ -> ty

let rec map ~name ~variable ty =
  let copy = map ~name ~variable in
  match resolve ty with
  | (Int | Dec | Float | String | Char | Bytes) as same -> same
  | Variable v -> variable v
  | Named (type_name, arguments) ->
      Named (name type_name, List.map copy arguments)
  | Function (params, invocation, result) ->
      let invocation =
        match invocation with
        | Uses (groups, at) ->
            Uses (List.map (Requirements.rename name) groups, at)
        | Row _ -> invocation
      in
      Function (List.map copy params, invocation, copy result)

let rename name ty =
  (* A constraint keeps its position even if the importer gives it a new
     name. All occurrences must share one variable in the new signature. *)
  let copies = ref [] in
  let variable v =
    match !v with
    | Quantified (binder, p)
      when List.exists (function Custom _ -> true | _ -> false) p.needs -> (
        match List.assq_opt v !copies with
        | Some copy -> copy
        | None ->
            let needs = List.map (rename_need name) p.needs in
            let copy = Variable (ref (Quantified (binder, { p with needs }))) in
            copies := (v, copy) :: !copies;
            copy)
    | _ -> Variable v
  in
  map ~name ~variable ty

let specialize ty ~at = map ~name:Fun.id ~variable:(fun _ -> at) ty

let constructor_fields ~arguments = function
  | Function (fields, _, Named (_, parameters)) ->
      let bind param arg =
        match param with
        | Variable v -> (v, arg)
        | _ -> invalid_arg "Types: not a constructor parameter"
      in
      let bindings = List.map2 bind parameters arguments in
      let variable v = List.assq v bindings in
      List.map (map ~name:Fun.id ~variable) fields
  | _ -> invalid_arg "Types: not a constructor"

type step = { operation : need; head : string; index : int; requires : need }
type missing = { missing : need; lacking : t; via : step list }
type unmet = { need : need; needed_by : t; cause : missing }
type failure = Mismatch | Infinite of t * t | Unmet of unmet

exception Failed of failure

type requirements = need -> t -> need list list option

(* Only the actual arguments can be visited. Keep their positions, even when
   two arguments coincide or one of them needs no operations. *)
let iter_inputs part parameters f =
  match (part, parameters) with
  | Named (head, args), _ ->
      List.iteri
        (fun index (arg, needs) ->
          List.iter (fun need -> f head index (arg, need)) needs)
        (List.combine args parameters)
  | _, [] -> ()
  | _ -> invalid_arg "Types: prerequisites on a type without arguments"

module Variables = Hashtbl.Make (struct
  type t = variable ref

  let equal = ( == )

  let hash v =
    match !v with
    | Unsolved (_, p) | Rigid (_, _, p) | Quantified (_, p) -> p.number
    | Solved _ | Separate _ -> assert false
end)

(* All the operations on one application ask about the same immediate
   arguments. Share the answers *there*, not in one table hashing entire
   types. Otherwise e.g. thousands of separately instantiated Pair<Int, Int>
   collide in one bucket. Only variables must be shared across paths. *)
let memoize_needs reduce =
  let variables = Variables.create 4 in
  let rec visit siblings (ty, need) =
    let part = resolve ty in
    let lookup =
      match part with
      | Variable v -> (
          match Variables.find_opt variables v with
          | Some node -> node
          | None ->
              let node = cache part in
              Variables.add variables v node;
              node)
      | _ -> (
          match List.assq_opt part !siblings with
          | Some node -> node
          | None ->
              let node = cache part in
              siblings := (part, node) :: !siblings;
              node)
    in
    lookup need
  and cache part =
    let answers = ref [] and children = ref [] in
    fun need ->
      match List.assoc_opt need !answers with
      | Some result -> result
      | None ->
          let result = reduce (visit children) (part, need) in
          answers := (need, result) :: !answers;
          result
  in
  visit (ref [])

(* Reduce a constraint on a known type to the constraints on its arguments.
   An implementation can ask for different constraints, or none at all. *)
let outstanding ~requirements need ty =
  let exception Missing of missing in
  let pending = ref [] in
  let reduce visit (part, need) =
    let unmet () =
      raise (Missing { missing = need; lacking = part; via = [] })
    in
    match part with
    | Variable { contents = Unsolved _ } -> pending := (part, need) :: !pending
    | Variable { contents = Rigid (_, _, p) | Quantified (_, p) } ->
        if not (covers p.needs need) then unmet ()
    | Variable _ -> assert false
    | _ -> (
        match requirements need part with
        | None -> unmet ()
        | Some parameters ->
            iter_inputs part parameters
              (fun head index ((_, requires) as pair) ->
                try visit pair
                with Missing cause ->
                  let step = { operation = need; head; index; requires } in
                  raise (Missing { cause with via = step :: cause.via })))
  in
  try
    memoize_needs reduce (ty, need);
    Ok (List.rev !pending)
  with Missing cause -> Error cause

let unification ~commit ?on_change ~requirements expected actual =
  (* Every change made so far, most recent first, with what it replaced. *)
  let trail = ref [] in
  let set variable state =
    trail := (variable, !variable) :: !trail;
    variable := state
  in
  (* Solve [variable], which lives at [level] and has [p.needs], as [ty].
     Everything in [ty] is now reachable from wherever [variable] is, so its
     unsolved variables move up to [level]. A rigid variable from deeper down
     cannot follow them: it means something only inside its own [fun]. And
     [ty] has to meet the need, which is passed on to what is still unknown
     in it. *)
  let solve variable level p ty =
    (match (p.domain, ty) with
    | Any, _ | Number, Int | (Number | Fractional), (Dec | Float) -> ()
    | _ -> raise (Failed Mismatch));
    let rec absorb part =
      match resolve part with
      | Int | Dec | Float | String | Char | Bytes -> ()
      | Named (_, arguments) -> List.iter absorb arguments
      | Function (params, _, result) ->
          List.iter absorb params;
          absorb result
      | Variable other when other == variable ->
          raise (Failed (Infinite (Variable variable, ty)))
      | Variable other -> (
          match !other with
          | Unsolved (other_level, other_param) ->
              let default_at = outer other_param.default_at p.default_at in
              if other_level > level then
                set other
                  (move ~level other_level { other_param with default_at })
              else if default_at <> other_param.default_at then
                set other
                  (Unsolved (other_level, { other_param with default_at }))
          | Rigid (_, rigid_level, _) ->
              if rigid_level > level then raise (Failed Mismatch)
          | Solved _ | Separate _ | Quantified _ ->
              invalid_arg "Types.unify: a type that was not instantiated")
    in
    let require need =
      match outstanding ~requirements need ty with
      | Error cause ->
          raise (Failed (Unmet { need; needed_by = Variable variable; cause }))
      | Ok pending ->
          List.iter
            (function
              | Variable ({ contents = Unsolved (level, p) } as other), need ->
                  if not (covers p.needs need) then
                    set other
                      (Unsolved
                         (level, { p with needs = including p.needs need }))
              | _ -> assert false)
            pending
    in
    absorb ty;
    List.iter require p.needs;
    set variable (Solved (level, ty))
  in
  let rec same expected actual =
    match (resolve expected, resolve actual) with
    | Variable one, Variable other when one == other -> ()
    | ( Variable ({ contents = Unsolved (l, p) } as left),
        Variable ({ contents = Unsolved (r, q) } as right) ) ->
        (* Keep links short both for left-to-right lists and for right-nested
           chains of [::] or [else if]. The outer level must win across scopes
           to keep the inner occurrence's invocation requirements separate. *)
        let rank = if p.rank = q.rank then p.rank + 1 else max p.rank q.rank in
        let needs = List.fold_left including q.needs p.needs in
        let default_at = outer p.default_at q.default_at in
        let domain =
          match (p.domain, q.domain) with
          | Fractional, _ | _, Fractional -> Fractional
          | Number, _ | _, Number -> Number
          | Any, Any -> Any
        in
        let link root keep child =
          set root
            (Unsolved (min l r, { keep with needs; default_at; domain; rank }));
          set child (Solved (max l r, Variable root))
        in
        if l < r || (l = r && p.rank >= q.rank) then link left p right
        else link right q left
    | Variable ({ contents = Unsolved (level, p) } as variable), ty
    | ty, Variable ({ contents = Unsolved (level, p) } as variable) ->
        solve variable level p ty
    | Int, Int
    | Dec, Dec
    | Float, Float
    | String, String
    | Char, Char
    | Bytes, Bytes ->
        ()
    | Named (name, arguments), Named (other_name, other_arguments)
      when name = other_name
           && List.compare_lengths arguments other_arguments = 0 ->
        List.iter2 same arguments other_arguments
    | Function (params, _, result), Function (other_params, _, other_result)
      when List.compare_lengths params other_params = 0 ->
        List.iter2 same params other_params;
        same result other_result
    | _ -> raise (Failed Mismatch)
  in
  let result =
    try Ok (same expected actual) with Failed failure -> Error failure
  in
  if (not commit) || Result.is_error result then
    List.iter (fun (variable, state) -> variable := state) !trail
  else
    begin match on_change with
    | None -> ()
    | Some notify ->
        (* A change of rank, needs or default scope alone doesn't affect
           which unknown a read waits for. Only report committed changes. *)
        List.iter
          (fun (variable, before) ->
            match (before, !variable) with
            | Unsolved (l, p), Unsolved (r, q) when l = r && p.domain = q.domain
              ->
                ()
            | Unsolved (_, p), _ -> notify p.number
            | _ -> assert false)
          !trail
    end;
  result

let unify = unification ~commit:true

let can_unify ~requirements expected actual =
  Result.is_ok (unification ~commit:false ~requirements expected actual)

let rec visit_variables f ty =
  match resolve ty with
  | Int | Dec | Float | String | Char | Bytes -> ()
  | Named (_, arguments) -> List.iter (visit_variables f) arguments
  | Function (params, _, result) ->
      List.iter (visit_variables f) params;
      visit_variables f result
  | Variable variable -> f variable

let generalize ~level =
  visit_variables (fun variable ->
      match !variable with
      | Unsolved (own, p) when own > level -> variable := Quantified (None, p)
      | Rigid (name, own, p) when own > level ->
          variable := Quantified (Some name, p)
      | _ -> ())

let hold ?default_at ~level =
  visit_variables (fun variable ->
      match !variable with
      | Unsolved (own, p) ->
          let default_at = outer p.default_at default_at in
          if own > level then variable := move ~level own { p with default_at }
          else if default_at <> p.default_at then
            variable := Unsolved (own, { p with default_at })
      | _ -> ())

let instance supply ~level =
  (* The fresh variable that stands in for each quantified one, most recent
     first, and the need that it takes over. *)
  let replacements = ref [] in
  fun ~invocation ty ->
    let rec copy ty =
      match ty with
      | Int | Dec | Float | String | Char | Bytes -> ty
      | Named (name, arguments) -> Named (name, List.map copy arguments)
      | Function (params, call, result) ->
          (* The parameters first, so that the needs come out in the order the
           type is read. *)
          let params = List.map copy params in
          Function (params, invocation call, copy result)
      | Variable _ -> (
          match resolve ty with
          | Variable ({ contents = Quantified (_, p) } as variable) -> (
              match List.assq_opt variable !replacements with
              | Some (replacement, _) -> replacement
              | None ->
                  let replacement =
                    Variable (ref (Unsolved (level, parameter supply p.needs)))
                  in
                  replacements :=
                    (variable, (replacement, p.needs)) :: !replacements;
                  replacement)
          | _ -> ty)
    in
    let copied = copy ty in
    let needing =
      List.concat_map
        (fun (_, (replacement, needs)) ->
          List.map (fun need -> (replacement, need)) needs)
        (List.rev !replacements)
    in
    (copied, needing)

let instantiate supply ~level ty = instance supply ~level ~invocation:Fun.id ty

(* The variables of [ty] that are not solved, added to [found], which holds the
   most recently found first. *)
let rec variables found ty =
  match resolve ty with
  | Int | Dec | Float | String | Char | Bytes -> found
  | Named (_, arguments) -> List.fold_left variables found arguments
  | Function (params, _, result) ->
      variables (List.fold_left variables found params) result
  | Variable variable ->
      if List.memq variable found then found else variable :: found

let unsolved ty =
  variables [] ty |> List.rev
  |> List.filter_map (fun variable ->
      match !variable with
      | Unsolved _ -> Some (Variable variable)
      | Solved _ | Separate _ | Rigid _ | Quantified _ -> None)

let needs ?above ty =
  variables [] ty |> List.rev
  |> List.concat_map (fun variable ->
      let found needs =
        List.map (fun need -> (Variable variable, need)) needs
      in
      match !variable with
      | (Unsolved (level, p) | Rigid (_, level, p))
        when Option.fold ~none:true ~some:(fun outer -> level > outer) above ->
          found p.needs
      | Quantified (_, p) when above = None -> found p.needs
      | _ -> [])

(* The parameters of one instance can end up standing for the same variable,
   or for types that in turn ask something of that variable. Its own needs may
   also include unrelated constraints from other uses in the caller. *)
let instance_needs ~requirements = function
  | [] -> []
  | asked ->
      let rec add v need = function
        | [] -> [ (v, [ need ]) ]
        | (w, held) :: rest when v == w -> (v, including held need) :: rest
        | first :: rest -> first :: add v need rest
      in
      let found = ref [] in
      let reduce visit = function
        | Variable v, need -> found := add v need !found
        | part, need ->
            Option.iter
              (fun ps -> iter_inputs part ps (fun _ _ -> visit))
              (requirements need part)
      in
      List.iter (memoize_needs reduce) asked;
      List.concat_map
        (fun (v, needs) -> List.map (fun need -> (Variable v, need)) needs)
        !found

let add_need ty need =
  match resolve ty with
  | Variable ({ contents = Unsolved (level, p) } as variable) ->
      variable := Unsolved (level, { p with needs = including p.needs need })
  | Variable ({ contents = Rigid (name, level, p) } as variable) ->
      variable := Rigid (name, level, { p with needs = including p.needs need })
  | _ -> invalid_arg "Types.add_need: neither an unsolved nor a rigid variable"

(* [a] to [z], then [a1] to [z1], and so on. *)
let letter index =
  let name = String.make 1 (Char.chr (Char.code 'a' + (index mod 26))) in
  if index < 26 then name else name ^ string_of_int (index / 26)

let printer ?owner ?(avoid = fun _ -> false) types =
  let written variable =
    match !variable with
    | Rigid (name, _, _) | Quantified (Some name, _) -> (
        (* Mutually recursive functions can each have an [a]. A name written
           on the other function is inferred here. Give it a fresh spelling
           rather than changing what [a] means in the body. *)
        match (owner, name.declared_by) with
        | Some here, Some there when here <> there -> None
        | _ -> Some name.spelling)
    | Unsolved _ | Solved _ | Separate _ | Quantified (None, _) -> None
  in
  let all =
    List.rev (List.fold_left variables [] types)
    |> List.filter (fun v -> numeric_default (Variable v) = None)
  in
  let names = ref [] in
  let taken name = List.exists (fun (_, other) -> other = name) !names in
  (* A letter we passed over stays unavailable for the rest of this printer. *)
  let next_letter = ref 0 in
  let name_of variable =
    match List.assq_opt variable !names with
    | Some name -> name
    | None ->
        let rec first_free candidate next =
          let name = candidate !next in
          incr next;
          if taken name || avoid name then first_free candidate next else name
        in
        let name =
          match written variable with
          | Some name when not (taken name) -> name
          | Some name ->
              (* Two variables with one name can only meet among functions that
                 call each other; a number keeps them apart. *)
              first_free (fun index -> name ^ string_of_int index) (ref 2)
          | None -> first_free letter next_letter
        in
        names := (variable, name) :: !names;
        name
  in
  (* Names that were written come first, so that no letter is handed out
     before a signature that uses it has been seen. *)
  let named, unnamed = List.partition (fun v -> written v <> None) all in
  List.iter (fun variable -> ignore (name_of variable)) (named @ unnamed);
  let rec print ty =
    match preview ty with
    | Int -> "Int"
    | Dec -> "Dec"
    | Float -> "Float"
    | String -> "String"
    | Char -> "Char"
    | Bytes -> "Bytes"
    | Named (name, []) -> name
    | Named (name, arguments) ->
        (* Applied between angle brackets: [Option<Int>]. *)
        Printf.sprintf "%s<%s>" name
          (String.concat ", " (List.map print arguments))
    | Function (params, invocation, result) ->
        (* The result is a whole type, so a function that returns a function
           needs no parentheses: [(Int) -> (Int) -> Int]. *)
        Printf.sprintf "(%s)%s -> %s"
          (String.concat ", " (List.map print params))
          (match invocation with
          | Uses (names, _) -> uses (List.map Requirements.name names)
          | Row _ -> "")
          (print result)
    | Variable variable -> name_of variable
  in
  print

let example ~default ty =
  let variable v = match !v with Unsolved _ -> default | _ -> Variable v in
  let ty = map ~name:Fun.id ~variable ty in
  printer [ ty ] ty
