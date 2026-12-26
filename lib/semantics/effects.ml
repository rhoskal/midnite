open Common
open Types
open Requirements

type limit = { parameter : group; allowance : group list; at : Location.t }

(* A requirement can come from passing a function, not just calling it.
   Likewise a pure result annotation and a pure arrow are different promises:
   only the former can be relaxed by adding [uses] to the enclosing [fun]. *)
type site = Location.t * [ `Call | `Use | `Result | `Arrow | `Uses | `Fits ]

(* The public contract need not mention an arrow inside a definition. For
   Core and the editor, keep its flows separately, never enlarging the projection
   that generalization or checking a caller sees. Row IDs are local to a file. *)
type observations = {
  mutable flows : unit condition list;
  visible : (variable, group list) Hashtbl.t;
  bounds_at :
    (Location.t, [ `Named of group | `Row of variable ] * group list) Hashtbl.t;
}

type scope = {
  variables : Types.supply;
  observations : observations;
  mutable given : limit list;
  level : int;
  next : int ref;
  empty_rows : (variable, unit) Hashtbl.t;
  local_sources : (string Frontend.Ast.located * variable list) list ref;
  covariant : string -> int -> bool;
  mutable locals : (unit -> unit) list;
  mutable pending : (Location.t * Types.t * Types.t) list;
  mutable conditions : site condition list;
  mutable captures : row list;
}

let create ~variables ~covariant =
  {
    variables;
    observations =
      { flows = []; visible = Hashtbl.create 16; bounds_at = Hashtbl.create 16 };
    level = 0;
    given = [];
    next = ref 0;
    empty_rows = Hashtbl.create 16;
    local_sources = ref [];
    covariant;
    locals = [];
    pending = [];
    conditions = [];
    captures = [];
  }

let enter parent =
  {
    parent with
    level = parent.level + 1;
    locals = [];
    pending = [];
    conditions = [];
    captures = [];
  }

let assume scope limits = scope.given <- limits @ scope.given

let new_row scope ~level =
  let id = !(scope.next) in
  incr scope.next;
  { id; level = min scope.level level }

let fresh scope = Row (new_row scope ~level:scope.level)

let expose scope =
  Types.expose ~fresh:(fun ~level -> Row (new_row scope ~level))

let fits scope at ~actual ~expected =
  if actual != expected then
    scope.pending <- (at, actual, expected) :: scope.pending

let note scope (row : row) =
  if row.level < scope.level && not (List.mem row scope.captures) then
    scope.captures <- row :: scope.captures;
  row.id

let level scope = scope.level
let before_closing scope check = scope.locals <- check :: scope.locals
let add scope condition = scope.conditions <- condition :: scope.conditions

let flow scope ?(except = []) source target =
  if source <> target then add scope (Flow { source; except; target })

let require scope at target groups =
  List.iter (fun group -> add scope (Requires (target, group, at))) groups

(* A handler stops groups on the path to the surrounding invocation, not
   on the invocation itself: the same callback can be called elsewhere.
   Against a fixed promise, [source ∖ except ⊆ groups] is just
   [source ⊆ except ∪ groups]. *)
let pass scope at source ~except ~inside =
  match inside with
  | Row target -> flow scope ~except source (note scope target)
  | Uses (groups, promise) ->
      let limit =
        match (promise, groups, snd at) with
        | None, _, _ -> at
        | Some location, [], `Call -> (location, `Result)
        | Some location, [], _ -> (location, `Arrow)
        | Some location, _, _ -> (location, `Uses)
      in
      add scope (At_most (source, except @ groups, limit))

let contribute scope at actual ~inside =
  match (actual, inside) with
  | Uses ([], _), _ -> ()
  | Row source, _ -> pass scope at (note scope source) ~except:[] ~inside
  | Uses (groups, _), Row target -> require scope at (note scope target) groups
  | Uses (needed, _), Uses _ ->
      let source = (new_row scope ~level:scope.level).id in
      require scope at source needed;
      pass scope at source ~except:[] ~inside

let call scope at = contribute scope (at, `Call)

let handling scope at ~groups ~inside =
  let target = new_row scope ~level:scope.level in
  let except = List.map (fun name -> Group name) groups in
  pass scope (at, `Call) target.id ~except ~inside;
  Row target

(* Do not descend into a shared ordinary type when recording the check. In
   [if flag then x else y] both variables can be solved as functions later.
   Each gets its own arrow, both flowing into the result of the [if]. *)
let settle scope =
  List.iter (fun check -> check ()) (List.rev scope.locals);
  let rec compare ~invariant at actual expected =
    if actual != expected then
      match (expose scope actual, expose scope expected) with
      | Function (args, needs, result), Function (params, allowance, answer) ->
          contribute scope (at, `Use) needs ~inside:allowance;
          if invariant then contribute scope (at, `Use) allowance ~inside:needs;
          List.iter2 (compare ~invariant at) params args;
          compare ~invariant at result answer
      | Named (name, parts), Named (_, others) ->
          List.iteri
            (fun i (part, other) ->
              (* Descend only once even through several invariant types. *)
              compare
                ~invariant:(invariant || not (scope.covariant name i))
                at part other)
            (List.combine parts others)
      | _ -> () (* Still generic: ordinary sharing applies. *)
  in
  List.iter
    (fun (at, actual, expected) -> compare ~invariant:false at actual expected)
    (List.rev scope.pending)

(* Only arrows visible at the boundary and those of captured values have
   to survive projection. Keep the polarity of each occurrence for printing:
   inputs supply requirements and outputs pass them on. *)
type scheme = {
  ty : Types.t;
  owners : string list;
  limits : limit list;
  parameters : (int * group) list;
  inputs : int list;
  outputs : int list;
  captured : row list;
  bounds : (int * bounds) list;
  local : scheme Lazy.t option;
}

let plain ty =
  {
    ty;
    owners = [];
    limits = [];
    parameters = [];
    inputs = [];
    outputs = [];
    captured = [];
    bounds = [];
    local = None;
  }

let declared ~owner ~limits ty = { (plain ty) with owners = [ owner ]; limits }

let introduced owners = function
  | Group _ -> false
  | Parameter (_, owner) -> List.mem owner owners

let typ scheme = scheme.ty

let rec mentioned ty =
  match resolve ty with
  | Function (params, call, result) ->
      let here = match call with Uses (groups, _) -> groups | Row _ -> [] in
      here @ List.concat_map mentioned params @ mentioned result
  | Named (_, args) -> List.concat_map mentioned args
  | Variable _ | Int | Float | Char | String | Bytes -> []

let groups scheme =
  let labels (_, bounds) =
    bounds.required
    @ Option.value ~default:[] bounds.allowed
    @ List.concat_map snd bounds.passes_to
  in
  mentioned scheme.ty
  @ List.concat_map labels scheme.bounds
  @ List.concat_map (fun limit -> limit.allowance) scheme.limits
  |> List.filter_map (function Group name -> Some name | Parameter _ -> None)
  |> List.sort_uniq String.compare

(* An inferred contract can name a group only in a limit or on a path
   between two arrows, without naming it on either arrow. *)
let rename name scheme =
  let groups labels =
    List.map (Requirements.rename name) labels |> List.sort compare
  in
  let bounds (id, bounds) =
    ( id,
      {
        required = groups bounds.required;
        allowed = Option.map groups bounds.allowed;
        passes_to =
          List.map
            (fun (target, except) -> (target, groups except))
            bounds.passes_to;
      } )
  in
  {
    scheme with
    ty = Types.rename name scheme.ty;
    limits =
      List.map
        (fun limit -> { limit with allowance = groups limit.allowance })
        scheme.limits;
    bounds = List.map bounds scheme.bounds;
  }

let boundary scope ty =
  let inputs = ref [] and outputs = ref [] in
  let rec visit ~invariant positive ty =
    match expose scope ty with
    | Function (params, invocation, result) ->
        let params = List.map (visit ~invariant (not positive)) params in
        (match invocation with
        | Uses _ -> ()
        | Row row ->
            let id = note scope row in
            if invariant || not positive then inputs := id :: !inputs;
            if invariant || positive then outputs := id :: !outputs);
        Function (params, invocation, visit ~invariant positive result)
    | Named (name, arguments) ->
        let argument i =
          visit ~invariant:(invariant || not (scope.covariant name i)) positive
        in
        Named (name, List.mapi argument arguments)
    | (Variable _ | Int | Float | Char | String | Bytes) as ty -> ty
  in
  let ty = visit ~invariant:false true ty in
  { (plain ty) with inputs = List.rev !inputs; outputs = List.rev !outputs }

(* An inferred callback type can meet several variables in the enclosing
   signature. The user needs to choose one, not change the result's [uses]. *)
let ambiguous_callback ?(callback = "this callback") ?example at variables =
  let choices prefix =
    List.map
      (fun variable ->
        Printf.sprintf "`%s%s`" prefix (Requirements.name variable))
      variables
    |> String.concat " or "
  in
  let hint =
    match example with
    | Some text ->
        Printf.sprintf "choose %s, for example `%s`" (choices "") text
    | None ->
        Printf.sprintf "give the callback a type with %s before `->`"
          (choices "uses ")
  in
  Diagnostics.fail at ~hint
    (Printf.sprintf "Midnite can't tell which effect variable to use for %s"
       callback)

(* Reinstate the projected graph, not the work that led to it. A captured
   arrow retains its identity; the remaining arrows get new identities at
   each use, even if there are no ordinary type variables at all. *)
let reinstate scope site copy scheme =
  let at = (site, `Use) in
  (* An instance chooses a fresh set for each of its own written parameters,
     shared by the signature, its bounds and any inferred arrows. An outer
     parameter is still rigid here. *)
  let parameters = ref [] in
  let variable group =
    match List.assoc_opt group !parameters with
    | Some row -> row
    | None ->
        let row = new_row scope ~level:scope.level in
        parameters := (group, row) :: !parameters;
        if not (introduced scheme.owners group) then begin
          require scope at row.id [ group ];
          add scope (At_most (row.id, [ group ], at))
        end;
        row
  in
  let split groups = List.partition (introduced scheme.owners) groups in
  let lower target (variables, fixed) =
    require scope at target fixed;
    List.iter (fun group -> flow scope (variable group).id target) variables
  in
  let upper ((location, _) as at) source (variables, fixed) =
    match variables with
    | [] ->
        (* A bound applies to the row chosen for this use. It need not have
           the name, or even the module aliases, of the original signature. *)
        Hashtbl.add scope.observations.bounds_at site (`Row source, fixed);
        add scope (At_most (source, fixed, at))
    | [ group ] -> flow scope ~except:fixed source (variable group).id
    | _ -> ambiguous_callback location variables
  in
  List.iter
    (fun { parameter; allowance; at } ->
      upper (at, `Fits) (variable parameter).id (split allowance))
    scheme.limits;
  let rows =
    List.map
      (fun (id, _) ->
        let row =
          match List.assoc_opt id scheme.parameters with
          | Some p -> variable p
          | None -> (
              match List.find_opt (fun row -> row.id = id) scheme.captured with
              | Some row -> row
              | None -> new_row scope ~level:scope.level)
        in
        (id, row))
      scheme.bounds
  in
  let id old = note scope (List.assoc old rows) in
  List.iter
    (fun (old, bounds) ->
      let source = id old in
      (* Bounds on a capture have already been passed to its owner.
         Only its paths into and out of this instance are new. *)
      if not (List.exists (fun row -> row.id = old) scheme.captured) then begin
        lower source (split bounds.required);
        Option.iter
          (fun groups -> upper at source (split groups))
          bounds.allowed
      end;
      List.iter
        (fun (target, except) -> flow scope ~except source (id target))
        bounds.passes_to)
    scheme.bounds;
  let invocation = function
    | Row row as original -> (
        match List.assoc_opt row.id rows with
        | Some row -> Row row
        | None -> original)
    | Uses (groups, _) as known -> (
        match split groups with
        | [], _ -> known
        | [ one ], [] -> Row (variable one)
        | (variables, fixed) as parts ->
            let row = new_row scope ~level:scope.level in
            lower row.id parts;
            (* [A, e] is a union in both directions. Multiple variables
               occur only at outputs, which contribute to one destination
               and never have to split an incoming requirement. *)
            (match variables with
            | [ _ ]
              when List.for_all (function Group _ -> true | _ -> false) fixed ->
                upper at row.id parts
            | _ -> ());
            Row row)
  in
  copy ~invocation scheme.ty

let instantiate scope at scheme =
  let copy = Types.instance scope.variables ~level:scope.level in
  match scheme.local with
  | None -> reinstate scope at copy scheme
  | Some local ->
      (* The ordinary variables must be fresh now, but a capture may acquire
         arrows later. Give this use its own arrows, then check the finished
         contract against them with this same ordinary substitution. *)
      let ty, needs = copy ~invocation:Fun.id scheme.ty in
      let expected = Types.distinct ~level:scope.level ty in
      before_closing scope (fun () ->
          let actual, _ = reinstate scope at copy (Lazy.force local) in
          fits scope at ~actual ~expected);
      (expected, needs)

(* [boundary] has exposed every arrow of this type. Only ordinary variables
   are still behind links. *)
let with_requirements groups ty =
  let rec write = function
    | Function (params, call, result) ->
        let call =
          match call with
          | Uses _ -> call
          | Row row -> Uses (groups row.id, None)
        in
        Function (List.map write params, call, write result)
    | Named (name, arguments) -> Named (name, List.map write arguments)
    | (Variable _ | Int | Float | Char | String | Bytes) as ty -> ty
  in
  write ty

(* An arrow can occur on both sides, for instance in a value that holds
   a generic function with a written [uses e]. Projection omits the trivial
   path from a variable to itself. *)
let contributions scheme id =
  let paths = (List.assoc id scheme.bounds).passes_to in
  let paths = if List.mem id scheme.outputs then (id, []) :: paths else paths in
  List.filter (fun (output, _) -> List.mem output scheme.outputs) paths

let additional scheme (output, except) groups =
  let mandatory = (List.assoc output scheme.bounds).required in
  List.filter
    (fun group -> not (List.mem group except || List.mem group mandatory))
    groups

(* An allowance on an input describes what its caller can supply. Propagate
   it to uses inside the definition, whether the input is generalized by a
   [fun] or fixed by a top-level value. *)
let observe_input observed id groups =
  List.iter
    (fun group -> observed.flows <- Requires (id, group, ()) :: observed.flows)
    groups

(* A top-level value must have one monomorphic type, determined here, not
   by the first call. A finite cap supplies an input allowance only if
   varying the input cannot vary any output. Never use the display of a
   generic signature to specialize a value. *)
let specialize observed scheme =
  let exception Undecided in
  let choose id =
    let bounds = List.assoc id scheme.bounds in
    if not (List.mem id scheme.inputs) then bounds.required
    else
      match bounds.allowed with
      | Some groups
        when List.for_all
               (fun path -> additional scheme path groups = [])
               (contributions scheme id) ->
          observe_input observed id groups;
          groups
      | _ -> raise Undecided
  in
  try Ok (plain (with_requirements choose scheme.ty))
  with Undecided ->
    (* One possible annotation, not a choice to make on the user's behalf. *)
    let least id = (List.assoc id scheme.bounds).required in
    Error (with_requirements least scheme.ty)

(* Preserve written names. Keep fresh effect variables distinct from each
   other and from the variables of the ordinary type. *)
let name_arrows ~scope ~avoid ~show scheme =
  let reserved = ref [] in
  let rec reserve ty =
    match resolve ty with
    | Function (params, call, result) ->
        (match call with
        | Uses (groups, _) ->
            reserved := List.map Requirements.name groups @ !reserved
        | Row _ -> ());
        List.iter reserve params;
        reserve result
    | Named (_, args) -> List.iter reserve args
    | Variable _ -> reserved := show ty :: !reserved
    | _ -> ()
  in
  reserve scheme.ty;
  let fresh ~rest =
    let rec free n =
      let candidate =
        if rest then if n = 0 then "rest" else "rest" ^ string_of_int n
        else
          match n with 0 -> "e" | 1 -> "h" | _ -> "e" ^ string_of_int (n - 1)
      in
      if avoid candidate || List.mem candidate !reserved then free (n + 1)
      else (
        reserved := candidate :: !reserved;
        Parameter (candidate, ""))
    in
    free 0
  in
  let uses, limits =
    Effect_signature.describe ~fresh ~inputs:scheme.inputs
      ~outputs:scheme.outputs ~parameters:scheme.parameters
      ~limits:
        (List.map
           (fun limit -> (limit.parameter, limit.allowance))
           scheme.limits)
      scheme.bounds
  in
  let observed = scope.observations in
  List.iter
    (fun (id, groups) ->
      if List.mem id scheme.inputs then observe_input observed id groups;
      (* A local output may still depend on a capture in the enclosing signature. *)
      if scope.level = 0 then Hashtbl.replace observed.visible id groups)
    uses;
  (uses, limits)

let named (p, groups) = (Requirements.name p, List.map Requirements.name groups)

let describe ~scope ~avoid ~show scheme =
  let uses, limits = name_arrows ~scope ~avoid ~show scheme in
  ( with_requirements (fun id -> List.assoc id uses) scheme.ty,
    List.map named limits )

let observed scope =
  let { flows; visible; bounds_at } = scope.observations in
  let internal = lazy (implied flows) in
  let groups id =
    match Hashtbl.find_opt visible id with
    | Some groups -> groups
    | None -> Lazy.force internal id
  in
  let bounds at =
    let add found (subject, allowed) =
      let parameters =
        match subject with `Named p -> [ p ] | `Row id -> groups id
      in
      List.fold_left
        (fun found -> function
          | Group _ -> found
          | Parameter _ as p ->
              let bound = named (p, allowed) in
              if List.mem p allowed || List.mem bound found then found
              else bound :: found)
        found parameters
    in
    List.fold_left add [] (Hashtbl.find_all bounds_at at)
  in
  (groups, bounds)

let conflict initializing
    { group; required_at = required_at, source; limited_at = limited_at, limit }
    =
  let needed =
    match group with
    | Group name -> Printf.sprintf "`%s`" name
    | Parameter (name, _) -> Printf.sprintf "whatever `%s` includes" name
  in
  match initializing with
  | Some ((name : string Frontend.Ast.located), hint)
    when name.location = limited_at ->
      Diagnostics.fail required_at ~hint:(hint group)
        (Printf.sprintf
           "this needs %s, but computing the top-level value `%s` must be pure"
           needed name.node)
  | _ ->
      let what = if source = `Call then "this call" else "this" in
      let message = Printf.sprintf "%s needs %s" what needed in
      (* A projected allowance can have only the use itself as its origin. *)
      if required_at = limited_at then
        Diagnostics.fail required_at
          (message ^ ", which the signature does not allow");
      let explanation =
        match limit with
        | `Result -> "this signature promises a pure call"
        | `Arrow -> "this function type promises a pure call"
        | `Uses -> "this `uses` list does not allow it"
        | `Fits -> "this `fits` bound does not allow it"
        | `Use | `Call -> "the function used here does not allow it"
      in
      let hint =
        if limit = `Result then
          Some
            (Printf.sprintf
               "to pass this requirement on to the caller, write `uses %s` \
                after the parameters"
               (Requirements.name group))
        else None
      in
      Diagnostics.fail required_at
        ~related:[ Diagnostics.related limited_at explanation ]
        ?hint message

let solve initializing ~keep conditions =
  match project ~keep conditions with
  | Error problem -> conflict initializing problem
  | Ok projection -> projection

(* Check one use against a client with a fresh allowance at each arrow.
   Allocate the client's rows first so their numbers depend only on the
   shape of the type, not on inference, aliases or written parameter names.
   Project away the instantiation just as we would for a forwarding function. *)
let client_bounds ~at ~covariant scheme =
  let scope = create ~variables:(Types.supply ()) ~covariant in
  let rec client ty =
    match resolve ty with
    | Function (params, _, result) ->
        let call = fresh scope in
        let params = List.map client params in
        Function (params, call, client result)
    | Named (name, args) -> Named (name, List.map client args)
    | ty -> ty
  in
  let expected = client scheme.ty in
  let keep = List.init !(scope.next) Fun.id in
  let actual, _ = instantiate scope at scheme in
  fits scope at ~actual ~expected;
  settle scope;
  List.map snd (solve None ~keep scope.conditions)

let is_parameter = function Parameter _ -> true | Group _ -> false

(* Check the promises before turning parameters into unknowns. A concrete
   group has to fit even when all the parameters are empty. For a parameter,
   check each promise it reaches, allowing also the groups stopped on the
   way. Do not use consequences of the body as hypotheses about the caller. *)
let check_promises ~parent ~owners ~captures ~given ~paths conditions =
  let concrete = function Requires (_, Parameter _, _) -> false | _ -> true in
  ignore (solve None ~keep:[] (List.filter concrete conditions));
  let promises =
    List.filter_map
      (function At_most (v, groups, at) -> Some (v, groups, at) | _ -> None)
      conditions
  in
  List.iter
    (function
      | Requires (source, (Parameter (name, owner) as group), required_at) ->
          let reaches = paths source in
          List.iter
            (fun (target, allowed, limited_at) ->
              match reaches target with
              | Some stopped
                when uncovered given group (stopped @ allowed) <> Some [] ->
                  conflict None { group; required_at; limited_at }
              | _ -> ())
            promises;
          (* A capture cannot grow at each use of this local function. It
           must already allow every group the local parameter could send. *)
          if introduced owners group then
            List.iter
              (fun target ->
                match reaches target with
                | None -> ()
                | Some stopped -> (
                    match
                      Requirements.capture given ~local:(introduced owners)
                        group ~except:stopped
                    with
                    | Some groups ->
                        let source = (new_row parent ~level:parent.level).id in
                        require parent required_at source groups;
                        flow parent ~except:stopped source target
                    | None ->
                        Diagnostics.fail (fst required_at)
                          ~hint:
                            (Printf.sprintf
                               "limit `%s` in the `where` clause of `%s`, for \
                                example with `%s fits ()` to allow no effects"
                               name owner name)
                          (Printf.sprintf
                             "`%s` can change on each call to `%s`, but a \
                              value from outside the function needs one fixed \
                              type"
                             name owner)))
              captures
      | _ -> ())
    conditions

type definition = {
  name : string Frontend.Ast.located;
  params : Frontend.Ast.param list;
  typ : Types.t;
}

(* An input may be nested inside a type. Only name a parameter if its own
   arrow is the one in question. Don't print a nested open arrow as pure. *)
let ambiguous_input fn input variables fixed =
  let rec direct (params : Frontend.Ast.param list) types =
    match (params, types) with
    | { name; annotation = None; _ } :: _, Function (args, Row row, result) :: _
      when row.id = input && name.node <> Frontend.Ast.unused ->
        Some (name, args, result)
    | _ :: rest, _ :: types -> direct rest types
    | _ -> None
  in
  let callback =
    match fn.typ with
    | Function (types, _, _) -> direct fn.params types
    | _ -> None
  in
  match callback with
  | None ->
      ambiguous_callback
        ~callback:(Printf.sprintf "a callback of `%s`" fn.name.node)
        fn.name.location variables
  | Some (name, args, result) ->
      let groups = List.sort_uniq compare fixed @ [ List.hd variables ] in
      let ty = Function (args, Uses (groups, None), result) in
      let example =
        if Types.fully_known ty then
          Some (Printf.sprintf "%s : %s" name.node (Types.printer [ ty ] ty))
        else None
      in
      ambiguous_callback
        ~callback:(Printf.sprintf "`%s`" name.node)
        ?example name.location variables

(* A use, unlike the definition, gets to choose the parameters. Give each
   one a node of its own, shared with the written parts of the type. Thus a
   path from a written [e] through an inferred call keeps even a partial
   contribution from [e], rather than treating it as a single label. *)
let contract scope ~parent ~owners ~captures ~inputs conditions =
  let parameters = ref [] in
  let id p =
    match List.assoc_opt p !parameters with
    | Some id -> id
    | None ->
        let id = (new_row scope ~level:scope.level).id in
        parameters := (p, id) :: !parameters;
        id
  in
  let given =
    Requirements.assume
      (List.map (fun limit -> (limit.parameter, limit.allowance)) scope.given)
  in
  let paths = Requirements.paths conditions in
  check_promises ~parent ~owners ~captures ~given ~paths conditions;
  let bound source groups at =
    match List.partition is_parameter groups with
    | [], _ -> Some (At_most (source, groups, at))
    | variables, except -> (
        (* A union of written variables is legal at a result. It can be
           checked there, but an inferred input flowing to it would have
           to split its requirements. One variable can sometimes cover
           the others by the written bounds. *)
        let covers p =
          List.for_all
            (fun q -> p = q || uncovered given q (p :: except) = Some [])
            variables
        in
        match List.find_opt covers variables with
        | Some p -> Some (Flow { source; except; target = id p })
        | None -> (
            let reaches (_, input) = Option.is_some (paths input source) in
            match List.find_opt reaches inputs with
            | None -> None
            | Some _ when not (List.exists (introduced owners) variables) ->
                (* In [let fun send(step) = k(step) in ...], [k] can accept
                   [uses e, h] from the enclosing signature. Both sets are
                   fixed for [send]. Capture their combined allowance, so
                   each use checks its own argument against it. Only the
                   enclosing declaration can have to split an unknown. *)
                let row = new_row parent ~level:parent.level in
                add parent (At_most (row.id, groups, at));
                Some (Flow { source; except = []; target = note scope row })
            | Some (fn, input) -> ambiguous_input fn input variables except))
  in
  let for_caller = function
    | Requires (target, (Parameter _ as p), _) ->
        Some (Flow { source = id p; except = []; target })
    | At_most (source, groups, at) -> bound source groups at
    | other -> Some other
  in
  let body = List.filter_map for_caller conditions in
  let limits =
    List.filter_map
      (fun { parameter; allowance; at } ->
        if introduced owners parameter then
          bound (id parameter) allowance (at, `Fits)
        else None)
      scope.given
  in
  (List.map (fun (p, id) -> (id, p)) !parameters, limits @ body)

(* A local function with no fixed requirements can still receive groups
   from a callback, a written parameter or a capture. Count even sources on
   masked paths. Projection omits the path from an input to itself. *)
let note_local scope projection name scheme =
  let record sources =
    scope.local_sources := (name, sources) :: !(scope.local_sources)
  in
  match scheme.ty with
  | Function (_, Uses ([], _), _) -> record []
  | Function (_, Row { id; _ }, _) ->
      let call = List.assoc id projection in
      if call.required = [] && not (List.mem id scheme.inputs) then
        let source (other, bounds) =
          if List.mem_assoc id bounds.passes_to then Some other else None
        in
        record (List.filter_map source projection)
  | _ -> ()

(* A capture can get its final upper bound as late as the close of its
   enclosing declaration. Captures share their row with the owner; each use
   of a generalized arrow gets a fresh row, so a pure use cannot specialize
   its definition. *)
let pure_locals scope =
  List.filter_map
    (fun (name, sources) ->
      if List.for_all (Hashtbl.mem scope.empty_rows) sources then Some name
      else None)
    !(scope.local_sources)

let finish ?initializing ~parent scope declarations =
  let names = List.map (fun def -> def.name) declarations in
  let owners =
    match initializing with
    | None ->
        List.map (fun (name : string Frontend.Ast.located) -> name.node) names
    | Some _ -> []
  in
  settle scope;
  let schemes = List.map (fun def -> boundary scope def.typ) declarations in
  let captures = List.map (fun row -> row.id) scope.captures in
  let inputs =
    List.concat
      (List.map2
         (fun def scheme ->
           let def = { def with typ = scheme.ty } in
           List.filter_map
             (fun id -> if List.mem id captures then None else Some (def, id))
             scheme.inputs)
         declarations schemes)
  in
  let conditions = List.rev scope.conditions in
  let observed = scope.observations in
  List.iter
    (function
      | Requires (id, group, _) ->
          observed.flows <- Requires (id, group, ()) :: observed.flows
      | Flow edge -> observed.flows <- Flow edge :: observed.flows
      | At_most _ -> ())
    conditions;
  let mentions_parameter = function
    | Requires (_, p, _) -> is_parameter p
    | At_most (_, groups, _) -> List.exists is_parameter groups
    | Flow _ -> false
  in
  let parameters, conditions =
    if List.exists mentions_parameter conditions then
      contract scope ~parent ~owners ~captures ~inputs conditions
    else ([], conditions)
  in
  (* [contract] can have captured an enclosing allowance as well. *)
  let captured = scope.captures in
  let shared = List.map (fun row -> row.id) captured in
  let visible scheme = scheme.inputs @ scheme.outputs @ shared in
  let keep =
    List.map fst parameters @ List.concat_map visible schemes
    |> List.sort_uniq Int.compare
  in
  let projection = solve initializing ~keep conditions in
  List.iter
    (fun (id, bounds) ->
      if bounds.allowed = Some [] then Hashtbl.replace scope.empty_rows id ())
    projection;
  (* A local function has to type-check even if no one calls it. In
     particular the restrictions it places on its captures still hold. *)
  if captures <> [] then begin
    (* The bounds must hold for every choice of a local parameter, in
       particular the empty set. Once we know a fresh group cannot be
       forced into a capture, that choice leaves exactly the restrictions
       on all other groups. Keep the original locations for diagnostics. *)
    let without_locals =
      List.filter (fun group -> not (introduced owners group))
    in
    let retain = function
      | Requires (_, group, _) when introduced owners group -> None
      | Requires _ as condition -> Some condition
      | At_most (id, groups, at) ->
          Some (At_most (id, without_locals groups, at))
      | Flow path ->
          Some (Flow { path with except = without_locals path.except })
    in
    parent.conditions <-
      List.filter_map retain scope.conditions @ parent.conditions
  end;
  List.iter (fun row -> ignore (note parent row)) captured;
  List.map2
    (fun (name : string Frontend.Ast.located) scheme ->
      if parent.level > 0 then note_local scope projection name scheme;
      let written = mentioned scheme.ty in
      let parameters =
        if visible scheme = [] then []
        else
          List.filter
            (fun (_, p) -> (not (introduced owners p)) || List.mem p written)
            parameters
      in
      let retained = List.map fst parameters @ visible scheme in
      let bounds =
        List.filter_map
          (fun (id, bounds) ->
            if not (List.mem id retained) then None
            else
              let passes_to =
                List.filter
                  (fun (other, _) -> List.mem other retained)
                  bounds.passes_to
              in
              Some (id, { bounds with passes_to }))
          projection
      in
      let limits =
        List.filter
          (fun limit -> introduced [ name.node ] limit.parameter)
          scope.given
      in
      let scheme =
        { scheme with owners; limits; parameters; captured; bounds }
      in
      (if parent.level > 0 && (scheme.inputs <> [] || limits <> []) then
         let _, bounds =
           name_arrows ~scope
             ~avoid:(fun _ -> false)
             ~show:(Types.printer [ scheme.ty ])
             scheme
         in
         List.iter
           (fun (p, allowed) ->
             Hashtbl.add observed.bounds_at name.location (`Named p, allowed))
           bounds);
      scheme)
    names schemes

let close ~parent scope declarations =
  if parent.level = 0 then finish ~parent scope declarations
  else
    (* In [let fun get() = f fun use() = get()() in use()], only the body
       of [use] tells us that [f] is a function. Do ordinary generalization
       at [get], but project its requirements only after all ordinary types
       and field reads in the enclosing declaration have settled. Do this
       once, even for an unused helper, and before any use of the result. *)
    let checked = lazy (finish ~parent scope declarations) in
    before_closing parent (fun () -> ignore (Lazy.force checked));
    List.mapi
      (fun i def ->
        let scheme = boundary scope def.typ in
        { scheme with local = Some (lazy (List.nth (Lazy.force checked) i)) })
      declarations

let initialize ~parent ~hint scope name ty =
  List.hd
    (finish ~initializing:(name, hint) ~parent scope
       [ { name; params = []; typ = ty } ])
  |> specialize scope.observations
