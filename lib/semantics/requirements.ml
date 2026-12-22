type group = Group of string | Parameter of string * string

let name = function Group name | Parameter (name, _) -> name

let rename f = function
  | Group name -> Group (f name)
  | Parameter _ as parameter -> parameter

module Groups = Set.Make (struct
  type t = group

  let compare = Stdlib.compare
end)

type variable = int

type 'a condition =
  | Requires of variable * group * 'a
  | At_most of variable * group list * 'a
  | Flow of { source : variable; except : group list; target : variable }

type 'a conflict = { group : group; required_at : 'a; limited_at : 'a }

type bounds = {
  required : group list;
  allowed : group list option;
  passes_to : (variable * group list) list;
}

let edges conditions =
  let edges = Hashtbl.create 16 in
  List.iter
    (function
      | Flow { source; except; target } ->
          Hashtbl.add edges source (target, Groups.of_list except)
      | Requires _ | At_most _ -> ())
    (List.rev conditions);
  edges

(* Along one path either edge can stop a group; between two paths both
   must. After the first visit the set can only shrink, even on a cycle. *)
let stopped_on_way edges source =
  let stopped = Hashtbl.create 16 in
  let rec follow = function
    | [] -> ()
    | (v, except) :: rest -> (
        match Hashtbl.find_opt stopped v with
        | Some earlier when Groups.subset earlier except -> follow rest
        | earlier ->
            let except =
              match earlier with
              | None -> except
              | Some earlier -> Groups.inter earlier except
            in
            Hashtbl.replace stopped v except;
            let next =
              List.fold_left
                (fun next (target, more) ->
                  (target, Groups.union except more) :: next)
                rest (Hashtbl.find_all edges v)
            in
            follow next)
  in
  follow [ (source, Groups.empty) ];
  stopped

let paths conditions =
  let edges = edges conditions in
  fun source ->
    let stopped = stopped_on_way edges source in
    fun target -> Option.map Groups.elements (Hashtbl.find_opt stopped target)

let propagate edges limits conditions =
  (* Follow each required group once through each invocation, keeping its
     origin. Even a path that never reaches a visible variable can break a
     promise. *)
  let known = Hashtbl.create 16 in
  let required v =
    Option.value (Hashtbl.find_opt known v) ~default:Groups.empty
  in
  let rec propagate group required_at = function
    | [] -> None
    | v :: rest when Groups.mem group (required v) ->
        propagate group required_at rest
    | v :: rest -> (
        match
          List.find_opt
            (fun (limit, _) -> not (Groups.mem group limit))
            (Hashtbl.find_all limits v)
        with
        | Some (_, limited_at) -> Some { group; required_at; limited_at }
        | None ->
            Hashtbl.replace known v (Groups.add group (required v));
            let next =
              List.fold_left
                (fun next (target, except) ->
                  if Groups.mem group except then next else target :: next)
                rest (Hashtbl.find_all edges v)
            in
            propagate group required_at next)
  in
  let conflict = function
    | Requires (v, group, at) -> propagate group at [ v ]
    | At_most _ | Flow _ -> None
  in
  (required, List.find_map conflict conditions)

let implied conditions =
  let required, _ =
    propagate (edges conditions) (Hashtbl.create 0) conditions
  in
  fun id -> Groups.elements (required id)

let project ~keep conditions =
  let edges = edges conditions and limits = Hashtbl.create 16 in
  (* [find_all] gives the last entry first. Keep promises in source order. *)
  List.iter
    (function
      | At_most (v, groups, at) ->
          Hashtbl.add limits v (Groups.of_list groups, at)
      | Requires _ | Flow _ -> ())
    (List.rev conditions);
  let required, conflict = propagate edges limits conditions in
  (* Only a visible variable can receive new groups from a caller. *)
  let bounds source =
    let stopped = stopped_on_way edges source in
    (* A limit downstream still allows the groups stopped on the way. *)
    let allowed =
      Hashtbl.fold
        (fun v except allowed ->
          List.fold_left
            (fun allowed (limit, _) ->
              let here = Groups.union except limit in
              Some
                (match allowed with
                | None -> here
                | Some earlier -> Groups.inter earlier here))
            allowed
            (Hashtbl.find_all limits v))
        stopped None
    in
    (* Use the full masks to compute the cap. Only then can we drop groups
       the source can never need, which might otherwise make a public
       contract mention a private group. *)
    let mask except =
      match allowed with None -> except | Some cap -> Groups.inter except cap
    in
    let passes_to =
      List.filter_map
        (fun target ->
          if source = target then None
          else
            Option.map
              (fun except -> (target, Groups.elements (mask except)))
              (Hashtbl.find_opt stopped target))
        keep
    in
    ( source,
      {
        required = Groups.elements (required source);
        allowed = Option.map Groups.elements allowed;
        passes_to;
      } )
  in
  match conflict with
  | Some problem -> Error problem
  | None -> Ok (List.map bounds keep)

(* A written variable stands for a set. Close just the stated bounds, never
   what the body would like to assume about it. There are no required groups:
   choosing the empty set for every variable is always legal. *)
type assumptions =
  (group * (group list option * (group * group list) list)) list

let assume limits =
  let ids = ref [] in
  let id p =
    match List.assoc_opt p !ids with
    | Some id -> id
    | None ->
        let id = List.length !ids in
        ids := (p, id) :: !ids;
        id
  in
  let condition (p, allowance) =
    let source = id p in
    match
      List.partition
        (function Group _ -> true | Parameter _ -> false)
        allowance
    with
    | fixed, [] -> At_most (source, fixed, ())
    | except, [ target ] -> Flow { source; except; target = id target }
    | _ -> invalid_arg "Requirements.assume: more than one unknown allowance"
  in
  let conditions = List.map condition limits in
  let ids = !ids in
  match project ~keep:(List.map snd ids) conditions with
  | Ok closed ->
      let parameters = Array.of_list (List.rev_map fst ids) in
      List.map
        (fun (id, bounds) ->
          let paths =
            List.map
              (fun (target, mask) -> (parameters.(target), mask))
              bounds.passes_to
          in
          (parameters.(id), (bounds.allowed, paths)))
        closed
  | Error _ -> assert false

let bounds given p = Option.value ~default:(None, []) (List.assoc_opt p given)

(* A counterexample to [p fits (Time, h, ...)] needs a group that p can
   include, that is not Time and that p does not force into any of h, ... .
   For each reachable parameter only the groups stopped on the way remain
   candidates. If none is reachable and p is uncapped, a fresh group works. *)
let uncovered assumptions p allowance =
  let cap, paths = bounds assumptions p in
  let narrow candidates group =
    let only groups =
      match candidates with
      | None -> Some groups
      | Some before -> Some (List.filter (fun g -> List.mem g before) groups)
    in
    if group = p then Some []
    else
      match List.assoc_opt group paths with
      | Some except -> only except
      | None -> candidates
  in
  List.fold_left narrow cap allowance
  |> Option.map (List.filter (fun group -> not (List.mem group allowance)))

(* The local [p] can vary with each call but the captured row cannot. A
   bound like [p fits (Time, e)] with an enclosing [e] makes the largest
   choice [Time, e], not an arbitrary fresh group. Check this in both
   directions: the outer variable must cover what is left, and it must
   itself fit every upper bound on p. Do not choose arbitrarily between
   incomparable outer variables. *)
let capture given ~local p ~except =
  let cap, paths = bounds given p in
  let outer = List.filter (fun (q, _) -> not (local q)) paths in
  let uniform () = uncovered given p except in
  match outer with
  | [] -> uniform ()
  | _ -> (
      let fits q groups = uncovered given q (except @ groups) = Some [] in
      match uncovered given p (except @ List.map fst outer) with
      | None -> None
      | Some fixed when fits p fixed -> Some fixed
      | Some fixed -> (
          let covers (q, _) =
            fits p (q :: fixed)
            && Option.fold ~none:true ~some:(fits q) cap
            && List.for_all
                 (fun (target, stopped) -> fits q (target :: stopped))
                 outer
          in
          match List.find_opt covers outer with
          | Some (q, _) -> Some (q :: fixed)
          | None -> uniform ()))
