open Requirements

let union a b = List.sort_uniq compare (a @ b)
let minus a b = List.filter (fun g -> not (List.mem g b)) a

(* Keep the order of first appearance. When two clauses imply each other,
   discard only one: test the next against what is still there. *)
let prune redundant items =
  let rec loop kept = function
    | [] -> List.rev kept
    | item :: rest ->
        if redundant item (List.rev_append kept rest) then loop kept rest
        else loop (item :: kept) rest
  in
  loop [] items

(* A callback supplies a set of groups. An invariant occurrence also gives
   that set back, so the signature has to account for every possible choice
   of it, not just for what it contributes to other arrows. *)
type source = { id : variable; fixed : group list; variable : group option }

let allowance source = source.fixed @ Option.to_list source.variable

let describe ~fresh ~inputs ~outputs ~parameters ~limits projection =
  let bounds id = List.assoc id projection in
  let path from target = List.assoc_opt target (bounds from).passes_to in
  let stated = assume limits in
  let earlier = ref [] in
  let input id =
    let { required; allowed; passes_to } = bounds id in
    let exact = List.mem id outputs in
    (* A group can be offered directly at an ordinary input if it stops on
       every path that could observe it. This gives [fixed] the simple
       [() uses Time, e -> a] instead of a separate bound. *)
    let invisible group =
      (not exact)
      && List.for_all
           (fun (target, except) ->
             List.mem group except || List.mem group (bounds target).required)
           passes_to
    in
    let candidates =
      match allowed with
      | Some cap -> cap
      | None -> List.concat_map snd passes_to
    in
    let fixed = union required (List.filter invisible candidates) in
    let same other =
      (* Two ordinary callbacks with identical contributions can share an
         allowance: its least choice is their union. Never merge independent
         invariant positions, even if no other arrow observes them. *)
      let other_bounds = bounds other.id in
      (path id other.id = Some [] && path other.id id = Some [])
      || (not exact)
         && (not (List.mem other.id outputs))
         && fixed = other.fixed
         && allowed = other_bounds.allowed
         && passes_to = other_bounds.passes_to
    in
    let variable =
      if allowed = Some fixed then None
      else
        match List.find_opt same !earlier with
        | Some other -> other.variable
        | None -> (
            (* [fun run(f) uses e = f()] can give f the written allowance
               directly when there is no independent use of its needs. *)
            let offered =
              match passes_to with
              | [ (target, _) ] when not exact ->
                  List.assoc_opt target parameters
              | _ -> None
            in
            match offered with
            | Some p
              when Option.fold ~none:true
                     ~some:(fun cap -> uncovered stated p cap = Some [])
                     allowed ->
                Some p
            | _ -> Some (fresh ~rest:false))
    in
    let source = { id; fixed; variable } in
    earlier := source :: !earlier;
    source
  in
  let inferred = List.map input inputs in
  let named =
    List.map (fun (id, p) -> { id; fixed = []; variable = Some p }) parameters
  in
  let sources = inferred @ named in
  (* If [A, e] flows to [B, h] except for M, the lower bound A has already
     been propagated. What remains is exactly [e fits (M, B, h)]. This also
     covers paths in both directions and several bounds on one variable. *)
  let constraints source =
    match source.variable with
    | None -> []
    | Some p ->
        let cap =
          match (bounds source.id).allowed with
          | Some groups when not (List.mem_assoc source.id parameters) ->
              [ (p, groups) ]
          | _ -> []
        in
        cap
        @ List.filter_map
            (fun target ->
              match path source.id target.id with
              | Some except when target.variable <> Some p ->
                  Some
                    ( p,
                      union except target.fixed @ Option.to_list target.variable
                    )
              | _ -> None)
            sources
  in
  let redundant (p, groups) others =
    uncovered (assume (limits @ others)) p groups = Some []
  in
  let limits = limits @ prune redundant (List.concat_map constraints sources) in
  let given = assume limits in
  (* The least answer at a positive arrow is the mandatory groups plus
     the contributions from all inputs. An unconditional contribution can
     subsume others, e.g. the adapter in [preview] covers the job. *)
  let residuals = ref [] in
  let output id =
    let mandatory = (bounds id).required in
    let contribution source =
      match (source.variable, path source.id id) with
      | Some p, Some except ->
          let relevant g =
            Option.fold ~none:true ~some:(List.mem g) (bounds source.id).allowed
          in
          let mask =
            List.filter relevant (minus except (mandatory @ source.fixed))
          in
          Some (p, mask)
      | _ -> None
    in
    (* Two callbacks can have the same variable. It contributes once, and
       only the groups stopped on every route out of it are covered. *)
    let combine (p, mask) terms =
      match List.assoc_opt p terms with
      | None -> (p, mask) :: terms
      | Some other ->
          (p, List.filter (fun g -> List.mem g other) mask)
          :: List.remove_assoc p terms
    in
    let whole = List.filter_map (function p, [] -> Some p | _ -> None) in
    let covered (p, mask) others =
      uncovered given p (mandatory @ mask @ whole others) = Some []
    in
    let terms =
      List.fold_right combine (List.filter_map contribution sources) []
      |> prune covered
    in
    let direct = mandatory @ whole terms in
    let remaining = List.filter (fun (_, mask) -> mask <> []) terms in
    match remaining with
    | [] -> (id, direct)
    | _ ->
        (* Each source may stop different groups before the same output.
           One [rest] suffices; a different output can have different bounds. *)
        let rest =
          match List.assoc_opt remaining !residuals with
          | Some p -> p
          | None ->
              let p = fresh ~rest:true in
              residuals := (remaining, p) :: !residuals;
              p
        in
        (id, direct @ [ rest ])
  in
  let answers = List.map output (minus outputs inputs) in
  let mixed =
    List.concat_map
      (fun (terms, rest) ->
        List.map (fun (p, mask) -> (p, mask @ [ rest ])) terms)
      (List.rev !residuals)
  in
  ( List.map (fun source -> (source.id, allowance source)) inferred @ answers,
    limits @ mixed )
