open Acceptance
open Selection
module Contract = Semantics.Contract

type claim = Builds | Keeps_api

type switch = {
  requester : Scope.id * version;
  request : requirement;
  working : version;
  failing : version;
}

type suggestion =
  | Narrow of requirement list
  | Transitive of switch list
  | Interior of Scope.id
  | Combination

type verdict =
  | Refuted of (sample * suggestion) list
  | Review of sample list
  | No_counterexample

let version target sample =
  let r = List.find (fun r -> r.package = target) sample.selection.releases in
  r.version

module Versions = Set.Make (struct
  type t = version

  let compare = compare
end)

(* Every direct edge occurs in every complete graph. Any interval keeping
   the non-refuted graphs (at least the baseline) must span all their pins.
   Only tighten a bound when it excludes an observed failure. *)
let span keep failures need =
  let pin = version need.target in
  let kept = Versions.of_list (List.map pin keep) in
  let low = Versions.min_elt kept and high = Versions.max_elt kept in
  let exclude bound failed =
    let v = pin failed in
    if v < low then { bound with since = low }
    else if v > high then { bound with before = min bound.before v }
    else bound
  in
  (List.fold_left exclude need failures, kept)

(* When every direct pin is identical, show which unchanged suppliers
   selected different releases. Don't invent a new direct dependency. *)
let switches sample other =
  let dependencies r =
    if not (List.mem r other.selection.releases) then []
    else
      List.filter_map
        (fun request ->
          let working = version request.target other in
          let failing = version request.target sample in
          if working = failing then None
          else
            Some
              { requester = (r.package, r.version); request; working; failing })
        r.requires
  in
  List.concat_map dependencies sample.selection.releases

let suggest spans keep sample =
  let chosen need = version need.target sample in
  let cut (need, _) = if accepts need (chosen need) then None else Some need in
  let same other =
    List.for_all
      (fun (need, _) -> chosen need = version need.target other)
      spans
  in
  let hole (need, versions) =
    if Versions.mem (chosen need) versions then None else Some need.target
  in
  match List.filter_map cut spans with
  | _ :: _ as alternatives -> Narrow alternatives
  | [] -> (
      match List.filter same keep with
      | _ :: _ as matches ->
          Transitive
            (List.concat_map (switches sample) matches |> List.sort_uniq compare)
      | [] -> (
          match List.find_map hole spans with
          | Some target -> Interior target
          | None -> Combination))

let assess claim survey =
  let refutes sample =
    match sample.checked with
    | Error _ -> true
    | Ok changes ->
        claim = Keeps_api
        && List.exists
             (fun (c : Contract.change) -> c.impact = Breaking)
             changes
  in
  let failures, keep = List.partition refutes survey.samples in
  match failures with
  | [] -> (
      let changed sample = claim = Keeps_api && sample.checked <> Ok [] in
      match List.filter changed keep with
      | [] -> No_counterexample
      | rows -> Review rows)
  | _ ->
      let spans =
        List.map (span keep failures) survey.baseline.release.requires
      in
      Refuted (List.map (fun row -> (row, suggest spans keep row)) failures)
