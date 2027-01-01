open Common
open Frontend
open Semantics
open Types

type box = Public | Opaque | By_fields

let box =
  match Sys.argv with
  | [| _; "public" |] -> Public
  | [| _; "opaque" |] -> Opaque
  | [| _; "fields" |] -> By_fields
  | _ -> failwith "usage: matrix (public|opaque|fields)"

(* Profiles are sets of available operations, not lists of written constraints.
   Include a concrete witness for every legal profile. *)
let clients = [ ([], "fn () -> 0"); ([ Eq ], "On"); ([ Eq; Comparable ], "1") ]
let profiles = List.map fst clients
let subset wanted given = List.for_all (fun op -> List.mem op given) wanted
let spell = function [ Eq; Comparable ] -> [ Comparable ] | ops -> ops

let where ops =
  let clause op = "a : " ^ constraint_name op in
  match spell ops with
  | [] -> ""
  | ops -> " where " ^ String.concat ", " (List.map clause ops)

(* Read a provider table forwards, including the distinction between no
   provider and one that asks for nothing. *)
let wrap equality order given =
  let offered = Option.fold ~none:false ~some:(fun p -> subset p given) in
  List.filter
    (function
      | Eq -> offered equality
      | Comparable -> offered order
      | Numeric | Exact | Fractional | Custom _ -> assert false)
    [ Eq; Comparable ]

(* End can hold an element, a box, a box of boxes, ... . Follow all those
   profiles until one repeats. This oracle never infers prerequisites. *)
let trail next given =
  let rec all seen p =
    List.mem p seen || (List.mem Eq p && all (p :: seen) (next p))
  in
  if all [] given then [ Eq ] else []

let wrapper equality order =
  let provider op name answer = function
    | None -> ""
    | Some needs ->
        Printf.sprintf "implement %s for Box<a>%s = %s\nfun %s(_, _) = %s\n" op
          (where needs) name name answer
  in
  let exposed, fields, args, extra =
    let trail = "type Trail<a> = End(a) | Next(Trail<Box<a>>)\n" in
    match box with
    | Public when Option.is_some equality -> ("Box(..)", "a", "x", "")
    | Public -> ("Box(..)", "a, () -> Int", "x, fn () -> 0", "")
    | Opaque ->
        ( "Box, Trail(..)",
          "() -> a",
          "fn () -> x",
          trail ^ provider "Eq" "same?" "True" equality )
    | By_fields ->
        let request =
          match equality with
          | None -> ""
          | Some ops -> "implement Eq for Box<a>" ^ where ops ^ "\n"
        in
        ("Box, Trail(..)", "a", "x", trail ^ request)
  in
  Printf.sprintf
    "module Wrap exposing (%s, box)\n\
     import Order\n\
     type Box<a> = Box(%s)\n\
     fun box(x) = Box(%s)\n\
     %s%s"
    exposed fields args extra
    (provider "Comparable" "tie" "Order.Equal" order)

let probes =
  [
    ([], "True");
    ([ Eq ], "y == y");
    ([ Comparable ], "y < y");
    ([ Comparable ], "Order.compare(y, y) == Order.Equal");
    ([ Eq; Comparable ], "y == y and y < y");
    ([ Comparable; Eq ], "y < y and y == y");
  ]

let library =
  List.map
    (fun name -> (name, List.assoc name Standard_library.modules))
    [ "Option"; "Order" ]

let check ~expect ~at wrap probe main =
  let source =
    "import Probe\nimport Order\ntype Light = On | Off\nmain = " ^ main
  in
  let files = [ ("Wrap.nite", wrap); ("Probe.nite", probe) ] in
  let read path = Ok (List.assoc (Filename.basename path) files) in
  let list _ = List.map fst files in
  let fail msg = failwith (String.concat "\n" [ wrap; probe; source; msg ]) in
  let report (d : Diagnostics.t) =
    Location.to_string d.location ^ ": " ^ d.message
  in
  let loaded =
    match
      Loader.load ~library ~files:{ read; list } ~path:"main.nite" ~source
    with
    | Error d -> fail (report d)
    | Ok files -> files
  in
  match Type_checker.check_program ~library loaded with
  | Error d when (not expect) && Filename.basename d.location.filename = at ->
      None
  | Error d -> fail (report d)
  | Ok _ when not expect -> fail "unexpected success"
  | Ok program ->
      let entry = List.hd (List.rev program.modules) in
      let file =
        List.find
          (fun (m : Type_checker.checked) -> m.name = Some "Probe")
          program.modules
      in
      let ask =
        Core.binding file.core (Ast.decl_name (List.hd file.functions))
      in
      (match Ast.call_inputs (Ast.decl_body (List.hd entry.values)) with
      | None -> ()
      | Some (callee, _) ->
          let use = Core.reference entry.core callee in
          if
            use.binding.id <> ask.id
            || List.length use.evidence <> List.length ask.parameters
          then fail "different call and definition");
      Some (file, ask)

let tables = ref 0
and valid = ref 0
and signatures = ref 0
and calls = ref 0

let test wrap value available (wanted, body) =
  let admits p = subset wanted (available p) in
  let allowed = List.filter admits profiles in
  let probe signature =
    "module Probe exposing (ask)\nimport Wrap as W\nimport Order\n" ^ signature
    ^ " = let y = " ^ value ^ " in " ^ body
  in
  let inferred = probe "fun ask(x)" in
  let definition expect source =
    check ~expect ~at:"Probe.nite" wrap source "0"
  in
  List.iter
    (fun p ->
      let written = probe ("fun ask(x : a) : Bool" ^ where p) in
      ignore (definition (admits p) written))
    profiles;
  match definition (allowed <> []) inferred with
  | None -> ()
  | Some (file, binding) ->
      incr signatures;
      let least =
        List.filter
          (fun op -> List.for_all (List.mem op) allowed)
          [ Eq; Comparable ]
      in
      let needs =
        List.assoc_opt "ask" file.constraints
        |> Option.value ~default:[] |> List.map snd
      in
      let signature =
        (List.hd (Option.get (Type_checker.reference file))).declaration
      in
      if
        List.sort compare needs <> spell least
        || List.length binding.parameters <> List.length least
      then
        failwith
          (String.concat "\n"
             [ wrap; inferred; "unexpected requirements: " ^ signature ]);
      List.iter
        (fun (p, arg) ->
          let call = "Probe.ask(" ^ arg ^ ")" in
          List.iter
            (fun program ->
              incr calls;
              ignore
                (check ~expect:(admits p) ~at:"main.nite" wrap program call))
            [ inferred; probe signature ])
        clients

let table equality order =
  incr tables;
  let next = wrap equality order in
  let legal p =
    let result = next p in
    List.mem result profiles
    && (box <> By_fields || (not (List.mem Eq result)) || List.mem Eq p)
  in
  let preserves = List.for_all legal profiles in
  let source = wrapper equality order in
  let trivial = "module Probe exposing (ask)\nimport Wrap\nfun ask(x) = x" in
  ignore (check ~expect:preserves ~at:"Wrap.nite" source trivial "0");
  if preserves then begin
    incr valid;
    List.iter (test source "x" Fun.id) probes;
    List.iter (test source "W.box(x)" next) probes;
    List.iter (test source "W.box(W.box(x))" (fun p -> next (next p))) probes;
    if box <> Public then begin
      let compare = ([ Eq ], "y == y") in
      test source "W.End(x)" (trail next) compare;
      test source "W.End(W.box(x))" (fun p -> trail next (next p)) compare
    end
  end

let () =
  let choices = None :: List.map Option.some profiles in
  let equalities = if box = Public then [ None; Some [ Eq ] ] else choices in
  List.iter (fun eq -> List.iter (table eq) choices) equalities;
  Printf.printf
    "%d/%d legal tables, %d signatures, %d inferred and written calls\n" !valid
    !tables !signatures !calls
