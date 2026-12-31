open Semantics
open Ordered

module Names = Map.Make (struct
  type t = name

  let compare = compare_name
end)

module Free = Set.Make (Int)

type point = { index : int; capacity : int }
type range = { slot : int; first : int; last : int }

type t = {
  width : int;
  homes : int Names.t;
  points : (int, point) Hashtbl.t;
  ranges : range list;
}

let width t = t.width
let home t n = Names.find_opt n t.homes
let point t c = Hashtbl.find t.points c.site
let ranges t = t.ranges

type local = {
  name : name;
  mutable needed : bool; (* A read ahead on this path, even without a wait. *)
  mutable since : int option; (* First wait in an open range. *)
  mutable spans : (int * int) list;
  mutable home : int option; (* Reusable slot, before physical numbering. *)
}

(* Walk backwards to find last reads. The resulting events are in forward
   order. A local can leave on one arm and re-enter at the start of the
   other; that doesn't mean moving a value at runtime. *)
type event = Enter of local | Leave of local | Wait of int * Liveness.Values.t
type path = { weight : int; walk : unit -> unit }

let step walk = { weight = 1; walk }

(* Compose in source order, walk in reverse. *)
let ( ++ ) a b =
  {
    weight = a.weight + b.weight;
    walk =
      (fun () ->
        b.walk ();
        a.walk ());
  }

let lifetimes live fn =
  let names = ref Names.empty and events = ref [] in
  (* Log only names that became needed since entering the current arm.
     A definition can end that need before we reach the fork. *)
  let added = ref [] in
  let emit e = events := e :: !events in
  let need x =
    if not x.needed then begin
      x.needed <- true;
      added := x :: !added;
      emit (Leave x)
    end
  in
  let enter x =
    assert x.needed;
    x.needed <- false;
    emit (Enter x)
  in
  let read name =
    let x =
      match Names.find_opt name !names with
      | Some x -> x
      | None ->
          let x =
            { name; needed = false; since = None; spans = []; home = None }
          in
          names := Names.add name x !names;
          x
    in
    need x
  in
  let define n = Option.iter enter (Names.find_opt n !names) in
  let operand = function Read n -> read n | _ -> () in
  let atom a = operand a.node in
  let captures nested =
    Liveness.Values.iter
      (function
        | Local n -> read n | Evidence _ -> failwith "unsupported evidence")
      (Liveness.captures live nested)
  in
  let operation = function
    | Atom x -> operand x
    | Binary (_, a, b, (Direct | Preserve (Representation Integers))) ->
        atom a;
        atom b
    | Lambda nested -> captures nested
    | Call c -> (
        (match Liveness.at_call live c with
        | Immediate | Forward -> ()
        | Resume inputs -> emit (Wait (c.site, inputs)));
        List.iter atom c.arguments;
        match c.target with
        | Computed a -> atom a
        | Named { binding; evidence = []; _ } -> read (Source binding)
        | Construct _ -> ()
        | Named _ -> failwith "unsupported evidence")
    | _ -> failwith "unsupported operation"
  in
  (* Number the larger arm first to limit fragmentation, not to decide
     interference. Both arms start the backwards walk with the same suffix.
     Undo only the extra inputs of the smaller arm, then include them at the
     fork. Each time a read contributes to such a list the weight doubles. *)
  let choice yes no =
    let large, small =
      if yes.weight >= no.weight then (yes, no) else (no, yes)
    in
    let walk () =
      let suffix = !added in
      added := [];
      small.walk ();
      let inputs = List.filter (fun x -> x.needed) !added in
      List.iter enter inputs;
      added := suffix;
      large.walk ();
      List.iter need inputs
    in
    { weight = large.weight + small.weight; walk }
  in
  let back_edge = ref false in
  let rec body = function
    | Bind (n, op, rest) ->
        step (fun () ->
            define n;
            operation op.node)
        ++ body rest
    | Block (n, block, rest) ->
        body block.node ++ step (fun () -> define n) ++ body rest
    | Define (b, nested, rest) ->
        step (fun () ->
            define (Source b);
            captures nested)
        ++ body rest
    | If (test, yes, no) ->
        step (fun () -> atom test) ++ choice (body yes) (body no)
    | On_success { value; payload = Name b; next; _ } ->
        step (fun () ->
            define (Source b);
            atom value)
        ++ body next
    | Finish op -> step (fun () -> operation op.node)
    | Recur { callee = { binding; evidence = []; _ }; arguments; _ } ->
        (* Don't expand a potentially large, shared capture set at every
           exit. This experiment covers a single back edge per loop. *)
        if !back_edge then failwith "unsupported multiple back edges";
        back_edge := true;
        step (fun () ->
            captures fn;
            (* A local function doesn't capture itself, but the next turn
               can still read it. Only a live input gets a home. *)
            if binding.scope = Lexical then read (Source binding);
            List.iter atom arguments)
    | _ -> failwith "unsupported control flow"
  in
  if fn.entry.suspension = May_suspend then begin
    (body fn.result.node).walk ();
    (* Parameters, captures and the local function itself. *)
    List.iter (fun x -> if x.needed then enter x) !added
  end;
  (!names, !events)

(* Only query the logical inputs where membership could change. Even taking
   differences of successive full sets can be quadratic on a growing sum. *)
let describe names events =
  let changes = ref [] and count = ref 0 in
  let close x =
    match x.since with
    | None -> ()
    | Some first ->
        x.spans <- (first, !count) :: x.spans;
        x.since <- None
  in
  let check inputs x =
    match (Liveness.Values.mem (Local x.name) inputs, x.since) with
    | true, None -> x.since <- Some (!count + 1)
    | false, Some _ -> close x
    | _ -> ()
  in
  List.iter
    (function
      | Enter x | Leave x -> changes := x :: !changes
      | Wait (_, inputs) ->
          List.iter (check inputs) !changes;
          changes := [];
          incr count)
    events;
  Names.iter (fun _ x -> close x) names;
  !count

(* Allocate on the forward path. At a definition all competing names already
   have homes. At re-entry the previous arm has released its own locals. *)
let allocate events =
  let width = ref 0 and free = ref Free.empty in
  let take x =
    let slot =
      match (x.home, Free.min_elt_opt !free) with
      | Some i, _ ->
          assert (Free.mem i !free);
          i
      | None, Some i -> i
      | None, None ->
          let i = !width in
          incr width;
          i
    in
    x.home <- Some slot;
    free := Free.remove slot !free
  in
  List.iter
    (function
      | Enter x when x.spans <> [] -> take x
      | Leave { home = Some i; _ } -> free := Free.add i !free
      | _ -> ())
    events;
  !width

(* Number the homes independently, in order of last use. Even a survivor
   defined at peak width then lands in the low prefix needed by the suffix. *)
let plan live fn =
  let names, events = lifetimes live fn in
  let pc = ref (describe names events) in
  let width = allocate events in
  let slots = Array.make width (-1) and capacity = ref 0 in
  let points = Hashtbl.create !pc in
  List.iter
    (function
      | Leave { home = Some i; _ } when slots.(i) < 0 ->
          slots.(i) <- !capacity;
          incr capacity
      | Wait (site, _) ->
          (* A later turn may need the full width again. *)
          let capacity = if fn.loop then width else !capacity in
          Hashtbl.add points site { index = !pc; capacity };
          decr pc
      | _ -> ())
    (List.rev events);
  let ranges = ref [] in
  let home _ x =
    Option.map
      (fun i ->
        let slot = slots.(i) in
        List.iter
          (fun (first, last) -> ranges := { slot; first; last } :: !ranges)
          x.spans;
        slot)
      x.home
  in
  let homes = Names.filter_map home names in
  let ranges = List.sort (fun a b -> Int.compare a.first b.first) !ranges in
  { width; homes; points; ranges }
