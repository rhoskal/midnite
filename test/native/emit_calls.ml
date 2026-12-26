open Semantics
open Ordered

let id = function
  | Source { scope = Lexical; id; _ } -> Printf.sprintf "v%d" id.index
  | Temporary t -> Printf.sprintf "t%d" t.index
  | Source _ -> failwith "unsupported global"

let locals set =
  let local = function
    | Liveness.Local n -> n
    | Evidence _ -> failwith "unsupported evidence"
  in
  List.map local (Liveness.Values.elements set)

(* A resume can enter either arm. The slots are shared between entry and
   resumption, but only the locals available on this path are initialised. *)
type output = {
  label : string;
  handlers : bool;
  self : name option;
  mutable uses_self : bool;
  slots : Slots.t;
  declarations : Buffer.t;
  cases : Buffer.t;
  body : Buffer.t;
  mutable outgoing : int;
}

let name out n =
  (* A direct loop transfer alone doesn't need the function as a value. *)
  (match out.self with
  | Some self when compare_name n self = 0 -> out.uses_self <- true
  | _ -> ());
  match Slots.home out.slots n with
  | Some i -> Printf.sprintf "slots[%d]" i
  | None -> id n

let integer n =
  if n = Int64.min_int then "INT64_MIN" else Printf.sprintf "INT64_C(%Ld)" n

let operand out = function
  | Read n -> name out n
  | Literal (Int n) -> Printf.sprintf "number(%s)" (integer n)
  | Literal (String s)
    when String.for_all (function ' ' .. '~' -> true | _ -> false) s ->
      (* C11 replaces trigraphs before interpreting string escapes. *)
      let parts = String.split_on_char '?' (String.escaped s) in
      Printf.sprintf "text(\"%s\")" (String.concat "\\?" parts)
  | _ -> failwith "unsupported operand"

let atom out a = operand out a.node

let number_parts out a =
  match a.node with
  | Literal (Int n) -> "NUMBER, " ^ integer n
  | Read n ->
      let v = name out n in
      Printf.sprintf "%s.kind, %s.number" v v
  | _ -> failwith "expected Int"

let line out fmt = Printf.bprintf out.body ("  " ^^ fmt ^^ "\n")

let declare out n =
  if Slots.home out.slots n = None then
    Printf.bprintf out.declarations "  Value %s;\n" (id n)

(* Callees borrow their arguments until they return. A single value with
   a home is already an array of one. Closures copy their inputs. *)
let pack out = function
  | [] -> "NULL"
  | [ Read n ] when Option.is_some (Slots.home out.slots n) -> "&" ^ name out n
  | values ->
      out.outgoing <- max out.outgoing (List.length values);
      List.iteri
        (fun i v -> line out "outgoing[%d] = %s;" i (operand out v))
        values;
      "outgoing"

let call out call =
  let atom = atom out in
  let apply target =
    let fn = name out target in
    let args = pack out (List.map (fun a -> a.node) call.arguments) in
    if call.invocation.handlers then
      let handlers = if out.handlers then "handlers" else "NULL" in
      Printf.sprintf "invoke(run, &%s, %s, %s)" fn args handlers
    else Printf.sprintf "direct(run, &%s, %s)" fn args
  in
  match (call.target, call.arguments) with
  | Computed { node = Read n; _ }, _ -> apply n
  | Named { binding; evidence = []; _ }, _ -> apply (Source binding)
  | ( Construct
        { owner = Some { package = None; name = "Pair" }; name = "Pair"; _ },
      [ a; b ] ) ->
      Printf.sprintf "pair(run, %s, %s)" (atom a) (atom b)
  | ( Construct
        { owner = Some { package = None; name = "Result" }; name = "Ok"; _ },
      [ payload ] ) ->
      Printf.sprintf "make_result(run, OK, %s)" (atom payload)
  | _ -> failwith "unsupported callee"

(* Immediate answers fall through. Delayed answers jump to the same assignment.
   All sites share the code that hands a wait to the driver. *)
let resume out n call expr =
  let { Slots.index = pc; capacity } = Slots.point out.slots call in
  (* Load the reply after dispatch. Loading it before the switch made
     Clang spill a copy for hundreds of destinations on every resume. *)
  Printf.bprintf out.cases "      case %d: answer = args[0]; goto resume%d;\n"
    pc pc;
  line out "answer = %s;" expr;
  line out
    "if (answer.kind == WAIT) { site = %d; capacity = %d; goto waiting; }" pc
    capacity;
  line out "resume%d: %s = answer;" pc (name out n)

(* Ranges are ordered by start, but a late first wait could still scan a
   large skipped arm. Use a Fenwick tree of end points: one extra word per
   range. At one-based index i the group starts at i and has length equal
   to its lowest set bit (e.g. 4 covers 4..7). Clearing that bit gives the
   enclosing group, or zero for the top-level groups. *)
let group_ends ranges =
  let ends =
    Array.of_list (0 :: List.map (fun (r : Slots.range) -> r.last) ranges)
  in
  for i = Array.length ends - 1 downto 1 do
    let parent = i land (i - 1) in
    ends.(parent) <- max ends.(parent) ends.(i)
  done;
  ends

let layout channel out =
  let print fmt = Printf.fprintf channel fmt in
  let ranges =
    match Slots.ranges out.slots with
    | [] -> "0, NULL"
    | ranges ->
        let ends = group_ends ranges in
        print "  static const Range ranges[] = {\n";
        List.iteri
          (fun i (r : Slots.range) ->
            print "    {%d, %d, %d, %d},\n" r.slot r.first r.last ends.(i + 1))
          ranges;
        print "  };\n";
        "LENGTH(ranges), ranges"
  in
  print "  static const Layout layout = {run_%s, %d, %s};\n" out.label
    (Slots.width out.slots) ranges

let function_value handlers label env =
  let make = if handlers then "general" else "plain" in
  Printf.sprintf "%s(%s, %s)" make label env

let write channel out =
  let print fmt = Printf.fprintf channel fmt in
  let signature =
    "Run *run, const Value *env, const Value *args"
    ^ if out.handlers then ", void *handlers" else ""
  in
  let resumable = Buffer.length out.cases > 0 in
  let self = if out.uses_self then out.self else None in
  Option.iter
    (fun n ->
      if resumable then print "static Value %s(%s);\n" out.label signature;
      declare out n)
    self;
  if resumable then
    print "static Value run_%s(%s, Frame *frame, Value *slots) {\n" out.label
      signature
  else print "static Value %s(%s) {\n" out.label signature;
  Buffer.output_buffer channel out.declarations;
  if out.outgoing > 0 then print "  Value outgoing[%d];\n" out.outgoing;
  if resumable then begin
    layout channel out;
    print "  Value answer;\n  unsigned site, capacity;\n";
    print "  if (frame) {\n    switch (frame->site) {\n";
    Buffer.output_buffer channel out.cases;
    print "      default: abort();\n    }\n  }\n"
  end;
  (* Rebuild the local function from its code and existing environment on
     entry only. A resume has no env; any live self is already in a slot. *)
  Option.iter
    (fun n ->
      print "  %s = %s;\n" (name out n)
        (function_value out.handlers out.label "env"))
    self;
  Buffer.output_buffer channel out.body;
  if resumable then begin
    print "waiting:\n";
    print
      "  return suspend(run, answer, frame, &layout, handlers, site, capacity, \
       slots);\n"
  end;
  print "}\n\n";
  if resumable then begin
    print "static Value %s(%s) {\n" out.label signature;
    let width = Slots.width out.slots in
    if width > 0 then print "  Value slots[%d];\n" width;
    print "  return run_%s(run, env, args, handlers, NULL, %s);\n" out.label
      (if width = 0 then "NULL" else "slots");
    print "}\n\n"
  end

type destination = Return | Give of name

let deliver out destination expr =
  match destination with
  | Return -> line out "return %s;" expr
  | Give n -> line out "%s = %s;" (name out n) expr

let emit channel definition =
  let safe = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let root, top =
    match definition with
    | Function ({ name; parameters = []; _ }, fn) when String.for_all safe name
      ->
        (name, fn)
    | _ -> failwith "expected a C-safe fixture name and no implicit arguments"
  in
  let live = Liveness.analyze definition in
  let rec code ?self label captures fn =
    let out =
      {
        label;
        handlers = fn.entry.handlers;
        self;
        uses_self = false;
        slots = Slots.plan live fn;
        declarations = Buffer.create 128;
        cases = Buffer.create 256;
        body = Buffer.create 512;
        outgoing = 0;
      }
    in
    let name = name out and atom = atom out in
    let closure ?self fn =
      let label = Printf.sprintf "fn_%s_%d" root fn.index in
      let captures = locals (Liveness.captures live fn) in
      code ?self label captures fn;
      let env =
        match captures with
        | [] -> "NULL"
        | _ ->
            Printf.sprintf "store(run, %d, %s)" (List.length captures)
              (pack out (List.map (fun n -> Read n) captures))
      in
      function_value fn.entry.handlers label env
    in
    let step destination op =
      let finish = deliver out destination in
      match op with
      | Atom x -> finish (operand out x)
      | Lambda fn -> finish (closure fn)
      | Binary (((Add | Sub) as op), a, b, None) when a.typ = Int ->
          finish
            (Printf.sprintf "number(checked(%s, %s, %s))"
               (if op = Add then "ADD" else "SUB")
               (number_parts out a) (number_parts out b))
      | Binary (Eq, a, b, None) when a.typ = Int ->
          finish (Printf.sprintf "equal_numbers(%s, %s)" (atom a) (atom b))
      | Call c -> (
          let expr = call out c in
          match (Liveness.at_call live c, destination) with
          | Immediate, _ -> finish (Printf.sprintf "ready(%s)" expr)
          | Forward, Return -> finish expr
          | Resume _, Give n -> resume out n c expr
          | _ -> failwith "call and destination disagree")
      | _ -> failwith "unsupported operation"
    in
    let branches = ref 0 in
    let rec block destination path =
      (* Lay out both arms at the same depth, whichever one nests. Earlier
         exits jump to the suffix that the last exit falls into. *)
      let needs_label = ref false in
      let early_exit ~skip_if emit =
        incr branches;
        let label = !branches in
        line out "if (%s) goto skip%d;" skip_if label;
        emit ();
        (match destination with
        | Return -> ()
        | Give n ->
            needs_label := true;
            line out "goto done_%s;" (id n));
        line out "skip%d: ;" label
      in
      let rec body = function
        | Define (b, fn, rest) ->
            declare out (Source b);
            deliver out (Give (Source b)) (closure ~self:(Source b) fn);
            body rest
        | Bind (n, op, rest) ->
            declare out n;
            step (Give n) op.node;
            body rest
        | Block (n, inner, rest) ->
            declare out n;
            block (Give n) inner.node;
            body rest
        | If (test, yes, no) ->
            early_exit
              ~skip_if:(Printf.sprintf "!truth(%s)" (atom test))
              (fun () -> body yes);
            body no
        | On_success
            {
              value;
              success =
                {
                  owner = Some { package = None; name = "Result" };
                  name = "Ok";
                  _;
                };
              payload = Name b;
              next = rest;
            } ->
            let result = atom value in
            (* The success type changes, but this representation of Err does not. *)
            early_exit ~skip_if:(Printf.sprintf "is_ok(%s)" result) (fun () ->
                deliver out destination result);
            declare out (Source b);
            line out "%s = %s.fields[0];" (name (Source b)) result;
            body rest
        | Finish op -> step destination op.node
        | Recur { callee = { evidence = []; _ }; arguments; _ } ->
            (* Read every old argument before rebinding any parameter.
               Unlike [outgoing], these values don't escape to a callee. *)
            List.iteri
              (fun i a -> line out "next[%d] = %s;" i (atom a))
              arguments;
            List.iteri
              (fun i ->
                Option.iter (fun b ->
                    line out "%s = next[%d];" (name (Source b)) i))
              fn.params;
            line out "goto turn;"
        | _ -> failwith "unsupported control flow"
      in
      body path;
      match destination with
      | Give n when !needs_label -> line out "done_%s: ;" (id n)
      | _ -> ()
    in
    let input source i n =
      declare out n;
      line out "%s = %s[%d];" (name n) source i
    in
    List.iteri (input "env") captures;
    List.iteri
      (fun i -> Option.iter (fun b -> input "args" i (Source b)))
      fn.params;
    if fn.loop then begin
      if fn.params <> [] then
        Printf.bprintf out.declarations "  Value next[%d];\n"
          (List.length fn.params);
      line out "turn: ;"
    end;
    block Return fn.result.node;
    write channel out
  in
  code ("entry_" ^ root) [] top
