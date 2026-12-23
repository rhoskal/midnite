open Semantics
open Ordered

let name = function
  | Source { scope = Lexical; id; _ } -> Printf.sprintf "v%d" id.index
  | Temporary t -> Printf.sprintf "t%d" t.index
  | Source _ -> failwith "unsupported global"

let locals set =
  let local = function
    | Liveness.Local n -> n
    | Evidence _ -> failwith "unsupported evidence"
  in
  List.map local (Liveness.Values.elements set)

let operand = function
  | Read n -> name n
  | Literal (Int n) when n = Int64.min_int -> "number(INT64_MIN)"
  | Literal (Int n) -> Printf.sprintf "number(INT64_C(%Ld))" n
  | Literal (String s)
    when String.for_all (function ' ' .. '~' -> true | _ -> false) s ->
      (* C11 replaces trigraphs before interpreting string escapes. *)
      let parts = String.split_on_char '?' (String.escaped s) in
      Printf.sprintf "text(\"%s\")" (String.concat "\\?" parts)
  | _ -> failwith "unsupported operand"

let atom a = operand a.node

(* A resume can enter either arm of a branch. Declare locals once, but
   initialize only the ones available at the chosen entry. *)
type output = {
  label : string;
  handlers : bool;
  declarations : Buffer.t;
  cases : Buffer.t;
  body : Buffer.t;
  mutable width : int;
}

let line out fmt = Printf.bprintf out.body ("  " ^^ fmt ^^ "\n")
let declare out n = Printf.bprintf out.declarations "  Value %s;\n" (name n)

(* A callee only borrows the array until it returns. Closures and suspended
   callers copy their inputs. Reuse one outgoing area for all three. *)
let pack ?(indent = "") out show = function
  | [] -> "NULL"
  | values ->
      out.width <- max out.width (List.length values);
      List.iteri
        (fun i v -> line out "%soutgoing[%d] = %s;" indent i (show v))
        values;
      "outgoing"

let call out call =
  let apply fn =
    let args = pack out atom call.arguments in
    if call.invocation.handlers then
      let handlers = if out.handlers then "handlers" else "NULL" in
      Printf.sprintf "invoke(run, %s, %s, %s)" fn args handlers
    else Printf.sprintf "direct(run, %s, %s)" fn args
  in
  match (call.target, call.arguments) with
  | Computed a, _ -> apply (atom a)
  | Named { binding; evidence = []; _ }, _ -> apply (name (Source binding))
  | Construct { owner = Some "Pair"; name = "Pair"; _ }, [ a; b ] ->
      Printf.sprintf "pair(run, %s, %s)" (atom a) (atom b)
  | Construct { owner = Some "Result"; name = "Ok"; _ }, [ payload ] ->
      Printf.sprintf "make_result(run, OK, %s)" (atom payload)
  | _ -> failwith "unsupported callee"

(* An immediate answer falls through. Only a wait packs the live inputs.
   The matching case restores them and puts the answer in the same local. *)
let resume out n site inputs =
  let saved = locals inputs in
  let case fmt = Printf.bprintf out.cases ("    " ^^ fmt ^^ "\n") in
  case "case %d:" site;
  List.iteri (fun i v -> case "  %s = env[%d];" (name v) i) saved;
  case "  %s = args[0];" (name n);
  case "  goto resume%d;" site;
  line out "if (%s.kind == WAIT) {" (name n);
  let inputs = pack ~indent:"  " out name saved in
  line out "  return suspend(run, %s, run_%s, %d, handlers, %d, %s);" (name n)
    out.label site (List.length saved) inputs;
  line out "}";
  line out "resume%d: ;" site

let write out =
  let signature =
    "Run *run, const Value *env, const Value *args"
    ^ if out.handlers then ", void *handlers" else ""
  in
  let resumable = Buffer.length out.cases > 0 in
  if resumable then
    Printf.printf "static Value run_%s(%s, unsigned site) {\n" out.label
      signature
  else Printf.printf "static Value %s(%s) {\n" out.label signature;
  Buffer.output_buffer stdout out.declarations;
  if out.width > 0 then Printf.printf "  Value outgoing[%d];\n" out.width;
  if resumable then begin
    print_endline "  switch (site) {";
    print_endline "    case 0: break;";
    Buffer.output_buffer stdout out.cases;
    print_endline "    default: abort();";
    print_endline "  }"
  end;
  Buffer.output_buffer stdout out.body;
  print_endline "}\n";
  if resumable then begin
    Printf.printf "static Value %s(%s) {\n" out.label signature;
    Printf.printf "  return run_%s(run, env, args, handlers, 0);\n" out.label;
    print_endline "}\n"
  end

type destination = Return | Give of name

let deliver out destination expr =
  match destination with
  | Return -> line out "return %s;" expr
  | Give n -> line out "%s = %s;" (name n) expr

let emit definition =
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
  let rec code label captures fn =
    let out =
      {
        label;
        handlers = fn.entry.handlers;
        declarations = Buffer.create 128;
        cases = Buffer.create 256;
        body = Buffer.create 512;
        width = 0;
      }
    in
    let closure fn =
      let label = Printf.sprintf "fn_%s_%d" root fn.index in
      let captures = locals (Liveness.captures live fn) in
      code label captures fn;
      let env =
        match captures with
        | [] -> "NULL"
        | _ ->
            Printf.sprintf "store(run, %d, %s)" (List.length captures)
              (pack out name captures)
      in
      let make = if fn.entry.handlers then "general" else "plain" in
      Printf.sprintf "%s(%s, %s)" make label env
    in
    let step destination op =
      let finish = deliver out destination in
      match op with
      | Atom x -> finish (operand x)
      | Lambda fn -> finish (closure fn)
      | Binary (((Add | Eq) as op), a, b, None) when a.typ = Int ->
          let f = if op = Add then "add" else "equal_numbers" in
          finish (Printf.sprintf "%s(%s, %s)" f (atom a) (atom b))
      | Call c -> (
          let expr = call out c in
          match (Liveness.at_call live c, destination) with
          | Immediate, _ -> finish (Printf.sprintf "ready(%s)" expr)
          | Forward, Return -> finish expr
          | Resume inputs, Give n ->
              finish expr;
              resume out n c.site inputs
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
            line out "goto done_%s;" (name n));
        line out "skip%d: ;" label
      in
      let rec body = function
        | Define (b, fn, rest) ->
            declare out (Source b);
            deliver out (Give (Source b)) (closure fn);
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
              success = { owner = Some "Result"; name = "Ok"; _ };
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
        | _ -> failwith "unsupported control flow"
      in
      body path;
      match destination with
      | Give n when !needs_label -> line out "done_%s: ;" (name n)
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
    block Return fn.result.node;
    write out
  in
  code ("entry_" ^ root) [] top
