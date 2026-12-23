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
      Printf.sprintf "text(%S)" s
  | _ -> failwith "unsupported operand"

let atom a = operand a.node

let array show = function
  | [] -> "NULL"
  | xs -> "(const Value[]){" ^ String.concat ", " (List.map show xs) ^ "}"

let call handlers call =
  let apply fn =
    let args = array atom call.arguments in
    if call.invocation.handlers then
      Printf.sprintf "invoke(run, %s, %s, %s)" fn args handlers
    else Printf.sprintf "direct(run, %s, %s)" fn args
  in
  match call.target with
  | Computed a -> apply (atom a)
  | Named { binding; evidence = []; _ } -> apply (name (Source binding))
  | Construct { owner = Some "Pair"; name = "Pair"; _ } -> (
      match call.arguments with
      | [ a; b ] -> Printf.sprintf "pair(run, %s, %s)" (atom a) (atom b)
      | _ -> failwith "invalid pair")
  | _ -> failwith "unsupported callee"

let emit definition =
  let live = Liveness.analyze definition in
  (* A resume point is another C function. Its only local inputs are the
     saved names and one new argument, the answer. Emit each dependency
     before its user, including functions made after resuming. *)
  let rec code label (entry : Core.invocation) saved params path =
    let out = Buffer.create 256 in
    let line fmt = Printf.bprintf out ("  " ^^ fmt ^^ "\n") in
    let handlers = if entry.handlers then "handlers" else "NULL" in
    let bind n expr = line "const Value %s = %s;" (name n) expr in
    let closure fn =
      let label = Printf.sprintf "fn%d" fn.index in
      let captures = locals (Liveness.captures live fn) in
      emit_function label captures fn;
      let env =
        match captures with
        | [] -> "NULL"
        | _ ->
            Printf.sprintf "store(run, %d, %s)" (List.length captures)
              (array name captures)
      in
      let make = if fn.entry.handlers then "general" else "plain" in
      Printf.sprintf "%s(%s, %s)" make label env
    in
    let immediate c = Printf.sprintf "ready(%s)" (call handlers c) in
    let expression = function
      | Atom x -> operand x
      | Lambda fn -> closure fn
      | Binary (Add, a, b, None) when a.typ = Int ->
          Printf.sprintf "add(%s, %s)" (atom a) (atom b)
      | Call c -> (
          match Liveness.at_call live c with
          | Immediate -> immediate c
          | Forward -> call handlers c
          | Resume _ -> failwith "missing continuation")
      | _ -> failwith "unsupported operation"
    in
    let rec body = function
      | Define (b, fn, rest) ->
          bind (Source b) (closure fn);
          body rest
      | Bind (n, { node = Call c; _ }, rest) -> (
          match Liveness.at_call live c with
          | Resume inputs ->
              let saved = locals inputs in
              let label = Printf.sprintf "resume%d" c.site in
              code label entry saved [ Some n ] rest;
              line "return after(run, %s, %s, %s, %d, %s);" (call handlers c)
                label handlers (List.length saved) (array name saved)
          | Immediate ->
              bind n (immediate c);
              body rest
          | Forward -> failwith "forward with work remaining")
      | Bind (n, op, rest) ->
          bind n (expression op.node);
          body rest
      | Finish op -> line "return %s;" (expression op.node)
      | _ -> failwith "expected straight-line code"
    in
    List.iteri (fun i n -> line "const Value %s = env[%d];" (name n) i) saved;
    List.iteri
      (fun i ->
        Option.iter (fun n -> line "const Value %s = args[%d];" (name n) i))
      params;
    body path;
    Printf.printf
      "static Value %s(Run *run, const Value *env, const Value *args%s) {\n\
       %s}\n\n"
      label
      (if entry.handlers then ", void *handlers" else "")
      (Buffer.contents out)
  and emit_function label saved fn =
    let params = List.map (Option.map (fun b -> Source b)) fn.params in
    code label fn.entry saved params fn.result.node
  in
  match definition with
  | Function ({ parameters = []; _ }, fn) -> emit_function "entry" [] fn
  | _ -> failwith "expected a function without implicit arguments"
