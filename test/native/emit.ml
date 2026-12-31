open Frontend
open Native
open Semantics
open Ordered

let name parameters = function
  | Source b -> List.assoc b.id parameters
  | Temporary t -> Printf.sprintf "t%d" t.index

let value parameters = function
  | Read n -> name parameters n
  | Literal (Int n) -> Emit_calls.integer n
  | _ -> failwith "unsupported operand"

let atom parameters a = value parameters a.node
let line indent fmt = Printf.ksprintf (fun s -> print_endline (indent ^ s)) fmt

let binary indent parameters result op a b =
  let left = atom parameters a and right = atom parameters b in
  match op with
  | Ast.Eq -> line indent "const int %s = %s == %s;" result left right
  | Add | Sub ->
      let operation = if op = Add then "add" else "sub" in
      line indent "int64_t %s;" result;
      line indent "if (__builtin_%s_overflow(%s, %s, &%s)) overflow();"
        operation left right result
  | _ -> failwith "unsupported binary operation"

let sum_to definition =
  let parameters, path =
    match definition with
    | Function
        ( { typ = Arrow ([ Int; Int ], _, Int); _ },
          { entry; params = [ Some a; Some b ]; loop = true; result; _ } )
      when entry = Core.plain ->
        ([ (a.id, "n"); (b.id, "total") ], result.node)
    | _ -> failwith "expected a loop in sum_to : (Int, Int) -> Int"
  in
  let rec block indent = function
    | Bind
        ( n,
          {
            node =
              Binary (op, a, b, (Direct | Preserve (Representation Integers)));
            _;
          },
          rest ) ->
        binary indent parameters (name parameters n) op a b;
        block indent rest
    | Finish { node = Atom x; _ } ->
        line indent "return %s;" (value parameters x)
    | If (condition, yes, no) ->
        line indent "if (%s) {" (atom parameters condition);
        block (indent ^ "  ") yes;
        line indent "} else {";
        block (indent ^ "  ") no;
        line indent "}"
    | Recur { arguments = [ first; second ]; _ } ->
        (* Both arguments can still read either parameter. *)
        line indent "const int64_t next_n = %s;" (atom parameters first);
        line indent "const int64_t next_total = %s;" (atom parameters second);
        line indent "n = next_n;";
        line indent "total = next_total;";
        line indent "continue;"
    | _ -> failwith "unsupported control flow in sum_to"
  in
  print_endline "#include <stdint.h>";
  print_endline "_Noreturn void overflow(void);";
  print_endline "int64_t sum_to(int64_t n, int64_t total) {";
  print_endline "  for (;;) {";
  block "    " path;
  print_endline "  }";
  print_endline "}"

let () =
  match Sys.argv with
  | [| _; "--chains"; count |] ->
      let n = int_of_string count in
      Printf.printf "enum { STEPS = %d };\n" n;
      List.iter
        (fun shape -> Emit_calls.emit stdout (Fixture.chain shape n))
        Fixture.[ Last; Sum; Rolling; Taper; Holes ]
  | [| _; path; fn |] ->
      let source = In_channel.with_open_bin path In_channel.input_all in
      let emit = if fn = "sum_to" then sum_to else Emit_calls.emit stdout in
      emit (Fixture.definition ~path ~source fn)
  | _ -> failwith "usage: emit FILE NAME | emit --chains COUNT"
