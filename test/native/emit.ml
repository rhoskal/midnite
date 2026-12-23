open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> failwith d.message

let sum_to path =
  let library = Standard_library.modules in
  let files =
    { Loader.read = (fun _ -> Error "missing"); list = (fun _ -> []) }
  in
  let source = In_channel.with_open_bin path In_channel.input_all in
  let files = get (Loader.load ~library ~path ~source ~files) in
  let program = get (Type_checker.check_program ~library files) in
  let entry = List.hd (List.rev program.modules) in
  let name = "sum_to" in
  let fn = List.find (fun d -> (Ast.decl_name d).node = name) entry.functions in
  let binding = Core.binding entry.core (Ast.decl_name fn) in
  match (binding.typ, fn.node) with
  | Arrow ([ Int; Int ], [], Int), Function { params = [ a; b ]; body; _ } ->
      let path, turns =
        Control.function_body entry.core ~self:binding.id body
      in
      if turns = [] then failwith "expected a loop in sum_to";
      let id name = (Core.binding entry.core name).id in
      (entry.core, [ (id a.name, "n"); (id b.name, "total") ], path)
  | _ -> failwith "expected sum_to : (Int, Int) -> Int"

let emit (core, parameters, path) =
  let temporary = ref 0 in
  let rec block indent (path : Control.t) =
    let line fmt = Printf.ksprintf (fun s -> print_endline (indent ^ s)) fmt in
    (* Only constants and names remain as C operands. In particular a check
       on the left must finish before the right starts. *)
    let rec value (expr : Ast.expr) =
      match expr.node with
      | Var _ -> List.assoc (Core.reference core expr).binding.id parameters
      | Int n when n = Int64.min_int -> "INT64_MIN"
      | Int n -> Printf.sprintf "INT64_C(%Ld)" n
      | Binary (((Add | Sub | Eq) as op), left, right) ->
          let a = value left in
          let b = value right in
          incr temporary;
          let result = Printf.sprintf "t%d" !temporary in
          if op = Eq then line "const int %s = %s == %s;" result a b
          else begin
            let operation = if op = Add then "add" else "sub" in
            line "int64_t %s;" result;
            line "if (__builtin_%s_overflow(%s, %s, &%s)) overflow();" operation
              a b result
          end;
          result
      | _ ->
          failwith
            ("unsupported operand at " ^ Common.Location.to_string expr.location)
    in
    match path with
    | Return expr -> line "return %s;" (value expr)
    | If (condition, yes, no) ->
        line "if (%s) {" (value condition);
        block (indent ^ "  ") yes;
        line "} else {";
        block (indent ^ "  ") no;
        line "}"
    | Recur { arguments = [ first; second ]; _ } ->
        (* Both arguments can still read either parameter. *)
        line "const int64_t next_n = %s;" (value first);
        line "const int64_t next_total = %s;" (value second);
        line "n = next_n;";
        line "total = next_total;";
        line "continue;"
    | _ -> failwith "unsupported control flow in sum_to"
  in
  print_endline "#include <stdint.h>";
  print_endline "_Noreturn void overflow(void);";
  print_endline "int64_t sum_to(int64_t n, int64_t total) {";
  print_endline "  for (;;) {";
  block "    " path;
  print_endline "  }";
  print_endline "}"

let () = emit (sum_to Sys.argv.(1))
