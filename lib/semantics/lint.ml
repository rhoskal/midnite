open Common
open Frontend

type rule =
  | Predicate_suffix
  | Unused_parameter
  | Recursive_equality
  | Hex_float_suffix

let id = function
  | Predicate_suffix -> "predicate-suffix"
  | Unused_parameter -> "unused-parameter"
  | Recursive_equality -> "recursive-equality"
  | Hex_float_suffix -> "hex-float-suffix"

type finding = { rule : rule; diagnostic : Diagnostics.t }

let finding rule location message hint =
  { rule; diagnostic = { location; message; related = []; hint = Some hint } }

(* A local function is in scope from its own declaration to the end of
   its let. A rename must not shadow an earlier name or be shadowed later. *)
type scope = File | Local of Location.span

let overlap one other =
  match (one, other) with
  | File, _ | _, File -> true
  | Local a, Local b -> a.start < b.stop && b.start < a.stop

let predicate_suffix imports predicates =
  let taken scope proposed =
    List.exists
      (fun (i : Type_checker.import) -> List.mem proposed i.values)
      imports
    || List.exists
         (fun (other, (name : string Ast.located)) ->
           name.node = proposed && overlap scope other)
         predicates
  in
  List.filter_map
    (fun (scope, (name : string Ast.located)) ->
      if Ast.is_predicate name.node then None
      else
        let proposed = name.node ^ "?" in
        let hint =
          if taken scope proposed then
            Printf.sprintf
              "`%s` would clash with another name; choose a different name \
               ending in `?`"
              proposed
          else
            Printf.sprintf "rename `%s` to `%s` and update its uses" name.node
              proposed
        in
        Some
          (finding Predicate_suffix name.location
             (Printf.sprintf
                "`%s` returns a Bool, but its name doesn't end in `?`" name.node)
             hint))
    predicates

let unused_parameters owner params body =
  List.filter_map
    (fun (param : Ast.param) ->
      let name = param.name in
      if param.named || name.node = Ast.unused || Ast.mentions name.node body
      then None
      else
        Some
          (finding Unused_parameter name.location
             (Printf.sprintf "%s doesn't use its parameter `%s`" owner name.node)
             (Printf.sprintf
                "use `%s` in the body, or write `_` if the argument is \
                 intentionally ignored"
                name.node)))
    params

(* A generic provider can get its own comparison as an implicit input.
   That's fine on children. Warn only about comparing the original operands,
   not every recursive use, and don't try to prove a branch is reachable. *)
let recursive_equality (file : Type_checker.checked) =
  let providers =
    Type_checker.providers file
    |> List.filter_map (fun ((impl : Type_checker.implementation), name) ->
        match impl.declaration.capability with
        | Constraint { node = "Eq"; _ } -> Some name.Ast.node
        | _ -> None)
  in
  let check (decl : Ast.decl) =
    match decl.node with
    | Function { name; params; body; _ } when List.mem name.node providers ->
        let inputs =
          List.filter_map
            (fun (p : Ast.param) ->
              if p.name.node = Ast.unused then None
              else Some (Core.binding file.core p.name).id)
            params
        in
        let input (e : Ast.expr) =
          match e.node with
          | Var _ -> List.mem (Core.reference file.core e).binding.id inputs
          | _ -> false
        in
        let rec visit found (expr : Ast.expr) =
          match expr.node with
          | Binary (((Eq | NotEq) as op), a, b) when input a && input b ->
              finding Recursive_equality
                (Location.merge a.location b.location)
                (Printf.sprintf
                   "when `%s` implements `Eq`, this `%s` calls it again on its \
                    own inputs"
                   name.node (Ast.binary_op_symbol op))
                (Printf.sprintf
                   "compare the parts that matter, or omit `= %s` to compare \
                    every field"
                   name.node)
              :: found
          | _ -> List.fold_left visit found (Ast.children expr)
        in
        visit [] body
    | _ -> []
  in
  List.concat_map check file.functions

(* In hex, [f64] is three valid digits. Don't change the value of a valid
   literal, but point out an apparent suffix after a complete number. The
   syntax tree keeps the value, not the spelling. Only scan candidate files. *)
let hex_float_suffix ~filename source =
  if
    not
      (String.includes ~affix:"0x" source && String.includes ~affix:"f64" source)
  then []
  else
    let lexer = Lexer.create source filename in
    let rec scan findings =
      let { Token.kind; lexeme; location } = Lexer.next_token lexer in
      match kind with
      | EOF -> findings
      | Int n
        when String.starts_with ~prefix:"0x" lexeme
             && String.ends_with ~suffix:"f64" lexeme
             && String.length lexeme > 5
             && lexeme.[String.length lexeme - 4] <> '_' ->
          let prefix = String.sub lexeme 0 (String.length lexeme - 3) in
          let message =
            Printf.sprintf
              "`%s` is the hexadecimal spelling of `%Ld`; `f64` is part of the \
               number"
              lexeme n
          in
          let hint =
            Printf.sprintf
              "write `%s_f64` to keep all the digits, or `%Ldf64` for the \
               Float value of `%s`"
              prefix (Int64.of_string prefix) prefix
          in
          scan (finding Hex_float_suffix location message hint :: findings)
      | _ -> scan findings
    in
    scan []

let check ?source (file : Type_checker.checked) =
  let spellings =
    match (source, file.syntax) with
    | Some source, Some syntax ->
        hex_float_suffix ~filename:syntax.eof.filename source
    | _ -> []
  in
  let predicates = ref [] and unused = ref [] in
  let signature scope name =
    if Core.is_predicate (Core.binding file.core name) then
      predicates := (scope, name) :: !predicates
  in
  let parameters owner params body =
    unused := List.rev_append (unused_parameters owner params body) !unused
  in
  let declaration scope (decl : Ast.decl) =
    match decl.node with
    | Value _ -> ()
    | Function { name; params; body; _ } ->
        signature scope name;
        parameters (Printf.sprintf "`%s`" name.node) params body
  in
  let rec visit (expr : Ast.expr) =
    (match expr.node with
    | Lambda (params, body) -> parameters "this `fn`" params body
    | Let (locals, _) ->
        List.iter
          (function
            | Ast.Declared decl ->
                let block = Location.merge decl.location expr.location in
                declaration (Local block.span) decl
            | TakenApart _ | Fallible _ -> ())
          locals
    | _ -> ());
    List.iter visit (Ast.children expr)
  in
  List.iter (fun (f : Ast.foreign_decl) -> signature File f.name) file.foreign;
  List.iter
    (fun (c : Ast.capability) -> signature File c.member.name)
    file.capabilities;
  List.iter
    (fun (group : Ast.effect_decl) ->
      List.iter
        (fun (op : Ast.operation) -> signature File op.name)
        group.operations)
    file.effect_declarations;
  List.iter (declaration File) file.functions;
  List.iter (fun d -> visit (Ast.decl_body d)) (file.functions @ file.values);
  let start f = f.diagnostic.location.span.start in
  List.sort
    (fun a b -> Int.compare (start a) (start b))
    (predicate_suffix file.imports !predicates
    @ !unused @ spellings @ recursive_equality file)
