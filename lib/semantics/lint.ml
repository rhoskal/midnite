open Common
open Frontend

type rule = Predicate_suffix | Unused_parameter | Recursive_equality

let id = function
  | Predicate_suffix -> "predicate-suffix"
  | Unused_parameter -> "unused-parameter"
  | Recursive_equality -> "recursive-equality"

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

(* The operator in a generic [fun same?(x, y) = x == y] can call that very
   function when it supplies [Eq]. Check the provider's original arguments,
   not just the operand type: recursion on smaller values is legitimate. *)
let recursive_equality (file : Type_checker.checked) =
  let providers =
    List.filter_map
      (fun (impl : Type_checker.implementation) ->
        match impl.declaration.capability with
        | Constraint { node = "Eq"; _ } -> Some impl.declaration.provider.node
        | _ -> None)
      file.implementations
  in
  let check (decl : Ast.decl) =
    match decl.node with
    | Function { name; params = [ x; y ]; body; _ }
      when List.mem name.node providers ->
        let reads (param : Ast.param) (expr : Ast.expr) =
          match expr.node with
          | Var use when use.node = param.name.node ->
              (Core.reference file.core expr).binding.id
              = (Core.binding file.core param.name).id
          | _ -> false
        in
        let rec visit found (expr : Ast.expr) =
          match expr.node with
          | Binary (((Eq | NotEq) as op), a, b)
            when (reads x a && reads y b) || (reads x b && reads y a) ->
              finding Recursive_equality
                (Location.merge a.location b.location)
                (Printf.sprintf
                   "`%s` calls `%s` again on the same two values when it \
                    implements `Eq`"
                   (Ast.binary_op_symbol op) name.node)
                "compare the parts that matter instead of the two whole values"
              :: found
          | _ -> List.fold_left visit found (Ast.children expr)
        in
        visit [] body
    | _ -> []
  in
  List.concat_map check file.functions

let check (file : Type_checker.checked) =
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
    @ !unused @ recursive_equality file)
