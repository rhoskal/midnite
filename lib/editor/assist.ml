open Common
open Frontend
open Semantics
module Check = Type_checker

type kind = Module | Type | Constructor | Function | Value | Parameter | Field

type item = {
  name : string;
  kind : kind;
  detail : string option;
  doc : string option;
  insert : string;
}

type completion = { replace : Location.span; items : item list }

type signature = {
  label : string;
  parameters : string list;
  active : int option;
  doc : string option;
}

type t = { completion : completion option; signature : signature option }

let ( let* ) = Option.bind

(* Parameter labels are kept separately from their types. Commas in a
   callback type or a type argument never separate parameters of this call. *)
type label = Named_parameter of string | Named_field of string
type parameter = { text : string; label : label option }
type candidate = { item : item; params : parameter list option }

let candidate ?detail ?doc ?params kind name =
  let item =
    { name; kind; detail; doc = Option.map Doc_comment.text doc; insert = name }
  in
  { item; params }

let parameter (p : Ast.param) text =
  let label = if p.named then Some (Named_parameter p.name.node) else None in
  { text; label }

let typed ?doc name (v : Check.value_type) =
  let detail = Check.value_signature name v in
  match (v.typ, v.params) with
  | Function (types, _, _), Some params ->
      let params =
        List.map2
          (fun p ty -> parameter p (Check.parameter_signature p ty))
          params types
      in
      candidate ~detail ?doc ~params Function name
  | Function (types, _, _), None ->
      (* A function held in a value is called entirely by position. *)
      let params =
        List.map
          (fun ty -> { text = Check.string_of_ty ty; label = None })
          types
      in
      candidate ~detail ?doc ~params Value name
  | _ -> candidate ~detail ?doc Value name

let applied name params =
  name ^ "(" ^ String.concat ", " (List.map (fun p -> p.text) params) ^ ")"

(* A not-yet-checked function still has its written parameters. Don't guess
   types, or borrow them from a previous version of this declaration. *)
type declaration = Variable of Ast.type_expr option | Direct of Ast.param list

let declaration (decl : Ast.decl) =
  match decl.node with
  | Function fn -> Direct fn.params
  | Value v -> Variable v.annotation

let written ?doc name = function
  | Variable None -> candidate ?doc Value name
  | Variable (Some ty) ->
      let detail = name ^ " : " ^ Ast.type_expr_source ty in
      let params =
        match ty.node with
        | TypeFunction (args, _, _) ->
            Some
              (List.map
                 (fun arg -> { text = Ast.type_expr_source arg; label = None })
                 args)
        | _ -> None
      in
      candidate ?doc ~detail ?params Value name
  | Direct params ->
      let param (p : Ast.param) =
        let ty =
          match p.annotation with
          | None -> ""
          | Some t -> " : " ^ Ast.type_expr_source t
        in
        parameter p ((if p.named then "~" else "") ^ p.name.node ^ ty)
      in
      let params = List.map param params in
      candidate ?doc ~params
        ~detail:("fun " ^ applied name params)
        Function name

let constructor ?doc (c : Ast.constructor_decl) types =
  let field (f : Ast.field_decl) ty =
    let ty = Check.string_of_ty ty in
    match f.name with
    | Some n ->
        { text = n.node ^ " : " ^ ty; label = Some (Named_field n.node) }
    | None -> { text = ty; label = None }
  in
  let name = c.name.node in
  match List.map2 field c.fields types with
  | [] -> candidate ?doc Constructor name
  | params ->
      candidate ?doc ~params ~detail:(applied name params) Constructor name

type call = {
  qualifier : string option;
  name : string Ast.located;
  piped : bool;
  index : int;
  starts : bool;
}

let call piped (callee : Ast.expr) (index, starts) =
  let* qualifier, name =
    match callee.node with
    | Var name | Constructor name -> Some (None, name)
    | QualifiedVar q | QualifiedConstructor q ->
        Some (Some q.qualifier.node, q.name)
    | _ -> None
  in
  Some
    {
      qualifier;
      name;
      piped;
      index = (if piped then index + 1 else index);
      starts;
    }

(* Walk only the path to the cursor. A top-level name can be used before
   its declaration, but a local binding becomes visible after its right side.
   A local function can also call itself. *)
let inside cursor (program : Ast.program) =
  let offset = Cursor.offset cursor in
  let contains (expr : Ast.expr) =
    expr.location.span.start <= offset && offset <= expr.location.span.stop
  in
  let here = ref [] and current = ref None and self = ref None in
  let bind ?(as_ = Variable None) (name : string Ast.located) =
    if name.node <> Ast.unused then here := (name, as_) :: !here
  in
  let parameters ps =
    List.iter
      (fun (p : Ast.param) -> bind ~as_:(Variable p.annotation) p.name)
      ps
  in
  let rec pattern (p : Ast.pattern) =
    match p.node with
    | PatternName n -> bind n
    | PatternList ps -> List.iter pattern ps
    | PatternCons (a, b) ->
        pattern a;
        pattern b
    | PatternPrefix (_, p) -> pattern p
    | PatternConstructor (_, ps) | PatternQualified (_, ps) ->
        List.iter (fun a -> pattern (Ast.pattern_argument_value a)) ps
    | PatternWildcard | PatternNumber _ | PatternString _ | PatternChar _ -> ()
  in
  let local l =
    let rhs = Ast.local_body l in
    if rhs.location.span.stop < offset then
      match l with
      | Ast.Declared d -> bind ~as_:(declaration d) (Ast.decl_name d)
      | TakenApart { pattern = p; _ } | Fallible { pattern = p; _ } -> pattern p
      | Assert _ -> ()
    else if contains rhs then
      match l with
      | Declared { node = Function fn; _ } ->
          bind ~as_:(Direct fn.params) fn.name;
          parameters fn.params
      | _ -> ()
  in
  let enter piped callee args =
    Option.iter
      (fun slot -> current := call piped callee slot)
      (Cursor.argument cursor callee args)
  in
  let rec visit (expr : Ast.expr) =
    if contains expr then begin
      (match expr.node with
      | Let (ls, _) -> List.iter local ls
      | Lambda (ps, body) when contains body -> parameters ps
      | Match { branches; _ } ->
          List.iter
            (fun (b : Ast.branch) -> if contains b.body then pattern b.pattern)
            branches
      | Handle { state; branches; _ } ->
          List.iter
            (fun (b : Ast.handler_branch) ->
              if contains b.answer then begin
                Option.iter (fun (n, _) -> bind n) state;
                List.iter (fun n -> bind n) b.params
              end)
            branches
      | Call (callee, args) -> enter false callee args
      | Pipe { callee; arguments; _ } -> enter true callee arguments
      | _ -> ());
      List.iter visit (Ast.children expr)
    end
  in
  List.iter
    (fun (d : Ast.decl) ->
      let body = Ast.decl_body d in
      if contains body then begin
        (match d.node with
        | Value v -> self := Some v.name.node
        | Function fn -> parameters fn.params);
        visit body
      end)
    program.declarations;
  (!here, !current, !self)

let eligible_for_pipe c =
  match c.params with
  | Some ({ label = None; _ } :: _) -> true
  | Some _ -> false
  | None -> c.item.kind = Module || (c.item.kind = Value && c.item.detail = None)

let suggestions cursor (scope : Check.scope) =
  let program = scope.syntax in
  let locals, current, self = inside cursor program in
  let use (name : string Ast.located) =
    List.find_map
      (fun (u : Check.occurrence) ->
        if u.name.location = name.location then u.value else None)
      scope.uses
  in
  let bindings = Hashtbl.of_seq (List.to_seq scope.bindings) in
  let arguments = Hashtbl.of_seq (List.to_seq scope.constructor_arguments) in
  let members qualifier context =
    let result = ref [] in
    let add c = result := c :: !result in
    let expressions = context = `Expression in
    let constraint_only = context = `Constraint in
    let upper = context = `Upper || constraint_only in
    let file (syntax : Ast.program) ~visible ~visible_upper =
      let value doc (name : string Ast.located) params =
        if expressions && visible name.node then begin
          let key =
            match qualifier with
            | None -> name.node
            | Some q -> q ^ "." ^ name.node
          in
          match Hashtbl.find_opt bindings key with
          | Some v -> add (typed ?doc name.node v)
          | None -> add (written ?doc name.node params)
        end
      in
      let type_name ?(constraint_name = false) doc (name : string Ast.located) =
        if
          upper
          && (constraint_name || not constraint_only)
          && visible_upper name.node
        then add (candidate ?doc Type name.node)
      in
      let op (o : Ast.operation) = value o.doc o.name (Direct o.params) in
      List.iter
        (fun (d : Ast.decl) ->
          value (Ast.decl_doc d) (Ast.decl_name d) (declaration d))
        syntax.declarations;
      List.iter
        (fun (f : Ast.foreign_decl) -> value f.doc f.name (Direct f.params))
        syntax.foreign;
      List.iter
        (fun (e : Ast.effect_decl) ->
          type_name e.doc e.name;
          List.iter op e.operations)
        syntax.effects;
      List.iter
        (fun (c : Ast.capability) ->
          type_name ~constraint_name:true c.doc c.name;
          op c.member)
        syntax.capabilities;
      List.iter
        (fun (d : Ast.type_decl) ->
          type_name d.doc d.name;
          if not upper then
            List.iter
              (fun (c : Ast.constructor_decl) ->
                if visible c.name.node then
                  Option.iter
                    (fun types -> add (constructor ?doc:d.doc c types))
                    (Hashtbl.find_opt arguments c.name.location))
              d.constructors)
        syntax.types
    in
    if qualifier = None then begin
      file program
        ~visible:(fun name -> Some name <> self)
        ~visible_upper:(fun _ -> true);
      if upper then
        List.iter
          (fun name -> add (candidate Type name))
          (if constraint_only then
             "Comparable" :: Check.builtin_constraint_names
           else Check.builtin_type_names)
      else
        List.iter
          (fun name -> add (candidate Constructor name))
          Check.builtin_constructor_names;
      if expressions then
        List.iter
          (fun ((n : string Ast.located), ps) ->
            add
              (match use n with
              | Some v -> typed n.node v
              | None -> written n.node ps))
          locals
    end;
    let lists name items =
      List.exists (fun e -> (Ast.exposed_name e).node = name) items
    in
    List.iter
      (fun ((i : Check.import), (m : Check.checked)) ->
        let prefix = match qualifier with None -> "" | Some q -> q ^ "." in
        (* A module can qualify a type or constraint only if it exposes
           one. In particular [Numeric] here is a constraint, not the
           module that provides [Numeric.power]. *)
        let qualifies = function
          | Ast.ExposedUpper { name; _ } ->
              (not constraint_only)
              || List.exists
                   (fun (c : Ast.capability) -> c.name.node = name.node)
                   m.capabilities
          | ExposedValue _ -> false
        in
        if
          String.starts_with ~prefix i.called
          && ((not upper)
             || Option.fold ~none:false ~some:(List.exists qualifies) m.listed)
        then begin
          let len = String.length prefix in
          let name = String.sub i.called len (String.length i.called - len) in
          add
            (candidate
               ~detail:("module " ^ i.module_name)
               ?doc:m.module_doc Module name)
        end;
        let expose ~visible ~visible_upper =
          Option.iter (file ~visible ~visible_upper) m.syntax
        in
        match qualifier with
        | Some q when q = i.called ->
            let visible name =
              name <> "main" && List.mem name (Option.get m.exposed)
            in
            expose ~visible ~visible_upper:(fun name ->
                lists name (Option.get m.listed))
        | None ->
            let visible name =
              List.mem name i.values || List.mem name i.constructors
            in
            let visible_upper name =
              List.exists
                (fun (decl : Ast.import) ->
                  decl.module_name.node = i.module_name
                  && lists name decl.exposing)
                program.imports
            in
            expose ~visible ~visible_upper
        | Some _ -> ())
      scope.imported;
    !result
  in
  let resolve (call : call) =
    let* c =
      List.find_opt
        (fun c -> c.item.name = call.name.node && c.item.kind <> Module)
        (members call.qualifier `Expression)
    in
    let c =
      match use call.name with
      | Some v when c.item.kind <> Constructor ->
          let at_use = typed call.name.node v in
          { at_use with item = { at_use.item with doc = c.item.doc } }
      | _ -> c
    in
    if call.piped && not (eligible_for_pipe c) then None
    else
      let* params = c.params in
      let* label = c.item.detail in
      let active =
        if call.index < List.length params then Some call.index else None
      in
      let parameters = List.map (fun p -> p.text) params in
      let slot =
        if not call.starts then `Expression
        else
          match List.nth_opt params call.index with
          | None -> `Full
          | Some { label = Some label; text } -> `Label (label, text)
          | Some _ -> `Expression
      in
      Some ({ label; parameters; active; doc = c.item.doc }, slot)
  in
  let signature, slot =
    match Option.bind current resolve with
    | Some (s, slot) -> (Some s, slot)
    | None -> (None, `Expression)
  in
  let completion =
    match Cursor.context cursor with
    | `None -> None
    | context ->
        let prefix = Cursor.prefix cursor in
        let items =
          match (slot, Cursor.qualifier cursor) with
          | `Full, None -> []
          | `Label (label, text), None ->
              let kind, name, variable =
                match label with
                | Named_parameter n -> (Parameter, "~" ^ n, n)
                | Named_field n -> (Field, n, n)
              in
              let shorthand () =
                List.exists
                  (fun c -> c.item.kind = Value && c.item.name = variable)
                  (members None `Expression)
              in
              let insert =
                if Cursor.followed_by_equals cursor || shorthand () then name
                else name ^ " = "
              in
              [ { name; kind; insert; detail = Some text; doc = None } ]
          | _ when Cursor.named cursor -> []
          | _ ->
              members (Cursor.qualifier cursor) context
              |> List.filter_map (fun c ->
                  if Cursor.piped cursor && not (eligible_for_pipe c) then None
                  else Some c.item)
        in
        let items =
          List.filter
            (fun (i : item) -> String.starts_with ~prefix i.name)
            items
          |> List.sort_uniq (fun (a : item) b -> String.compare a.name b.name)
        in
        Some { replace = Cursor.word cursor; items }
  in
  { completion; signature }

let inspect ~library ~entry ~filename ~source ~offset ~start =
  let* cursor, program, incomplete =
    Cursor.prepare ~filename source ~offset:(offset + start)
  in
  let* files = Result.to_option (Loader.load_parsed ~library ~entry program) in
  let* scope = Result.to_option (Check.scope ?incomplete ~library files) in
  let result = suggestions cursor scope in
  let relative { replace; items } =
    let replace =
      { Location.start = replace.start - start; stop = replace.stop - start }
    in
    { replace; items }
  in
  Some { result with completion = Option.map relative result.completion }
