open Common
open Frontend
open Semantics

let fail message =
  prerr_endline message;
  exit 1

let check path =
  let get = function
    | Ok value -> value
    | Error (d : Diagnostics.t) ->
        fail (Location.to_string d.location ^ ": " ^ d.message)
  in
  let library = Standard_library.modules in
  let read path =
    try Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error message -> Error message
  in
  let list path =
    try Array.to_list (Sys.readdir path) with Sys_error _ -> []
  in
  let source = match read path with Ok text -> text | Error e -> fail e in
  let files = get (Loader.load ~library ~path ~source ~files:{ read; list }) in
  let program = get (Type_checker.check_program ~library files) in
  List.hd (List.rev program.modules)

(* Use one vocabulary for the definition and all its instances. *)
let printer () =
  let names = Hashtbl.create 8 in
  let variable id =
    match Hashtbl.find_opt names id with
    | Some name -> name
    | None ->
        let name = Printf.sprintf "t%d" (1 + Hashtbl.length names) in
        Hashtbl.add names id name;
        name
  in
  let rec show (ty : Core.ty) : Type_checker.ty =
    match ty with
    | Int -> Int
    | Float -> Float
    | Char -> Char
    | String -> String
    | Variable id -> Variable (variable id)
    | Data (name, arguments) -> Named (name, List.map show arguments)
    | Arrow (params, groups, result) ->
        let params = List.map show params in
        Function (params, List.map Requirements.name groups, show result)
  in
  fun ty -> Type_checker.string_of_ty (show ty)

let qualified owner name =
  match owner with Some owner -> owner ^ "." ^ name | None -> name

let evidence id = Printf.sprintf "#%d" id

let supplied = function
  | [] -> ""
  | args -> " [" ^ String.concat ", " args ^ "]"

let rec argument (arg : Evidence.argument) =
  match arg with
  | Bound id -> evidence id
  | Primitive -> "primitive"
  | Provided { from_module; provider; arguments } ->
      qualified from_module provider ^ supplied (List.map argument arguments)
  | Let (bindings, result) ->
      let bind (id, arg) = evidence id ^ " = " ^ argument arg in
      "let "
      ^ String.concat ", " (List.map bind bindings)
      ^ " in " ^ argument result

let position (at : Location.t) =
  Printf.sprintf "%d:%d" at.position.line at.position.column

let target own ~recur = function
  | Core.Computed -> "computed"
  | Constructor c -> "constructor " ^ qualified c.owner c.name
  | Named { binding; evidence; _ } ->
      let name =
        if binding.id.owner = own then
          binding.name ^ "@" ^ position binding.location
        else qualified binding.id.owner binding.name
      in
      let kind =
        match binding.kind with
        | Operation { group; slot } ->
            Printf.sprintf "operation %s[%d]" group slot
        | Foreign _ -> "foreign"
        | Value -> "value"
        | Function -> if recur then "recur" else "fun"
      in
      kind ^ " " ^ name ^ supplied (List.map argument evidence)

let inspect (file : Type_checker.checked) decl =
  let core = file.core and show = printer () in
  let rec definition indent decl =
    let binding = Core.binding core (Ast.decl_name decl) in
    let kind, path =
      match decl.node with
      | Function { body; _ } ->
          ("fun", fst (Control.function_body core ~self:binding.id body))
      | Value { body; _ } -> ("value", Control.expression body)
    in
    Printf.printf "%s%s %s%s : %s\n" indent kind binding.name
      (supplied (List.map evidence binding.parameters))
      (show binding.typ);
    body (indent ^ "  ") path
  and body indent path =
    let visit expr = body indent (Control.expression expr) in
    let site ~recur (site : Control.call) =
      visit site.callee;
      List.iter visit site.arguments;
      let call, invocation = Core.callee core site.callee in
      let wait =
        match invocation.suspension with
        | Immediate -> "immediate"
        | May_suspend -> "may suspend"
      in
      Printf.printf "%s%s  %s : %s  (%s%s)\n" indent
        (position site.callee.location)
        (target file.name ~recur call)
        (show (Core.type_of core site.callee))
        (if invocation.handlers then "handlers, " else "")
        wait
    in
    match path with
    | Call call -> site ~recur:false call
    | Recur call -> site ~recur:true call
    | Return ({ node = Lambda (_, inner); _ } as fn) ->
        Printf.printf "%sfn@%s : %s\n" indent (position fn.location)
          (show (Core.type_of core fn));
        body (indent ^ "  ") (Control.expression inner)
    | Return expr -> List.iter visit (Ast.children expr)
    | Define (decl, next) ->
        (match decl.node with
        | Function _ -> definition indent decl
        | Value { body; _ } -> visit body);
        body indent next
    | Unpack (_, value, next) | On_success { value; next; _ } ->
        visit value;
        body indent next
    | If (condition, yes, no) ->
        visit condition;
        body indent yes;
        body indent no
    | Short_circuit { left; otherwise; _ } ->
        visit left;
        body indent otherwise
    | Match (subject, branches) ->
        visit subject;
        List.iter (fun (_, path) -> body indent path) branches
  in
  definition "" decl

let () =
  match Sys.argv with
  | [| _; path; name |] -> (
      let file = check path in
      match
        List.find_opt
          (fun decl -> (Ast.decl_name decl).node = name)
          (file.functions @ file.values)
      with
      | Some decl -> inspect file decl
      | None -> fail ("no top-level definition named " ^ name ^ " in " ^ path))
  | _ -> fail "usage: calls FILE NAME"
