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
    | Rational -> Rational
    | Float -> Float
    | Char -> Char
    | String -> String
    | Bytes -> Bytes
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
  | Representation Integers -> "Numeric Int"
  | Representation Rationals -> "Numeric Rational"
  | Representation Floats -> "Numeric Float"
  | Primitive -> "primitive"
  | Rational_order -> "Comparable Rational"
  | Equal ty -> (
      "Eq "
      ^
      match ty with
      | Integer -> "Int"
      | Fraction -> "Rational"
      | Real -> "Float"
      | Character -> "Char"
      | Text -> "String"
      | Boolean -> "Bool"
      | Byte_sequence -> "Bytes")
  | Elements item -> "Eq List" ^ supplied [ argument item ]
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

let contract (invocation : Core.invocation) wait =
  "  (" ^ (if invocation.handlers then "handlers, " else "") ^ wait ^ ")"

let entry_contract (invocation : Core.invocation) =
  contract invocation
    (match invocation.suspension with
    | Immediate -> "immediate"
    | May_suspend -> "may suspend")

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
      Printf.printf "%s%s  %s : %s%s\n" indent
        (position site.callee.location)
        (target file.name ~recur call)
        (show (Core.type_of core site.callee))
        (entry_contract invocation)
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
    | Unpack (_, value, next)
    | Assert { condition = value; next; _ }
    | On_success { value; next; _ } ->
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

let ordered (file : Type_checker.checked) decl =
  let open Ordered in
  let definition = lower file.core decl in
  let live = Liveness.analyze definition and show = printer () in
  let binding (b : Core.binding) =
    if b.id.owner = file.name then b.name else qualified b.id.owner b.name
  in
  let constructor (c : Core.constructor) = qualified c.owner c.name in
  let reference (r : Core.reference) =
    binding r.binding ^ supplied (List.map argument r.evidence)
  in
  let name = function
    | Source b -> binding b
    | Temporary t -> Printf.sprintf "%%%d" t.index
  in
  let values set =
    let item = function
      | Liveness.Local n -> name n
      | Evidence id -> evidence id
    in
    "["
    ^ String.concat ", " (List.map item (Liveness.Values.elements set))
    ^ "]"
  in
  let call_contract call =
    let wait =
      match Liveness.at_call live call with
      | Immediate -> "immediate"
      | Forward -> "forward"
      | Resume set -> "resume " ^ values set
    in
    contract call.invocation wait
  in
  let list f xs = String.concat ", " (List.map f xs) in
  let literal (value : literal) =
    match value with
    | Int n -> Z.to_string n
    | Rational n -> Q.to_string n ^ " : Rational"
    | Generic n -> Q.to_string n.rational ^ " via " ^ evidence n.parameter
    | Float n -> string_of_float n
    | String s -> Printf.sprintf "%S" s
    | Char c -> Printf.sprintf "U+%04X" (Uchar.to_int c)
  in
  let operand = function
    | Literal x -> literal x
    | Read n -> name n
    | Constructor c -> constructor c
  in
  let atom a = operand a.node in
  let callee = function
    | Named r -> reference r
    | Construct c -> constructor c
    | Computed a -> atom a
  in
  let rec pattern = function
    | Wildcard -> "_"
    | Name b -> binding b
    | Constant (x, equal) ->
        literal x ^ supplied (List.map argument (Option.to_list equal))
    | Prefix (s, rest) -> Printf.sprintf "%S <> %s" s (pattern rest)
    | Cons (a, b) -> pattern a ^ " :: " ^ pattern b
    | List_pattern xs -> "[" ^ list pattern xs ^ "]"
    | Constructed (c, []) -> constructor c
    | Constructed (c, xs) -> constructor c ^ "(" ^ list pattern xs ^ ")"
  in
  let line indent fmt =
    Printf.ksprintf (fun s -> print_endline (indent ^ s)) fmt
  in
  let rec body indent finish path =
    let next = body indent finish and inside = indent ^ "  " in
    match path with
    | Bind (n, step, rest) ->
        operation indent (name n ^ " = ") step.node;
        next rest
    | Block (n, block, rest) ->
        line indent "%s = block : %s" (name n) (show block.typ);
        body inside "give" block.node;
        next rest
    | Finish step -> operation indent (finish ^ " ") step.node
    | Recur { callee; arguments; _ } ->
        line indent "recur %s(%s)" (reference callee) (list atom arguments)
    | Define (b, fn, rest) ->
        named indent b fn;
        next rest
    | Unpack (p, value, rest) ->
        line indent "%s = %s" (pattern p) (atom value);
        next rest
    | On_success { value; success; payload; next = rest } ->
        line indent "%s(%s) <- %s  (else %s failure)" (constructor success)
          (pattern payload) (atom value) finish;
        next rest
    | Assert { condition; next = rest; _ } ->
        line indent "assert %s" (atom condition);
        next rest
    | If (test, yes, no) ->
        line indent "if %s" (atom test);
        body inside finish yes;
        line indent "else";
        body inside finish no
    | Match (subject, branches) ->
        line indent "match %s" (atom subject);
        List.iter
          (fun (p, arm) ->
            line indent "| %s" (pattern p);
            body inside finish arm)
          branches
  and operation indent prefix op =
    let emit fmt = line (indent ^ prefix) fmt in
    match op with
    | Atom x -> emit "%s" (operand x)
    | Bind_evidence r -> emit "bind %s" (reference r)
    | Call call ->
        emit "%s(%s)%s" (callee call.target) (list atom call.arguments)
          (call_contract call)
    | Not a -> emit "not %s" (atom a)
    | Negate (a, kind) -> emit "- %s%s" (atom a) (supplied [ argument kind ])
    | Binary (op, a, b, selection) ->
        let args =
          match selection with
          | Direct -> []
          | Compare arg | Preserve arg -> [ arg ]
          | Divide (x, y) -> [ x; y ]
        in
        emit "%s %s %s%s" (atom a) (Ast.binary_op_symbol op) (atom b)
          (supplied (List.map argument args))
    | List xs -> emit "[%s]" (list atom xs)
    | Field (a, i) -> emit "%s.%d" (atom a) i
    | Update (c, a, changes) ->
        let field (i, value) = Printf.sprintf "%d = %s" i (atom value) in
        emit "%s(..%s, %s)" (constructor c) (atom a) (list field changes)
    | Lambda fn -> function_ indent (prefix ^ "fn") fn
    | Handle { initial; target; answers } ->
        (match initial with
        | None -> emit "handle"
        | Some (state, seed) ->
            emit "handle with %s = %s" (binding state) (atom seed));
        body (indent ^ "  ") "give" target.node;
        List.iter
          (fun (op, fn) -> function_ indent ("| " ^ reference op) fn)
          answers
  and function_ indent text fn =
    let param = function None -> "_" | Some b -> binding b in
    line indent "%s(%s)%s  captures %s" text (list param fn.params)
      (entry_contract fn.entry)
      (values (Liveness.captures live fn));
    body (indent ^ "  ") "return" fn.result.node
  and named indent b fn =
    let text = "fun " ^ binding b ^ supplied (List.map evidence b.parameters) in
    function_ indent text fn
  in
  match definition with
  | Function (b, fn) -> named "" b fn
  | Value (b, result) ->
      line "" "value %s%s" (binding b) (entry_contract (entry definition));
      body "  " "give" result.node

let () =
  let print, path, name =
    match Sys.argv with
    | [| _; path; name |] -> (inspect, path, name)
    | [| _; "--ordered"; path; name |] -> (ordered, path, name)
    | _ -> fail "usage: calls [--ordered] FILE NAME"
  in
  let file = check path in
  match
    List.find_opt
      (fun decl -> (Ast.decl_name decl).node = name)
      (file.functions @ file.values)
  with
  | Some decl -> print file decl
  | None -> fail ("no top-level definition named " ^ name ^ " in " ^ path)
