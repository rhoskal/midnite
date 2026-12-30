open Common
open Frontend
open Ast

type domain = Integer | Decimal | Rational | Wide

type expansion = {
  body : expr;
  operators : (expr * expr) list;
  depth : int;
  int_formula : (string * expr) option;
}

type term = Value of expr | Checked of expr

let division_hint domain qualifier =
  match domain with
  | Integer ->
      Printf.sprintf "use `%s.(x div y)` to divide and round down" qualifier
  | Rational -> Printf.sprintf "use `/` in `%s.(…)`" qualifier
  | Decimal | Wide ->
      let places = if domain = Decimal then "~places = n, " else "" in
      Printf.sprintf
        "choose a rounding rule with `%s.divide(x, y, %s~rounding = mode)`"
        qualifier places

let operation domain qualifier (op : binary_op located) =
  match op.node with
  | Add -> "add"
  | Sub -> "subtract"
  | Mul -> "multiply"
  | Pow -> "power"
  | (Div | Mod) when domain = Integer -> binary_op_symbol op.node
  | Slash when domain = Integer ->
      Diagnostics.fail op.location
        ~hint:(division_hint domain qualifier)
        "`/` isn't integer division"
  | Slash when domain = Rational -> "divide"
  | Slash ->
      Diagnostics.fail op.location
        ~hint:(division_hint domain qualifier)
        "`/` can't choose how to round this division"
  | AddFloat64 | SubFloat64 | MulFloat64 | DivFloat64 | PowFloat64 ->
      let symbol = binary_op_symbol op.node in
      let hint =
        if op.node = DivFloat64 then division_hint domain qualifier
        else Printf.sprintf "use `%c` in `%s.(…)`" symbol.[0] qualifier
      in
      Diagnostics.fail op.location ~hint
        (Printf.sprintf "`%s` works only on Float64 values" symbol)
  | Div | Mod ->
      Diagnostics.fail op.location
        ~hint:"use `div` and `mod` on Ints outside the formula"
        (Printf.sprintf "`%s` works only on Ints" (binary_op_symbol op.node))
  | _ ->
      Diagnostics.fail op.location ~hint:"put the operator outside the formula"
        (Printf.sprintf "`%s` is not an arithmetic operator in `%s.(…)`"
           (binary_op_symbol op.node) qualifier)

(* In [Int.(read() + cap(w * h))], extracting the product alone would
   put it before read(). Point out earlier work in the source formula. *)
let rec earlier (at : Location.t) (e : expr) =
  match e.node with
  | Binary (_, left, right) when right.location.span.start <= at.span.start -> (
      match left.node with
      | Var _ | QualifiedVar _ | Int _ -> earlier at right
      | _ ->
          [
            Diagnostics.related left.location
              "keep this operand before the separate calculation";
          ])
  | Binary (_, left, _) -> earlier at left
  | Unary (_, x) -> earlier at x
  | _ -> []

(* Every qualified operator is now a call. Only ordinary operators remain.
   A nested formula gets its own expansion and inherits the check, not the
   operations or the error type. Check after inference for better diagnostics. *)
let require_connected (qualifier, source) body =
  let outside ~callback at op example =
    let checked = Printf.sprintf "%s.(%s)" qualifier example in
    let hint =
      if callback then
        Printf.sprintf
          "handle the Result of `%s` in the callback, or define the callback \
           outside `%s.(…)` for ordinary arithmetic"
          checked qualifier
      else
        Printf.sprintf
          "bind `Ok(value) <- %s` where this runs, keeping earlier work and \
           branches in place; for ordinary arithmetic, name the result outside \
           the formula"
          checked
    in
    Diagnostics.fail at ~hint ~related:(earlier at source)
      (Printf.sprintf "this `%s` would use ordinary arithmetic inside `%s.(…)`"
         op qualifier)
  in
  let rec visit ~callback (e : expr) =
    match e.node with
    | Arithmetic _ -> ()
    | Lambda (_, body) -> visit ~callback:true body
    (* [-1] is a signed literal. [-(-9223372036854775808)] is not. *)
    | Unary ({ node = Negate; _ }, { node = Int n; _ }) when n >= 0L -> ()
    | Unary ({ node = Negate; location }, _) ->
        outside ~callback location "-" "-x"
    | Binary
        ({ node = (Add | Sub | Mul | Div | Mod | Pow) as op; location }, _, _)
      ->
        let symbol = binary_op_symbol op in
        outside ~callback location symbol ("x " ^ symbol ^ " y")
    | _ -> List.iter (visit ~callback) (children e)
  in
  visit ~callback:false body

let check_closed expansion =
  Option.iter
    (fun formula -> require_connected formula expansion.body)
    expansion.int_formula

(* A binding, Ok or argument label that the programmer didn't write takes
   no space in the source. Operators themselves refer to the functions. *)
let implicit (at : Location.t) name =
  mk { at with span = { start = at.span.start; stop = at.span.start } } name

let expand ~enclosing domain (qualifier : string located) (formula : expr) =
  let depth =
    match enclosing with None -> 0 | Some outer -> outer.depth + 1
  in
  let operators = ref [] in
  let call at (source : expr) name args =
    let name = if domain = Integer then "checked_" ^ name else name in
    let callee = mk at (QualifiedVar { qualifier; name = mk at name }) in
    operators := (callee, source) :: !operators;
    mk source.location (Call (callee, args))
  in
  let steps = ref [] and next = ref 0 in
  let bind term =
    let body = match term with Value e | Checked e -> e in
    let at = body.location in
    (* [$] cannot occur in an identifier. Distinguish enclosing formulas,
       but don't let whitespace or comments affect the generated code. *)
    incr next;
    let name = implicit at (Printf.sprintf "$math%d_%d" depth !next) in
    let payload = mk at (PatternName name) in
    let step =
      match term with
      | Value _ -> TakenApart { pattern = payload; body }
      | Checked _ ->
          let pattern =
            mk at
              (PatternConstructor
                 (implicit at "Ok", [ PatternPositional payload ]))
          in
          Fallible { pattern; arrow = at; body }
    in
    steps := step :: !steps;
    mk at (Var name)
  in
  (* The right operand of a binary operator can add steps before the call.
     In [read() + a * b], save [read()] BEFORE attempting the product.
     Literal and variable reads need no temporary. *)
  let rec has_step (e : expr) =
    match e.node with
    | Binary _ -> true
    | Unary ({ node = Negate; _ }, x) -> domain = Integer || has_step x
    | _ -> false
  in
  let rec term (e : expr) =
    match e.node with
    | Binary (op, left, right) ->
        let fn = operation domain qualifier.node op in
        (* Both sides of an Int power are checked. For the other domains
           the exponent is an ordinary Int expression, not a formula. *)
        let connected = op.node <> Pow || domain = Integer in
        let left = operand left in
        let left =
          match left.node with
          | Int _ | Decimal _ | Var _ | QualifiedVar _ -> left
          | _ when connected && has_step right -> bind (Value left)
          | _ -> left
        in
        let right = if connected then operand right else right in
        let arg =
          if op.node = Pow then Named (implicit op.location "exponent", right)
          else Positional right
        in
        Checked (call op.location e fn [ Positional left; arg ])
    | Unary ({ node = Negate; location }, x) ->
        let negation = call location e "negate" [ Positional (operand x) ] in
        if domain = Integer then Checked negation else Value negation
    | Unary ({ node = NegateFloat64; location }, _) ->
        Diagnostics.fail location
          ~hint:
            (Printf.sprintf "use `-x` with an exact operand in `%s.(…)`"
               qualifier.node)
          "this minus negates a Float64"
    | _ -> Value e
  and operand e =
    match term e with Value x -> x | Checked _ as step -> bind step
  in
  let answer =
    match term formula with
    | Checked e -> e
    | Value e ->
        let ok = implicit e.location "Ok" in
        mk e.location (Call (mk ok.location (Constructor ok), [ Positional e ]))
  in
  let body =
    match !steps with
    | [] -> answer
    | steps -> mk formula.location (Let (List.rev steps, answer))
  in
  let int_formula =
    if domain = Integer then Some (qualifier.node, formula)
    else Option.bind enclosing (fun outer -> outer.int_formula)
  in
  { body; operators = !operators; depth; int_formula }
