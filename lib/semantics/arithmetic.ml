open Common
open Frontend
open Ast

type domain = Decimal | Rational | Wide
type expansion = { body : expr; operators : (expr * expr) list; depth : int }
type term = Value of expr | Checked of expr

let division_hint domain qualifier =
  match domain with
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
    | Unary (_, x) -> has_step x
    | _ -> false
  in
  let rec term (e : expr) =
    match e.node with
    | Binary (op, left, right) ->
        let fn = operation domain qualifier.node op in
        let left = operand left in
        let left =
          match left.node with
          | Int _ | Decimal _ | Var _ | QualifiedVar _ -> left
          | _ when op.node <> Pow && has_step right -> bind (Value left)
          | _ -> left
        in
        let arg =
          if op.node = Pow then Named (implicit op.location "exponent", right)
          else Positional (operand right)
        in
        Checked (call op.location e fn [ Positional left; arg ])
    | Unary ({ node = Negate; location }, x) ->
        Value (call location e "negate" [ Positional (operand x) ])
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
  { body; operators = !operators; depth }
