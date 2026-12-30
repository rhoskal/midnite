open Common
open Frontend
open Ast
module D = Document

let line = D.lines 1
let paragraph = D.lines 2
let section = D.lines 3
let soft = D.choose ~flat:D.space ~broken:line
let cut = D.choose ~flat:D.empty ~broken:line

(* Keep the two outer comment gaps out of the fit decision. A note above a
   function shouldn't split its signature. Joining two pieces brings the
   intervening comments inside the new group, where they force a break. *)
type piece = { before : D.t option; body : D.t; after : D.t option }

let or_empty = Option.value ~default:D.empty
let document p = D.(or_empty p.before ^^ p.body ^^ or_empty p.after)

let piece (item : Source.item) =
  let before =
    match item.leading with
    | [] -> None
    | notes ->
        let note acc (n : Source.note) =
          let gap = if n.blank then paragraph else line in
          let comment =
            match n.text with
            | Plain text -> D.text text
            | Docs { align; lines } -> D.block ~align lines
          in
          D.(acc ^^ gap ^^ comment)
        in
        let gap = if item.separated then paragraph else line in
        Some D.(List.fold_left note empty notes ^^ gap)
  in
  let after = Option.map D.trailing item.trailing in
  { before; body = D.text item.token.lexeme; after }

let join gap a b =
  let body =
    D.(a.body ^^ or_empty a.after ^^ gap ^^ or_empty b.before ^^ b.body)
  in
  { before = a.before; body; after = b.after }

(* Adjacent, spaced, a space that can break, and a required new line. *)
let ( ++ ) = join D.empty
let ( +^ ) = join D.space
let ( +/ ) = join soft
let ( +| ) = join line
let group p = { p with body = D.group p.body }

let nest n p =
  let shift = D.nest n in
  {
    before = Option.map shift p.before;
    body = shift p.body;
    after = Option.map shift p.after;
  }

let indent = nest 4
let rhs head value = group (head +/ indent value)

let concat gap = function
  | [] -> invalid_arg "empty sequence in layout"
  | first :: rest -> List.fold_left (join gap) first rest

(* Printing walks the AST, consuming tokens left to right. A spelling we
   didn't account for must not be skipped or silently reconstructed. *)
type cursor = { items : Source.item array; close : int array; mutable at : int }

let cursor items =
  let close = Array.make (Array.length items) (-1) in
  let stack = Stack.create () in
  Array.iteri
    (fun i (item : Source.item) ->
      match item.token.kind with
      | LParen -> Stack.push i stack
      | RParen -> close.(Stack.pop stack) <- i
      | _ -> ())
    items;
  { items; close; at = 0 }

let peek c = c.items.(c.at).token

let next c =
  let p = piece c.items.(c.at) in
  c.at <- c.at + 1;
  p

let take c text =
  let t = peek c in
  if t.lexeme <> text then
    failwith
      (Printf.sprintf "%s: expected %S, found %S"
         (Location.to_string t.location)
         text t.lexeme);
  next c

let through c (location : Location.t) =
  (* After ordering exports the token after [T(..)] can come from earlier
     in the file. Stop at the last token of the span itself. *)
  let rec go p =
    if c.items.(c.at - 1).token.location.span.stop >= location.span.stop then p
    else go (p ++ next c)
  in
  go (next c)

let qualified c (q : qualified) = through c q.name.location

let number c =
  if (peek c).kind = Minus then
    let minus = next c in
    minus ++ next c
  else next c

(* A parenthesis that encloses the entire span is grouping. The same token
   at the front of [(f)(x)] only encloses the callee. Each layer is kept. *)
let wrapped c (location : Location.t) =
  let last = c.close.(c.at) in
  last >= 0 && c.items.(last).token.location.span.stop = location.span.stop

let surrounded left inner right = join cut (join cut left (indent inner)) right

let parentheses c location print =
  let rec layer last =
    let left = take c "(" in
    let inner =
      if c.close.(c.at) = last - 1 then layer (last - 1) else print ()
    in
    let right = take c ")" in
    group (surrounded left inner right)
  in
  if wrapped c location then layer c.close.(c.at) else print ()

let separated c print first rest =
  let first = print first in
  let rest =
    List.map
      (fun x ->
        let comma = take c "," in
        let value = print x in
        (comma, value))
      rest
  in
  (first, rest)

let conventional (first, rest) =
  List.fold_left
    (fun prev (comma, x) ->
      (* A comment before the separator already ended the previous line. *)
      if prev.after <> None || comma.before <> None then prev ++ comma +^ x
      else prev ++ comma +/ x)
    first rest

let leading ?(separator = Fun.id) left (first, rest) right =
  let first_gap = D.choose ~flat:D.empty ~broken:D.space in
  let first = join first_gap left (nest 2 first) in
  let row prev (comma, x) = join cut prev (separator comma) +^ nest 2 x in
  join cut (List.fold_left row first rest) (separator right)

(* A comma with a trailing comment must stay on the preceding line. Use
   conventional separators for this group rather than crossing the comment. *)
let delimited ?(leading_commas = false) ?(fit_independently = true) c left right
    print items =
  let left = take c left in
  let close () =
    let p = take c right in
    { p with before = Option.map (D.nest 4) p.before }
  in
  match items with
  | [] -> left ++ close ()
  | first :: rest ->
      let ((first, rest) as items) = separated c print first rest in
      let right = close () in
      let layout =
        if
          leading_commas && left.after = None && first.before = None
          && List.for_all
               (fun (comma, x) -> comma.after = None && x.before = None)
               rest
        then leading left items right
        else surrounded left (conventional items) right
      in
      if fit_independently then group layout else layout

let parameters ?fit_independently c print xs =
  delimited ?fit_independently c "(" ")" print xs

(* A newline may be one we inserted ourselves. Deleting the item that made
   a list overflow should undo the wrap. *)
let brackets c print xs = delimited ~leading_commas:true c "[" "]" print xs

let applied c name print = function
  | [] -> name
  | xs -> name ++ delimited c "<" ">" print xs

let constructor c name print = function
  | [] -> name
  | xs -> name ++ parameters c print xs

let clause c keyword print = function
  | [] -> None
  | first :: rest ->
      let head = take c keyword in
      let items = conventional (separated c print first rest) in
      Some (rhs head items)

let requirement c = function
  | Group n | EffectVariable n -> through c n.location
  | QualifiedGroup q -> qualified c q

let uses_clause c uses = clause c "uses" (requirement c) uses

let rec typ c t =
  match t.node with
  | TypeVariable _ -> next c
  | TypeName (_, args) ->
      let name = next c in
      applied c name (typ c) args
  | TypeQualified (q, args) ->
      let name = qualified c q in
      applied c name (typ c) args
  | TypeFunction (params, uses, result) ->
      let ps = parameters c (typ c) params in
      let head =
        match uses_clause c uses with
        | None -> ps
        | Some uses -> group (ps +/ indent uses)
      in
      let head = head +^ take c "->" in
      rhs head (typ c result)

let annotation c name = function
  | None -> name
  | Some t ->
      let head = name +^ take c ":" in
      head +^ typ c t

let param c (p : param) =
  let name = through c p.name.location in
  annotation c name p.annotation

let constraint_name c = function
  | Constraint _ -> next c
  | QualifiedConstraint q -> qualified c q

let bound c = function
  | TypeConstraint { constraint_name = n; _ } ->
      let variable = next c in
      let start = variable +^ take c ":" in
      start +^ constraint_name c n
  | Fits { allowance; _ } ->
      let variable = next c in
      let start = variable +^ take c "fits" in
      start +^ parameters c (requirement c) allowance.node

let where_clause c bounds = clause c "where" (bound c) bounds

let signature c ~defined params uses result bounds =
  let keyword = take c "fun" in
  let head = keyword +^ next c in
  let arguments = parameters ~fit_independently:false c (param c) params in
  let uses = uses_clause c uses in
  let result =
    Option.map
      (fun t ->
        let colon = take c ":" in
        colon +^ typ c t)
      result
  in
  let bounds = where_clause c bounds in
  let clauses = List.filter_map Fun.id [ uses; result; bounds ] in
  let finish p = if defined then p +^ take c "=" else p in
  match List.rev clauses with
  | [] -> group (finish (head ++ arguments))
  | last :: others ->
      let clauses = List.rev (finish last :: others) in
      let tail = concat D.space clauses in
      (* Prefer breaking the parameters, unless even [) ... =] won't fit.
         In that case give the clauses their own, deeper indentation. *)
      let stacked =
        group (head ++ group arguments +/ nest 8 (concat soft clauses))
      in
      if params = [] then stacked
      else
        let split = group (head ++ arguments +^ tail) in
        let body =
          D.at_margin
            (D.flat_width tail.body + 2)
            ~fits:split.body ~otherwise:stacked.body
        in
        { split with body }

let rec pattern c (p : pattern) =
  parentheses c p.location (fun () ->
      match p.node with
      | PatternWildcard | PatternName _ | PatternString _ | PatternChar _ ->
          next c
      | PatternInt _ -> number c
      | PatternPrefix (_, rest) ->
          (* The tree holds the prefix text but not the literal's own span. *)
          let head =
            if (peek c).kind = LParen then
              parentheses c c.items.(c.close.(c.at)).token.location (fun () ->
                  next c)
            else next c
          in
          let op = take c "<>" in
          group (head +/ indent (op +^ pattern c rest))
      | PatternList items -> brackets c (pattern c) items
      | PatternCons (first, rest) ->
          let rec more prev (p : pattern) =
            let op = take c "::" in
            let append x = prev +/ indent (op +^ pattern c x) in
            match p.node with
            | PatternCons (head, tail) when not (wrapped c p.location) ->
                more (append head) tail
            | _ -> group (append p)
          in
          more (pattern c first) rest
      | PatternConstructor (_, args) ->
          let name = next c in
          constructor c name (part c) args
      | PatternQualified (q, args) ->
          let name = qualified c q in
          constructor c name (part c) args)

and part c = function
  | PatternPositional p -> pattern c p
  | PatternField (_, p) ->
      let name = next c in
      let head = name +^ take c "=" in
      rhs head (pattern c p)

let precedence = function
  | Or -> 1
  | And -> 2
  | Eq | NotEq | Lt | LtEq | Gt | GtEq -> 3
  | Cons | Append -> 4
  | Concat -> 5
  | Add | Sub | AddFloat64 | SubFloat64 -> 6
  | Mul | Slash | Div | Mod | MulFloat64 | DivFloat64 -> 7
  | Pow | PowFloat64 -> 8

let frame c opening condition closing =
  let opening = take c opening in
  let subject = condition () in
  group (opening +/ indent subject +/ take c closing)

let arms c head print branches =
  let branches = concat line (List.map print branches) in
  head +| branches +| take c "end"

let rec expr c (e : expr) =
  parentheses c e.location (fun () ->
      match e.node with
      | Int _ | Decimal _ | Float64 _ -> number c
      | Char _ | String _ | Var _ | Constructor _ -> next c
      | QualifiedVar q | QualifiedConstructor q -> qualified c q
      | List items -> brackets c (expr c) items
      | Arithmetic (qualifier, body) ->
          let qualifier = through c qualifier.location in
          let head = qualifier ++ take c "." in
          head ++ parameters c (expr c) [ body ]
      | Unary ({ node = op; _ }, x) ->
          let prefix = next c in
          join (if op = Not then D.space else D.empty) prefix (expr c x)
      | Binary (op, x, y) -> chain c op.node x y
      | Call (callee, arguments) -> call c callee arguments
      | Pipe { value; callee; arguments; call } ->
          pipe c value (callee, arguments, call)
      | Access (value, field) ->
          let value = expr c value in
          value ++ through c field.location
      | Update { constructor; from; changes } ->
          let name = expr c constructor in
          let item = function
            | Positional x when (peek c).kind = DotDot ->
                let dots = take c ".." in
                dots ++ expr c x
            | other -> argument c other
          in
          name ++ parameters c item (Positional from :: changes)
      | Lambda (ps, body) ->
          let start = take c "fn" in
          let head = start +^ parameters c (param c) ps in
          arrow c head body
      | Let (bindings, result) ->
          let start = take c "let" in
          let body = locals c bindings in
          let head = start +| indent body +| take c "in" in
          head +| expr c result
      | If (condition, yes, no) ->
          let head = frame c "if" (fun () -> expr c condition) "then" in
          let yes = head +| indent (expr c yes) in
          let alt = take c "else" in
          let otherwise =
            match no.node with
            | If _ when not (wrapped c no.location) -> alt +^ expr c no
            | _ -> alt +| indent (expr c no)
          in
          yes +| otherwise
      | Match { subject; branches; _ } ->
          let head = frame c "match" (fun () -> expr c subject) "with" in
          let arm (b : branch) =
            let bar = take c "|" in
            let head = bar +^ pattern c b.pattern in
            arrow c head b.body
          in
          arms c head arm branches
      | Handle { target; state; branches; _ } ->
          let head = frame c "handle" (fun () -> expr c target) "with" in
          let head =
            match state with
            | None -> head
            | Some (_, initial) ->
                let name = next c in
                let name = name +^ take c "=" in
                head +^ rhs name (expr c initial)
          in
          let arm b =
            let bar = take c "|" in
            let name = bar +^ expr c b.operation in
            let params = parameters c (fun _ -> next c) b.params in
            arrow c (name ++ params) b.answer
          in
          arms c head arm branches)

and arrow c head body =
  let head = head +^ take c "->" in
  rhs head (expr c body)

(* Traverse either associativity in source order without reassociating the
   tree. Only continuations at the same precedence share a margin. *)
and chain c op x y =
  let same other = precedence op = precedence other in
  let rec left (x : expr) rest =
    match x.node with
    | Binary ({ node = other; _ }, a, b)
      when same other && not (wrapped c x.location) ->
        left a ((other, b) :: rest)
    | _ -> (expr c x, rest)
  in
  let first, rest = left x [ (op, y) ] in
  let rec loop acc = function
    | [] -> group acc
    | (op, (operand : expr)) :: rest ->
        let mark = take c (binary_op_symbol op) in
        let x, rest =
          match operand.node with
          | Binary ({ node = other; _ }, a, b)
            when same other && not (wrapped c operand.location) ->
              (a, (other, b) :: rest)
          | _ -> (operand, rest)
        in
        let part = mark +^ expr c x in
        loop (acc +/ indent part) rest
  in
  loop first rest

and pipe c value stage =
  let rec collect (value : expr) stages =
    match value.node with
    | Pipe { value = input; callee; arguments; call }
      when not (wrapped c value.location) ->
        collect input ((callee, arguments, call) :: stages)
    | _ -> (expr c value, stages)
  in
  let first, stages = collect value [ stage ] in
  List.fold_left
    (fun prev (callee, args, location) ->
      let mark = take c "|>" in
      let step = parentheses c location (fun () -> call c callee args) in
      prev +| mark +^ step)
    first stages

and call c callee args =
  let head = expr c callee in
  head ++ parameters c (argument c) args

and argument c = function
  | Positional value -> expr c value
  | Field (name, value) | Named (name, value) ->
      let label = through c name.location in
      if value.location.span = name.location.span then label
      else
        let head = label +^ take c "=" in
        rhs head (expr c value)

and locals c = function
  | [] -> invalid_arg "empty let block"
  | first :: rest ->
      let is_fun = function
        | Declared { node = Function _; _ } -> true
        | _ -> false
      in
      let append (previous, block) binding =
        let gap =
          if is_fun previous || is_fun binding then paragraph else line
        in
        (binding, join gap block (local c binding))
      in
      snd (List.fold_left append (first, local c first) rest)

and local c = function
  | Declared d -> declaration c d
  | TakenApart { pattern = p; body } ->
      let lhs = pattern c p in
      let head = lhs +^ take c "=" in
      rhs head (expr c body)
  | Fallible { pattern = p; arrow; body } ->
      let lhs = pattern c p in
      let head = lhs +^ through c arrow in
      rhs head (expr c body)

and declaration c d =
  match d.node with
  | Value { annotation = t; body; _ } ->
      let name = next c in
      let lhs = annotation c name t in
      let head = lhs +^ take c "=" in
      rhs head (expr c body)
  | Function { params; uses; return_type; constraints; body; _ } ->
      let head =
        signature c ~defined:true params uses return_type constraints
      in
      head +| indent (expr c body)

let field c (f : field_decl) =
  match f.name with
  | None -> typ c f.field_type
  | Some _ ->
      let name = next c in
      annotation c name (Some f.field_type)

let type_decl c (ty : type_decl) =
  if ty.constructors = [] then
    let foreign = take c "foreign" in
    let keyword = take c "type" in
    foreign +^ keyword +^ next c
  else
    let keyword = take c "type" in
    let name = keyword +^ next c in
    let lhs = applied c name (fun _ -> next c) ty.params in
    let head = lhs +^ take c "=" in
    let alternative (alt : constructor_decl) =
      let name = next c in
      constructor c name (field c) alt.fields
    in
    match ty.constructors with
    | [ only ] -> rhs head (alternative only)
    | many ->
        let row alt =
          let bar = take c "|" in
          bar +^ alternative alt
        in
        head +| indent (concat line (List.map row many))

let operation c (op : operation) =
  signature c ~defined:false op.params [] (Some op.return_type) []

let foreign c (f : foreign_decl) =
  let foreign = take c "foreign" in
  foreign
  +^ signature c ~defined:false f.params f.uses (Some f.return_type)
       f.constraints

let signatures c name operations =
  let head = name +^ take c "=" in
  let body = concat paragraph (List.map (operation c) operations) in
  head +| indent body +| take c "end"

let effect_decl c (e : effect_decl) =
  match e.operations with
  | [] ->
      let foreign = take c "foreign" in
      let kind = take c "effect" in
      foreign +^ kind +^ next c
  | ops ->
      let kind = take c "effect" in
      let name = kind +^ next c in
      signatures c name ops

let capability c (cap : capability) =
  let keyword = take c "constraint" in
  let name = keyword +^ next c in
  let name = applied c name (fun _ -> next c) [ cap.parameter ] in
  signatures c name [ cap.member ]

let implementation c (impl : implementation) =
  let keyword = take c "implement" in
  let name = keyword +^ constraint_name c impl.capability in
  let head = name +^ take c "for" in
  let target = head +^ typ c impl.target in
  let lhs =
    match where_clause c impl.constraints with
    | None -> target
    | Some where -> group (target +/ nest 8 where)
  in
  match impl.provider with
  | None -> lhs
  | Some _ ->
      let head = lhs +^ take c "=" in
      rhs head (next c)

let exposing c ~header start = function
  | [] -> start
  | first :: rest as names ->
      let head = start +^ take c "exposing" in
      let exposed = function
        | ExposedValue _ -> next c
        | ExposedUpper { location; _ } -> through c location
      in
      if header then
        (* A note before a separator finishes the preceding export. A comment
           on a leading comma introduces the next one. *)
        let separator p = { p with before = Option.map (D.nest 2) p.before } in
        let left = take c "(" in
        let items = separated c exposed first rest in
        head +| indent (leading ~separator left items (take c ")"))
      else
        let names =
          delimited ~leading_commas:true ~fit_independently:false c "(" ")"
            exposed names
        in
        group (head +/ indent names)

let header c (h : header) =
  let keyword = take c "module" in
  let name = keyword +^ through c h.module_name.location in
  exposing c ~header:true name h.exposing

let import c (i : import) =
  let keyword = take c "import" in
  let name = keyword +^ through c i.module_name.location in
  let head =
    match i.alias with
    | None -> name
    | Some _ ->
        let keyword = take c "as" in
        name +^ keyword +^ next c
  in
  exposing c ~header:false head i.exposing

(* The parser preserves order within each kind of declaration. Merge those
   sorted runs rather than printing unrelated definitions together. *)
let definitions c (p : program) =
  let add print location xs acc =
    let at x = ((location x : Location.t).span.start, fun () -> print c x) in
    List.merge (fun (i, _) (j, _) -> Int.compare i j) (List.map at xs) acc
  in
  []
  |> add type_decl (fun t -> t.location) p.types
  |> add effect_decl (fun e -> e.location) p.effects
  |> add capability (fun x -> x.location) p.capabilities
  |> add implementation (fun x -> x.location) p.implementations
  |> add foreign (fun x -> x.location) p.foreign
  |> add declaration (fun d -> d.location) p.declarations

let print (source : Source.t) =
  let c = cursor source.items and p = source.program in
  let append gap prev piece =
    match prev with
    | None -> Some piece
    | Some prev -> Some (join gap prev piece)
  in
  let top = Option.map (header c) p.header in
  let imports =
    List.fold_left
      (fun prev i ->
        let first = c.items.(c.at) in
        let gap =
          if first.leading = [] && first.separated then paragraph else line
        in
        append gap prev (import c i))
      None p.imports
  in
  let top =
    match imports with None -> top | Some xs -> append paragraph top xs
  in
  let page =
    List.fold_left
      (fun prev (_, print) -> append section prev (print ()))
      top (definitions c p)
  in
  let eof = take c "" in
  let all = match page with None -> eof | Some page -> page ++ eof in
  D.render ~newline:source.newline (document all)
