let width = 88
let overflow = width + 1
let add x y = min overflow (x + y)

(* When deciding whether to flatten a group, include the comma, closing
   parenthesis, arrow, etc. that must also fit before the next possible
   break. [prefix] is that much of the broken layout, [whole] says whether
   to look past it. Both measurements are constant time at a join. *)
type t = { shape : shape; flat : int; prefix : int; whole : bool }

and shape =
  | Empty
  | Text of { bytes : string; last : int }
  | Block of { align : bool; rows : string list }
  | Space
  | Lines of int
  | Join of t * t
  | Nest of int * t
  | Group of t
  | Choice of t * t
  | At_margin of int * t * t

let flat_width doc = doc.flat
let single shape n = { shape; flat = n; prefix = n; whole = true }
let empty = single Empty 0
let space = single Space 1
let lines n = { shape = Lines n; flat = overflow; prefix = 0; whole = false }

let text bytes =
  let rec measure i first column =
    if i = String.length bytes then
      let shape = Text { bytes; last = column } in
      match first with
      | None -> single shape (min overflow column)
      | Some prefix -> { shape; flat = overflow; prefix; whole = false }
    else if bytes.[i] = '\n' then
      let first = if first = None then Some (min overflow column) else first in
      measure (i + 1) first 0
    else
      let n = Uchar.utf_decode_length (String.get_utf_8_uchar bytes i) in
      measure (i + n) first (column + 1)
  in
  if bytes = "" then empty else measure 0 None 0

let block ~align rows =
  { shape = Block { align; rows }; flat = overflow; prefix = 0; whole = false }

let ( ^^ ) a b =
  match (a.shape, b.shape) with
  | Empty, _ -> b
  | _, Empty -> a
  | _ ->
      {
        shape = Join (a, b);
        flat = add a.flat b.flat;
        prefix = (if a.whole then add a.prefix b.prefix else a.prefix);
        whole = a.whole && b.whole;
      }

let trailing comment =
  let suffix = space ^^ text comment ^^ lines 1 in
  { suffix with prefix = 0 }

let nest n t =
  match t.shape with Empty -> t | _ -> { t with shape = Nest (n, t) }

let group t = { t with shape = Group t }

let choose ~flat ~broken =
  { broken with flat = flat.flat; shape = Choice (flat, broken) }

let at_margin required ~fits ~otherwise =
  { fits with shape = At_margin (required, fits, otherwise) }

let render ~newline doc =
  let out = Buffer.create 1024 in
  (* Defer whitespace until the next token. A line comment and a layout
     break may coincide, and a blank line never needs indentation. *)
  let column = ref 0 and pending = ref 0 and spaces = ref 0 in
  let position indent =
    if !pending > 0 || Buffer.length out = 0 then indent else !column + !spaces
  in
  let flush indent =
    let start = position indent in
    if Buffer.length out > 0 then
      for _ = 1 to !pending do
        Buffer.add_string out newline
      done;
    let count =
      if !pending > 0 || Buffer.length out = 0 then indent else !spaces
    in
    for _ = 1 to count do
      Buffer.add_char out ' '
    done;
    column := start;
    pending := 0;
    spaces := 0
  in
  let rec draw = function
    | [] -> ()
    | (d, indent, flat, suffix) :: rest -> (
        match d.shape with
        | Empty -> draw rest
        | Space ->
            incr spaces;
            draw rest
        | Lines n ->
            pending := max !pending n;
            draw rest
        | Text { bytes; last } ->
            flush indent;
            Buffer.add_string out bytes;
            column := if d.whole then !column + last else last;
            draw rest
        | Block { align; rows } ->
            let indent = if align then indent else 0 in
            flush indent;
            let between = "\n" ^ String.make indent ' ' in
            Buffer.add_string out (String.concat between rows);
            pending := 1;
            draw rest
        | Join (left, right) ->
            let after =
              if right.whole then add right.prefix suffix else right.prefix
            in
            draw
              ((left, indent, flat, after)
              :: (right, indent, flat, suffix)
              :: rest)
        | Nest (n, child) -> draw ((child, indent + n, flat, suffix) :: rest)
        | Choice (a, b) ->
            draw (((if flat then a else b), indent, flat, suffix) :: rest)
        | At_margin (required, a, b) ->
            let child = if indent + required <= width then a else b in
            draw ((child, indent, flat, suffix) :: rest)
        | Group child ->
            let fits = flat || position indent + d.flat + suffix <= width in
            draw ((child, indent, fits, suffix) :: rest))
  in
  draw [ (doc, 0, false, 0) ];
  if Buffer.length out > 0 then Buffer.add_string out newline;
  Buffer.contents out
