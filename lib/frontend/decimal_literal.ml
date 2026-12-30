type t = { negative : bool; digits : string; places : int }

let max_whole_digits = 900
let max_places = 1100

(* Stop accumulating before a large exponent can overflow or allocate a
   string of implied zeros. Beyond [limit] even moving every source digit
   across the point cannot bring a nonzero value back into range. *)
let exponent text start =
  let limit = String.length text + max_places + max_whole_digits in
  let rec magnitude i n =
    if i = String.length text || n >= limit then n
    else magnitude (i + 1) ((10 * n) + Char.code text.[i] - Char.code '0')
  in
  if text.[start] = '-' then -magnitude (start + 1) 0 else magnitude start 0

let read text =
  let point = String.index text '.' in
  let stop, shift =
    match String.index_opt text 'e' with
    | None -> (String.length text, 0)
    | Some e -> (e, exponent text (e + 1))
  in
  let digits =
    String.sub text 0 point ^ String.sub text (point + 1) (stop - point - 1)
  in
  let length = String.length digits in
  let rec first i =
    if i < length && digits.[i] = '0' then first (i + 1) else i
  in
  let rec last i = if digits.[i] = '0' then last (i - 1) else i in
  let start = first 0 in
  if start = length then Ok { negative = false; digits = "0"; places = 0 }
  else
    let stop = last (length - 1) + 1 in
    let point = point + shift in
    if stop - point > max_places then
      Error
        (Printf.sprintf "a Decimal can have at most %d places after the point"
           max_places)
    else if point - start > max_whole_digits then
      Error
        (Printf.sprintf "a Decimal can have at most %d digits before the point"
           max_whole_digits)
    else
      let digits =
        String.sub digits start (stop - start)
        ^ String.make (max 0 (point - stop)) '0'
      in
      Ok { negative = false; digits; places = max 0 (stop - point) }

let negate n =
  if n.digits = "0" then n else { n with negative = not n.negative }

let to_string { negative; digits; places } =
  let point = String.length digits - places in
  let magnitude =
    if places = 0 then digits ^ ".0"
    else if point <= 0 then "0." ^ String.make (-point) '0' ^ digits
    else String.sub digits 0 point ^ "." ^ String.sub digits point places
  in
  if negative then "-" ^ magnitude else magnitude
