type t = string

let places = 18
let min_value = "-170141183460469231731687303715884105728"
let max_value = "170141183460469231731687303715884105727"
let width = String.length max_value
let ticks n = n

let of_int n =
  if n = 0L then "0" else Int64.to_string n ^ String.make places '0'

let to_string n =
  let negative = n.[0] = '-' in
  let start = if negative then 1 else 0 in
  let size = String.length n - start in
  let digits =
    String.make (max 0 (places + 1 - size)) '0' ^ String.sub n start size
  in
  let point = String.length digits - places in
  let rec trim stop =
    if stop > point + 1 && digits.[stop - 1] = '0' then trim (stop - 1)
    else stop
  in
  (if negative then "-" else "")
  ^ String.sub digits 0 point ^ "."
  ^ String.sub digits point (trim (String.length digits) - point)

type error = Precision | Overflow | Min_magnitude

(* Cap the shift as soon as even moving the point past the entire input
   cannot bring the result into range. Never allocate based on its value. *)
let shift ~limit exponent =
  let negative = String.starts_with ~prefix:"-" exponent in
  let rec loop index n =
    if index = String.length exponent || n > limit then n
    else loop (index + 1) ((n * 10) + Char.code exponent.[index] - Char.code '0')
  in
  if negative then -loop 1 0 else loop 0 0

let literal ~mantissa ~exponent =
  let point = String.index mantissa '.' in
  let fraction = String.length mantissa - point - 1 in
  let digits =
    String.sub mantissa 0 point ^ String.sub mantissa (point + 1) fraction
  in
  let length = String.length digits in
  let rec skip i = if i < length && digits.[i] = '0' then skip (i + 1) else i in
  let first = skip 0 in
  if first = length then Ok "0"
  else
    let power = shift ~limit:(length + width) exponent in
    let size = point - first + places + power in
    if size < 1 then Error Precision
    else if size > width then Error Overflow
    else if skip (first + size) < length then Error Precision
    else
      let kept = min size (length - first) in
      let n = String.sub digits first kept ^ String.make (size - kept) '0' in
      if size < width || String.compare n max_value <= 0 then Ok n
      else if "-" ^ n = min_value then Error Min_magnitude
      else Error Overflow
