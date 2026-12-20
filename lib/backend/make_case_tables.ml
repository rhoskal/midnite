(* Keep consecutive characters with the same property together. When case
   pairs alternate, the same shift applies to every other character. Only
   skip over a character if it has no mapping of its own. *)
let runs ~alternating property =
  let ranges = ref [] in
  for code = 0 to Uchar.to_int Uchar.max do
    if Uchar.is_valid code then
      match property (Uchar.of_int code) with
      | None -> ()
      | Some value -> (
          match !ranges with
          | (first, last, step, previous) :: rest
            when previous = value
                 && (code = last + step
                    || (alternating && first = last && code = last + 2)) ->
              ranges := (first, code, code - last, value) :: rest
          | _ -> ranges := (code, code, 1, value) :: !ranges)
  done;
  List.rev !ranges

let escape code = Printf.sprintf "\\u{%x}" code

let mapping convert =
  let change char =
    match convert char with
    | `Self -> None
    | `Uchars [ other ] ->
        Some (`Shift (Uchar.to_int other - Uchar.to_int char))
    | `Uchars chars -> Some (`Expand chars)
  in
  let row (first, last, step, change) =
    let value =
      match change with
      | `Shift by -> string_of_int by
      | `Expand chars ->
          let escaped = List.map (fun c -> escape (Uchar.to_int c)) chars in
          "\"" ^ String.concat "" escaped ^ "\""
    in
    Printf.sprintf "[%d, %d, %d, %s]" first last step value
  in
  let rows = List.map row (runs ~alternating:true change) in
  "[\n  " ^ String.concat ",\n  " rows ^ "\n]"

(* Explicit scalar ranges, not JavaScript's version of Unicode properties. *)
let character_class has =
  let property char = if has char then Some () else None in
  let range (first, last, _, ()) =
    if first = last then escape first else escape first ^ "-" ^ escape last
  in
  let ranges = List.map range (runs ~alternating:false property) in
  "/[" ^ String.concat "" ranges ^ "]/u"

let () =
  if Uucp.unicode_version <> "18.0.0" then
    failwith
      "Midnite requires Unicode 18.0.0; install the pinned uucp with `just \
       install`";
  let write name data = Printf.printf "let %s = %S\n" name data in
  write "license" (In_channel.with_open_bin Sys.argv.(1) In_channel.input_all);
  write "upper" (mapping Uucp.Case.Map.to_upper);
  write "lower" (mapping Uucp.Case.Map.to_lower);
  write "cased" (character_class Uucp.Case.is_cased);
  write "case_ignorable" (character_class Uucp.Case.is_case_ignorable)
