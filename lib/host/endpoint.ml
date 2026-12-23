(* [parse] is the only way in; equality of spellings is equality of endpoints. *)
type t = string
type error = Invalid | Denied

let decimal ~max text =
  match int_of_string_opt text with
  | Some n when n >= 0 && n <= max && string_of_int n = text -> Some n
  | _ -> None

let parse text =
  let valid address port =
    let octet = decimal ~max:255 in
    match
      ( List.map octet (String.split_on_char '.' address),
        decimal ~max:65535 port )
    with
    | [ Some first; Some _; Some _; Some _ ], Some n ->
        first > 0 && first < 224 && (n > 0 || address = "127.0.0.1")
    | _ -> false
  in
  if String.length text > String.length "255.255.255.255:65535" then None
  else
    match String.split_on_char ':' text with
    | [ address; port ] when valid address port -> Some text
    | _ -> None

let to_string endpoint = endpoint

let authorize grants request =
  match parse request with
  | None -> Error Invalid
  | Some endpoint when List.mem endpoint grants -> Ok endpoint
  | Some _ -> Error Denied
