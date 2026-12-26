type t = { authority : string option; scope : string; name : string }

let valid_part s =
  s <> ""
  && s.[0] >= 'a'
  && s.[0] <= 'z'
  && String.for_all
       (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false)
       s

let of_string ?from text =
  let package authority scoped =
    match String.split_on_char '/' scoped with
    | [ scope; name ] when valid_part scope && valid_part name ->
        Some { authority; scope; name }
    | _ -> None
  in
  match String.split_on_char ':' text with
  | [ scoped ] -> package (Option.bind from (fun id -> id.authority)) scoped
  | [ authority; scoped ] when valid_part authority ->
      package (Some authority) scoped
  | _ -> None

let scoped id = id.scope ^ "/" ^ id.name

let to_string id =
  match id.authority with
  | None -> scoped id
  | Some authority -> authority ^ ":" ^ scoped id
