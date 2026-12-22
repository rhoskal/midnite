type t = { location : Location.t; message : string; hint : string option }

exception Error of t

let fail ?hint location message = raise (Error { location; message; hint })
let catch f = try Ok (f ()) with Error diagnostic -> Result.Error diagnostic

(* The line of [source] that contains byte offset [offset], without its line
   terminator. *)
let line_at source offset =
  let length = String.length source in
  let offset = max 0 (min offset length) in
  let start =
    match String.rindex_from_opt source (offset - 1) '\n' with
    | Some index -> index + 1
    | None -> 0
  in
  let stop =
    match String.index_from_opt source offset '\n' with
    | Some index -> index
    | None -> length
  in
  let line = String.sub source start (stop - start) in
  if String.ends_with ~suffix:"\r" line then
    String.sub line 0 (String.length line - 1)
  else line

(* The number of characters in [text], which is UTF-8: every byte except the
   ones that continue a character. *)
let characters text =
  String.fold_left
    (fun count c -> if Char.code c land 0xC0 = 0x80 then count else count + 1)
    0 text

let render ?(label = "error") ~source diagnostic =
  let { location; message; hint } = diagnostic in
  let buffer = Buffer.create 256 in
  Printf.bprintf buffer "%s: %s: %s\n"
    (Location.to_string location)
    label message;

  let line = line_at source location.span.start in
  let column = location.position.column in
  (* Underline the part of the span that sits on its first line. A column is
     a character, so the underline is measured in characters too. *)
  let available = max 1 (characters line - column + 1) in
  let spanned =
    let start = max 0 (min location.span.start (String.length source)) in
    let stop = max start (min location.span.stop (String.length source)) in
    String.sub source start (stop - start)
  in
  let width = max 1 (min (characters spanned) available) in
  let gutter = string_of_int location.position.line in
  let padding = String.make (String.length gutter) ' ' in
  (* Tabs would throw off the underline, so show them as single spaces. *)
  let shown = String.map (fun c -> if c = '\t' then ' ' else c) line in
  Printf.bprintf buffer "\n %s | %s\n" gutter shown;
  Printf.bprintf buffer " %s | %s%s\n" padding
    (String.make (column - 1) ' ')
    (String.make width '^');

  Option.iter (fun hint -> Printf.bprintf buffer "\nhint: %s\n" hint) hint;
  Buffer.contents buffer
