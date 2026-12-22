type related = { location : Location.t; message : string }

type t = {
  location : Location.t;
  message : string;
  related : related list;
  hint : string option;
}

exception Error of t

let related location message = { location; message }

let fail ?(related = []) ?hint location message =
  raise (Error { location; message; related; hint })

let catch f = try Ok (f ()) with Error diagnostic -> Result.Error diagnostic

let map_messages f { location; message; related; hint } =
  let map (r : related) = { r with message = f r.message } in
  {
    location;
    message = f message;
    related = List.map map related;
    hint = Option.map f hint;
  }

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

let underline source line (location : Location.t) =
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
  String.make (column - 1) ' ' ^ String.make width '^'

let render_with ?(label = "error") ~source { location; message; related; hint }
    =
  let buffer = Buffer.create 256 in
  let print fmt = Printf.bprintf buffer fmt in
  print "%s: %s: %s\n" (Location.to_string location) label message;
  let largest =
    List.fold_left
      (fun n (r : related) -> max n r.location.position.line)
      location.position.line related
  in
  let gutter = String.length (string_of_int largest) in
  let primary = source location.filename in
  let previous = ref (location.filename, 0) in
  let show (at : Location.t) label =
    let text =
      if at.filename = location.filename then primary else source at.filename
    in
    let file, number = !previous in
    previous := (at.filename, at.position.line);
    match text with
    | None -> Option.iter (print "\n%s: %s\n" (Location.to_string at)) label
    | Some source ->
        let line = line_at source at.span.start in
        if at.filename <> file || at.position.line <> number then begin
          print "\n";
          if at.filename <> file then print "%s:\n" (Location.to_string at);
          (* Tabs would throw off the underline, so show them as single spaces. *)
          let shown = String.map (fun c -> if c = '\t' then ' ' else c) line in
          print " %*d | %s\n" gutter at.position.line shown
        end;
        print " %*s | %s" gutter "" (underline source line at);
        Option.iter (print " %s") label;
        print "\n"
  in
  show location None;
  List.iter (fun (r : related) -> show r.location (Some r.message)) related;
  Option.iter (print "\nhint: %s\n") hint;
  Buffer.contents buffer

let render ?label ~source diagnostic =
  let lookup file =
    if file = diagnostic.location.filename then Some source else None
  in
  render_with ?label ~source:lookup diagnostic
