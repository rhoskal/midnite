type span = { start : int; stop : int }
type position = { line : int; column : int }
type t = { filename : string; span : span; position : position }

let merge first last =
  { first with span = { start = first.span.start; stop = last.span.stop } }

let to_string location =
  Printf.sprintf "%s:%d:%d" location.filename location.position.line
    location.position.column
