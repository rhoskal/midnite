open Common

let table path = path ^ ".inc"
let separator = "\n"

let compose source = function
  | None -> source
  | Some generated -> source ^ separator ^ generated

let location ~path ~source =
  let length = String.length source in
  let first = length + String.length separator in
  let generated = table path in
  let lines =
    lazy (String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 1 source)
  in
  fun (at : Location.t) ->
    if at.span.start < first then
      (* A span can start in the module and continue into the table. *)
      let span = { at.span with stop = min length at.span.stop } in
      { at with filename = path; span }
    else
      {
        filename = generated;
        span = { start = at.span.start - first; stop = at.span.stop - first };
        position =
          { at.position with line = at.position.line - Lazy.force lines };
      }
