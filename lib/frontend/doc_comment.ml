type part =
  | Prose of string Ast.located list
  | Code of {
      fence : string Ast.located;
      info : string;
      lines : string Ast.located list;
      closed : bool;
    }

(* What makes a line open or close a code block: blanks, then three or more
   of one mark, a backtick or a [~], and then what the line says about the
   block. The result is the mark, how many of it there are, and that rest. A
   backtick in the rest means that the line is code between backticks, not a
   fence. *)
let fence_of text =
  let length = String.length text in
  let rec past_blanks index =
    if index < length && text.[index] = ' ' then past_blanks (index + 1)
    else index
  in
  let start = past_blanks 0 in
  if start < length && (text.[start] = '`' || text.[start] = '~') then
    let mark = text.[start] in
    let rec past_marks index =
      if index < length && text.[index] = mark then past_marks (index + 1)
      else index
    in
    let stop = past_marks start in
    let info = String.trim (String.sub text stop (length - stop)) in
    if stop - start >= 3 && not (mark = '`' && String.contains info '`') then
      Some (mark, stop - start, info)
    else None
  else None

let parts (doc : Ast.doc) =
  (* [prose] is the lines of prose since the last code block, the last one
     first. *)
  let flush prose parts =
    match prose with [] -> parts | _ -> Prose (List.rev prose) :: parts
  in
  let rec outside prose parts = function
    | [] -> List.rev (flush prose parts)
    | (line : string Ast.located) :: rest -> (
        match fence_of line.node with
        | Some (mark, count, info) ->
            inside (line, mark, count, info) [] (flush prose parts) rest
        | None -> outside (line :: prose) parts rest)
  and inside ((fence, mark, count, info) as opened) code parts = function
    | [] ->
        List.rev
          (Code { fence; info; lines = List.rev code; closed = false } :: parts)
    | (line : string Ast.located) :: rest -> (
        match fence_of line.node with
        | Some (closing, length, "") when closing = mark && length >= count ->
            outside []
              (Code { fence; info; lines = List.rev code; closed = true }
              :: parts)
              rest
        | _ -> inside opened (line :: code) parts rest)
  in
  outside [] [] doc.lines

let text (doc : Ast.doc) =
  String.concat "\n"
    (List.map (fun (line : string Ast.located) -> line.node) doc.lines)

let summary (doc : Ast.doc) =
  let rec first_paragraph = function
    | (line : string Ast.located) :: rest when line.node <> "" ->
        line.node :: first_paragraph rest
    | _ -> []
  in
  String.concat " " (first_paragraph doc.lines)

let tag (line : string Ast.located) =
  let text = line.node in
  let length = String.length text in
  let is_lower c = 'a' <= c && c <= 'z' in
  if length >= 2 && text.[0] = '@' && is_lower text.[1] then
    let rec stop index =
      if
        index < length
        && (is_lower text.[index]
           || ('0' <= text.[index] && text.[index] <= '9')
           || text.[index] = '_')
      then stop (index + 1)
      else index
    in
    let stop = stop 1 in
    Some
      ( String.sub text 0 stop,
        {
          line.location with
          span =
            {
              start = line.location.span.start;
              stop = line.location.span.start + stop;
            };
        } )
  else None
