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

(* The runs of backticks in [lines], in order: the line each is on, by its
   place in the list, where it starts in that line and how long it is. *)
let backtick_runs (lines : string Ast.located list) =
  List.concat
    (List.mapi
       (fun index (line : string Ast.located) ->
         let text = line.node in
         let length = String.length text in
         let rec from offset =
           if offset >= length then []
           else if text.[offset] = '`' then
             let rec past stop =
               if stop < length && text.[stop] = '`' then past (stop + 1)
               else stop
             in
             let stop = past offset in
             (index, offset, stop - offset) :: from stop
           else from (offset + 1)
         in
         from 0)
       lines)

(* The code spans of [lines], each as where it opens and where it closes: a
   run of backticks opens one where a later run is as long, and the first
   such run closes it. A run that nothing closes is text. *)
let code_spans lines =
  let rec pair = function
    | [] -> []
    | (line, offset, length) :: rest -> (
        let rec closing = function
          | [] -> None
          | (line, offset, closes) :: after when closes = length ->
              Some ((line, offset), after)
          | _ :: after -> closing after
        in
        match closing rest with
        | Some (closed, after) -> ((line, offset), closed) :: pair after
        | None -> pair rest)
  in
  pair (backtick_runs lines)

let bare_type (lines : string Ast.located list) =
  let spans = code_spans lines in
  let in_a_span place =
    List.exists (fun (opens, closes) -> opens <= place && place <= closes) spans
  in
  let is_upper c = 'A' <= c && c <= 'Z' in
  let is_letter c = is_upper c || ('a' <= c && c <= 'z') in
  let is_name c = is_letter c || ('0' <= c && c <= '9') || c = '_' in
  let on_line index (line : string Ast.located) =
    let text = line.node in
    let length = String.length text in
    (* Where the name that starts at [start] ends: a capitalised name, with
       the modules in front of it. *)
    let rec name_stops stop =
      if stop < length && is_name text.[stop] then name_stops (stop + 1)
      else if stop + 1 < length && text.[stop] = '.' && is_upper text.[stop + 1]
      then name_stops (stop + 1)
      else stop
    in
    (* Where the type whose [<] is at [open_at] ends: after the [>] that
       closes it, or else where its word does. The [>] of an arrow closes
       nothing. *)
    let type_stops open_at =
      let rec closes depth index =
        if index >= length then None
        else
          match text.[index] with
          | '<' -> closes (depth + 1) (index + 1)
          | '>' when index > 0 && text.[index - 1] = '-' ->
              closes depth (index + 1)
          | '>' ->
              if depth = 1 then Some (index + 1)
              else closes (depth - 1) (index + 1)
          | _ -> closes depth (index + 1)
      in
      match closes 0 open_at with
      | Some stop -> stop
      | None ->
          let rec word index =
            if index < length && text.[index] <> ' ' then word (index + 1)
            else index
          in
          word open_at
    in
    let rec from start =
      if start >= length then None
      else if
        is_upper text.[start]
        && (start = 0
           || not (is_name text.[start - 1] || text.[start - 1] = '.'))
      then
        let stop = name_stops start in
        if
          stop + 1 < length
          && text.[stop] = '<'
          && (is_letter text.[stop + 1] || text.[stop + 1] = '(')
          && not (in_a_span (index, start))
        then (
          let stop = type_stops stop in
          (* A column is a character, and the text before the type can hold
             some that are longer than a byte. *)
          let characters = ref 0 in
          String.iteri
            (fun at c ->
              if at < start && Char.code c land 0xC0 <> 0x80 then
                incr characters)
            text;
          Some
            (Ast.mk
               {
                 line.location with
                 span =
                   {
                     start = line.location.span.start + start;
                     stop = line.location.span.start + stop;
                   };
                 position =
                   {
                     line.location.position with
                     column = line.location.position.column + !characters;
                   };
               }
               (String.sub text start (stop - start))))
        else from (max stop (start + 1))
      else from (start + 1)
    in
    from 0
  in
  let rec first index = function
    | [] -> None
    | line :: rest -> (
        match on_line index line with
        | Some found -> Some found
        | None -> first (index + 1) rest)
  in
  first 0 lines
