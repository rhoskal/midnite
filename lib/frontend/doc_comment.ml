open Common

(* What makes a line open or close a code block: blanks, then three or more
   of one mark, a backtick or a [~], and then what the line says about the
   block. A backtick in the rest means that the line is code between
   backticks, not a fence. *)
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
      Some (start, mark, stop - start, info)
    else None
  else None

let is_lower c = 'a' <= c && c <= 'z'
let is_digit c = '0' <= c && c <= '9'

let starts_tag text =
  String.length text >= 2 && text.[0] = '@' && is_lower text.[1]

(* The tag name and its argument have separate locations. Everything before
   the argument is ASCII, so the same offset works for columns and bytes. *)
let tag (line : string Ast.located) =
  let text = line.node and at = line.location in
  let length = String.length text in
  let rec past index accepts =
    if index < length && accepts text.[index] then past (index + 1) accepts
    else index
  in
  let stop = past 1 (fun c -> is_lower c || is_digit c || c = '_') in
  let name = String.sub text 0 stop in
  let here = { at with span = { at.span with stop = at.span.start + stop } } in
  let start = past stop (fun c -> c = ' ' || c = '\t') in
  let argument =
    if start = length then here
    else
      {
        at with
        span = { at.span with start = at.span.start + start };
        position = { at.position with column = at.position.column + start };
      }
  in
  (name, here, String.sub text start (length - start), argument)

let version text =
  let number s =
    s <> "" && (s = "0" || s.[0] <> '0') && String.for_all is_digit s
  in
  match String.split_on_char '.' text with
  | [ major; minor; patch ] -> number major && number minor && number patch
  | _ -> false

let rec tags stability since = function
  | [] -> (stability, since)
  | { Ast.node = ""; _ } :: rest -> tags stability since rest
  | (line : string Ast.located) :: rest -> (
      if not (starts_tag line.node) then
        Diagnostics.fail line.location
          ~hint:"move the tags below all the text and examples"
          "only tags can follow the first tag of a doc comment";
      let name, here, value, argument = tag line in
      let once = function
        | None -> ()
        | Some (first : _ Ast.located) ->
            Diagnostics.fail here
              ~related:
                [
                  Diagnostics.related first.location
                    ("the first `" ^ name ^ "` is here");
                ]
              ~hint:"keep just one of them"
              ("this doc comment has two `" ^ name ^ "` tags")
      in
      match name with
      | "@stability" ->
          once stability;
          let status =
            match value with
            | "stable" -> Ast.Stable
            | "experimental" -> Experimental
            | _ ->
                Diagnostics.fail argument
                  ~hint:"write `@stability stable` or `@stability experimental`"
                  "`@stability` needs `stable` or `experimental`"
          in
          tags (Some (Ast.mk line.location status)) since rest
      | "@since" ->
          once since;
          if not (version value) then
            Diagnostics.fail argument
              ~hint:
                "write three numbers separated by dots, without leading zeros, \
                 as in `@since 0.1.0`"
              "`@since` needs a version number";
          tags stability (Some (Ast.mk line.location value)) rest
      | _ ->
          Diagnostics.fail here
            ~hint:
              "use `@stability` or `@since`; put backticks around a name that \
               is part of the text"
            ("`" ^ name ^ "` is not a doc comment tag"))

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

let parse ~location lines : Ast.doc =
  (* [prose] holds the lines since the last code block, last one first. *)
  let flush prose parts =
    match List.rev prose with
    | [] -> parts
    | lines ->
        Option.iter
          (fun (ty : string Ast.located) ->
            Diagnostics.fail ty.location
              ~hint:
                "Markdown takes a `<` and what follows it for HTML, which a \
                 page of the reference leaves out; put backticks around the \
                 type"
              (Printf.sprintf
                 "the type `%s` in this doc comment is not between backticks"
                 ty.node))
          (bare_type lines);
        Ast.Prose lines :: parts
  in
  let rec outside prose parts = function
    | [] ->
        {
          Ast.parts = List.rev (flush prose parts);
          stability = None;
          since = None;
          location;
        }
    | (line : string Ast.located) :: _ as tail when starts_tag line.node ->
        let prose = List.drop_while (fun l -> l.Ast.node = "") prose in
        let parts = List.rev (flush prose parts) in
        let stability, since = tags None None tail in
        if parts = [] then
          Diagnostics.fail line.location
            ~hint:
              "start with a sentence that sums up what the comment documents"
            "a doc comment needs text before its tags";
        { parts; stability; since; location }
    | line :: rest -> (
        match fence_of line.node with
        | Some opened -> inside line opened [] (flush prose parts) rest
        | None -> outside (line :: prose) parts rest)
  and inside fence ((indentation, mark, count, info) as opened) code parts =
    function
    | [] ->
        Diagnostics.fail fence.location
          ~hint:
            "a code block in a doc comment ends with a line of three backticks"
          "the code block that starts on this line is not closed"
    | (line : string Ast.located) :: rest -> (
        match fence_of line.node with
        | Some (_, closing, length, "") when closing = mark && length >= count
          ->
            let kind = if info = "" then Ast.Examples else Display info in
            let part =
              Ast.Code
                {
                  fence;
                  indentation;
                  kind;
                  lines = List.rev code;
                  closing = line;
                }
            in
            outside [] (part :: parts) rest
        | _ -> inside fence opened (line :: code) parts rest)
  in
  outside [] [] lines

let in_module ~module_doc (doc : Ast.doc) =
  match (doc.stability, module_doc) with
  | None, Some { Ast.stability = Some _ as stability; _ } ->
      { doc with stability }
  | _ -> doc

let text (doc : Ast.doc) =
  let lines = function
    | Ast.Prose lines -> lines
    | Code { fence; lines; closing; _ } -> (fence :: lines) @ [ closing ]
  in
  List.concat_map lines doc.parts
  |> List.map (fun (line : string Ast.located) -> line.node)
  |> String.concat "\n"

let summary (doc : Ast.doc) =
  let rec first_paragraph = function
    | (line : string Ast.located) :: rest when line.node <> "" ->
        line.node :: first_paragraph rest
    | _ -> []
  in
  match doc.parts with
  | Prose lines :: _ -> String.concat " " (first_paragraph lines)
  | _ -> ""
