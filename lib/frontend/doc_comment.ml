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

(* Take a tag name or version, both ASCII. If nothing follows it, point a
   missing-argument diagnostic at the word that needs the argument. *)
let first_word (line : string Ast.located) =
  let text = line.node and at = line.location in
  let length = String.length text in
  let rec past index accepts =
    if index < length && accepts text.[index] then past (index + 1) accepts
    else index
  in
  let blank c = c = ' ' || c = '\t' in
  let stop = past 0 (fun c -> not (blank c)) in
  let here =
    if stop = 0 then at
    else { at with span = { at.span with stop = at.span.start + stop } }
  in
  let start = past stop blank in
  let argument =
    if start = length then here
    else
      {
        at with
        span = { at.span with start = at.span.start + start };
        position = { at.position with column = at.position.column + start };
      }
  in
  ( Ast.mk here (String.sub text 0 stop),
    Ast.mk argument (String.sub text start (length - start)) )

let version text =
  let number s =
    s <> "" && (s = "0" || s.[0] <> '0') && String.for_all is_digit s
  in
  match String.split_on_char '.' text with
  | [ major; minor; patch ] -> number major && number minor && number patch
  | _ -> false

(* Version components have no leading zeros and needn't fit a machine int. *)
let compare_versions a b =
  let number x y =
    match Int.compare (String.length x) (String.length y) with
    | 0 -> String.compare x y
    | order -> order
  in
  List.compare number (String.split_on_char '.' a) (String.split_on_char '.' b)

let check_history (doc : Ast.doc) =
  match (doc.since, doc.deprecated) with
  | Some first, Some notice
    when compare_versions notice.node.version first.node < 0 ->
      Diagnostics.fail notice.location
        ~related:
          [
            Diagnostics.related first.location
              "this is when the name was introduced";
          ]
        ~hint:"give the same version as `@since` or a later one"
        "a name can't be deprecated before it was introduced"
  | _ -> doc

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

let check_prose lines =
  Option.iter
    (fun (ty : string Ast.located) ->
      Diagnostics.fail ty.location
        ~hint:
          "Markdown takes a `<` and what follows it for HTML, which a page of \
           the reference leaves out; put backticks around the type"
        (Printf.sprintf
           "the type `%s` in this doc comment is not between backticks" ty.node))
    (bare_type lines)

let add_tag ~on (doc : Ast.doc) (line : string Ast.located) =
  if line.node = "" then doc
  else begin
    if not (starts_tag line.node) then
      Diagnostics.fail line.location
        ~hint:"move the tags below all the text and examples"
        "only tags can follow the first tag of a doc comment";
    let name, argument = first_word line in
    let once = function
      | None -> ()
      | Some (first : _ Ast.located) ->
          Diagnostics.fail name.location
            ~related:
              [
                Diagnostics.related first.location
                  ("the first `" ^ name.node ^ "` is here");
              ]
            ~hint:"keep just one of them"
            ("this doc comment has two `" ^ name.node ^ "` tags")
    in
    match name.node with
    | "@stability" when on = `Module ->
        Diagnostics.fail name.location
          ~hint:
            "put this tag in the doc comment of each declaration it describes"
          "`@stability` belongs on a declaration, not a module"
    | "@stability" ->
        once doc.stability;
        let status =
          match argument.node with
          | "stable" -> Ast.Stable
          | "experimental" -> Experimental
          | _ ->
              Diagnostics.fail argument.location
                ~hint:"write `@stability stable` or `@stability experimental`"
                "`@stability` needs `stable` or `experimental`"
        in
        { doc with stability = Some (Ast.mk line.location status) }
    | "@since" ->
        once doc.since;
        if not (version argument.node) then
          Diagnostics.fail argument.location
            ~hint:
              "write three numbers separated by dots, without leading zeros, \
               as in `@since 0.1.0`"
            "`@since` needs a version number";
        { doc with since = Some (Ast.mk line.location argument.node) }
    | "@deprecated" ->
        once doc.deprecated;
        let release, message = first_word argument in
        if not (version release.node) then
          Diagnostics.fail release.location
            ~hint:
              "write the version first, as in `@deprecated 1.2.0 Use \
               Scale.double instead.`"
            "`@deprecated` needs a version number";
        if message.node = "" then
          Diagnostics.fail name.location
            ~hint:"say what to use instead or why there is no replacement"
            "`@deprecated` needs a message after the version";
        check_prose [ message ];
        let notice =
          Ast.mk line.location
            { Ast.version = release.node; message = message.node }
        in
        { doc with deprecated = Some notice }
    | _ ->
        let tags =
          match on with
          | `Module -> "`@since` or `@deprecated`"
          | `Declaration -> "`@stability`, `@since` or `@deprecated`"
        in
        Diagnostics.fail name.location
          ~hint:
            ("use " ^ tags
           ^ "; put backticks around a name that is part of the text")
          ("`" ^ name.node ^ "` is not a doc comment tag")
  end

let parse ~on ~location lines : Ast.doc =
  (* [prose] holds the lines since the last code block, last one first. *)
  let flush prose parts =
    match List.rev prose with
    | [] -> parts
    | lines ->
        check_prose lines;
        Ast.Prose lines :: parts
  in
  let body prose parts =
    {
      Ast.parts = List.rev (flush prose parts);
      stability = None;
      since = None;
      deprecated = None;
      location;
    }
  in
  let rec outside prose parts = function
    | [] -> body prose parts
    | (line : string Ast.located) :: _ as tail when starts_tag line.node ->
        let prose = List.drop_while (fun l -> l.Ast.node = "") prose in
        let doc = List.fold_left (add_tag ~on) (body prose parts) tail in
        if doc.parts = [] then
          Diagnostics.fail line.location
            ~hint:
              "start with a sentence that sums up what the comment documents"
            "a doc comment needs text before its tags";
        check_history doc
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
