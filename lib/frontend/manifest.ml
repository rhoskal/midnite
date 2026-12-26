open Common

type t = { key : Location.t; at : Location.t; value : value }

and value =
  | Table of (string * t) list
  | Array of t list
  | Text of string
  | Other

(* Otoml positions are one-based byte columns. Midnite columns count Unicode
   characters, while spans and editor mappings use the original byte offsets. *)
let advance text (line, column) start stop =
  let rec loop i line column =
    if i >= stop then (line, column)
    else if text.[i] = '\n' then loop (i + 1) (line + 1) 1
    else
      loop
        (i + Uchar.utf_decode_length (String.get_utf_8_uchar text i))
        line (column + 1)
  in
  loop start line column

let location filename (line, column) start stop =
  Location.{ filename; position = { line; column }; span = { start; stop } }

let syntax_at filename text (line, byte) =
  let length = String.length text in
  let rec seek start n =
    let last =
      Option.value ~default:length (String.index_from_opt text start '\n')
    in
    if n < line && last < length then seek (last + 1) (n + 1)
    else
      let start_byte = min last (start + max 0 (byte - 1)) in
      let stop =
        if start_byte = last || text.[start_byte] = '\r' then start_byte
        else
          start_byte
          + Uchar.utf_decode_length (String.get_utf_8_uchar text start_byte)
      in
      location filename (advance text (n, 1) start start_byte) start_byte stop
  in
  seek 0 1

(* The parser discards spans. Keep quoted strings intact, skipping comments,
   so e.g. a module in a comment or a different dependency can't steal the
   location. This scan never supplies a key or value to the resolver. *)
let tokens filename text =
  let len = String.length text in
  let punct = function
    | '[' | ']' | '{' | '}' | ',' | '=' | '.' -> true
    | _ -> false
  in
  let rec bare i =
    if i = len || punct text.[i] then i
    else
      match text.[i] with
      | ' ' | '\t' | '\n' | '\r' | '#' | '\'' | '"' -> i
      | _ -> bare (i + 1)
  in
  let quoted i quote =
    let rec run j = if j < len && text.[j] = quote then run (j + 1) else j in
    let width = if run i - i >= 3 then 3 else 1 in
    let rec stop j =
      if j >= len then len
      else if text.[j] = '\\' && quote = '"' then stop (j + 2)
      else if text.[j] <> quote then stop (j + 1)
      else if width = 1 then j + 1
      else
        let k = run j in
        if k - j >= width then k else stop k
    in
    stop (i + width)
  in
  let rec loop i position acc =
    if i = len then List.rev acc
    else
      let next j acc = loop j (advance text position i j) acc in
      match text.[i] with
      | ' ' | '\t' | '\r' | '\n' -> next (i + 1) acc
      | '#' ->
          next
            (Option.value ~default:len (String.index_from_opt text i '\n'))
            acc
      | c ->
          let j =
            match c with
            | '\'' | '"' -> quoted i c
            | _ when punct c -> i + 1
            | _ -> bare (i + 1)
          in
          next j
            ((String.sub text i (j - i), location filename position i j) :: acc)
  in
  loop 0 (1, 1) []

let key_text raw =
  match raw.[0] with
  | ('\'' | '"') when String.contains raw '\\' -> (
      match Otoml.Parser.from_string_result ("key = " ^ raw) with
      | Ok (TomlTable [ (_, TomlString s) ]) -> s
      | _ -> raw)
  | ('\'' | '"') when String.length raw >= 2 ->
      String.sub raw 1 (String.length raw - 2)
  | _ -> raw

(* Index one field or array position at a time. Hashing entire reversed paths
   puts all sufficiently nested [0][0]... paths in the same bucket, with a
   long common prefix to compare on every lookup. *)
module Fields = Map.Make (String)

type site = {
  mutable field : Location.t;
  mutable value_at : Location.t option;
  mutable children : site Fields.t;
}

let site field = { field; value_at = None; children = Fields.empty }

let child parent name fallback =
  match Fields.find_opt name parent.children with
  | Some here -> here
  | None ->
      let here = site fallback in
      parent.children <- Fields.add name here parent.children;
      here

let index start tokens =
  let root = site start and duplicate = ref None in
  let note here key at =
    if Option.is_some here.value_at && !duplicate = None then
      duplicate := Some key;
    here.field <- key;
    here.value_at <- Some at
  in
  let rec path parent (raw, at) rest =
    let here = child parent (key_text raw) at in
    match rest with
    | (".", _) :: next :: more -> path here next more
    | _ -> (here, at, rest)
  in
  let rec fields parent = function
    | [] -> []
    | ("}", _) :: rest -> rest
    | (("," | "]"), _) :: rest -> fields parent rest
    | ("[", _) :: (("[", _) :: _ as rest) -> fields parent rest
    | ("[", _) :: first :: rest ->
        let section, key, rest = path root first rest in
        note section key key;
        fields section rest
    | first :: rest -> (
        match path parent first rest with
        | here, key, ("=", _) :: rest -> fields parent (value here key rest)
        | _, _, rest -> fields parent rest)
  and value here key = function
    | [] -> []
    | (raw, at) :: rest -> (
        note here key at;
        match raw with
        | "{" -> fields here rest
        | "[" -> items here 0 rest
        | _ -> rest)
  and items parent i = function
    | [] -> []
    | ("]", _) :: rest -> rest
    | (",", _) :: rest -> items parent i rest
    | (_, at) :: _ as rest ->
        items parent (i + 1) (value (child parent (string_of_int i) at) at rest)
  in
  ignore (fields root tokens);
  (root, !duplicate)

let parse ~filename text =
  let start = location filename (1, 1) 0 0 in
  let invalid at message =
    Diagnostics.fail at
      (Printf.sprintf "invalid `%s`: %s" (Filename.basename filename) message)
  in
  let tokens = lazy (tokens filename text) in
  let sites = lazy (index start (Lazy.force tokens)) in
  let parsed =
    (* [from_string_result] loses the syntax position and can still raise
       [Type_error] when converting an integer outside OCaml's range. *)
    try Otoml.Parser.from_string text with
    | Otoml.Parse_error (position, message) ->
        let at =
          Option.fold ~none:start ~some:(syntax_at filename text) position
        in
        let message =
          if String.starts_with ~prefix:"Syntax error (state " message then
            "check the TOML syntax here"
          else message
        in
        invalid at message
    | Otoml.Key_error message -> invalid start message
    | Otoml.Duplicate_key message ->
        invalid (Option.value ~default:start (snd (Lazy.force sites))) message
    | Otoml.Type_error message ->
        let literal =
          List.find_map
            (fun (raw, at) ->
              if String.starts_with ~prefix:(raw ^ " is not ") message then
                Some at
              else None)
            (Lazy.force tokens)
        in
        invalid (Option.value ~default:start literal) message
    | Failure _ | Invalid_argument _ -> invalid start "check the TOML syntax"
  in
  let root, _ = Lazy.force sites in
  let rec annotate here node =
    let key = here.field in
    let at = Option.value ~default:key here.value_at in
    let nested name = annotate (child here name at) in
    let value =
      match node with
      | Otoml.TomlTable fields | TomlInlineTable fields ->
          Table (List.map (fun (name, node) -> (name, nested name node)) fields)
      | TomlArray xs -> Array (List.mapi (fun i -> nested (string_of_int i)) xs)
      | TomlString s -> Text s
      | _ -> Other
    in
    { key; at; value }
  in
  annotate root parsed
