open Common
open Frontend

type comment = Plain of string | Docs of { align : bool; lines : string list }
type note = { blank : bool; text : comment }

type item = {
  token : Token.token;
  leading : note list;
  separated : bool;
  trailing : string option;
}

type t = { program : Ast.program; items : item array; newline : string }

let newline source =
  let rec loop start =
    match String.index_from_opt source start '\n' with
    | Some i when i > 0 && source.[i - 1] = '\r' -> loop (i + 1)
    | None when start > 0 -> "\r\n"
    | _ -> "\n"
  in
  loop 0

let utf8 ~filename source =
  let rec loop i line column =
    if i < String.length source then
      let decoded = String.get_utf_8_uchar source i in
      if not (Uchar.utf_decode_is_valid decoded) then
        Diagnostics.fail
          {
            filename;
            span = { start = i; stop = i + 1 };
            position = { line; column };
          }
          ~hint:"save this file as UTF-8" "source is not valid UTF-8"
      else if source.[i] = '\n' then loop (i + 1) (line + 1) 1
      else loop (i + Uchar.utf_decode_length decoded) line (column + 1)
  in
  if not (String.is_valid_utf_8 source) then loop 0 1 1

(* Shifting all markers by the same amount preserves the indentation of a
   multiline string relative to its closing quotes. With uneven margins and
   a possible opening delimiter, keep the original columns instead. *)
let doc_block source (first : Lexer.doc_line) rest =
  let same_column (line : Lexer.doc_line) =
    line.location.position.column = first.location.position.column
  in
  let opens_string (line : Lexer.doc_line) =
    String.ends_with ~suffix:"\"\"\"" line.text
  in
  let docs = first :: rest in
  let align =
    List.for_all same_column rest || not (List.exists opens_string docs)
  in
  let last = List.fold_left (fun _ line -> line) first rest in
  (* Every doc line precedes a declaration. Keep trailing blanks and interior
     line endings from the source, not the lexer's trimmed text. *)
  let row (line : Lexer.doc_line) =
    let { Location.span; position; _ } = line.location in
    let start =
      if align then span.start else span.start - (position.column - 1)
    in
    let stop = String.index_from source span.stop '\n' in
    let stop =
      if position.line = last.location.position.line && source.[stop - 1] = '\r'
      then stop - 1
      else stop
    in
    String.sub source start (stop - start)
  in
  (last.location.position.line, Docs { align; lines = List.map row docs })

let split (written : Parser.written) =
  match written.comments with
  | comment :: rest when comment.after_code -> (Some comment.text, rest)
  | comments -> (None, comments)

let item source previous (written : Parser.written) trailing =
  let _, leading = split written in
  let note previous (comment : Lexer.comment) =
    let line = comment.location.position.line in
    (line, { blank = line > previous + 1; text = Plain comment.text })
  in
  let previous, leading = List.fold_left_map note previous leading in
  let previous, leading =
    match written.docs with
    | [] -> (previous, leading)
    | first :: rest ->
        let blank = first.location.position.line > previous + 1 in
        let last, text = doc_block source first rest in
        (last, leading @ [ { blank; text } ])
  in
  let token = written.token in
  let separated = token.location.position.line > previous + 1 in
  { token; leading; separated; trailing }

(* An export owns the inside of both delimiters around it: from just after
   [(] or [,] up to the next [,] or [)]. A comment in [x, # ...] goes with
   [x], though, even when [x] becomes the last name and loses its comma. *)
type export = {
  exposed : Ast.exposed;
  before : string option;
  tokens : item array;
  delimiter : item;
}

let order_exports items (header : Ast.header) =
  let left =
    Option.get (Array.find_index (fun x -> x.token.kind = LParen) items)
  in
  let read left exposed =
    let location =
      match exposed with
      | Ast.ExposedValue n -> n.location
      | ExposedUpper { location; _ } -> location
    in
    let rec find_last i =
      if items.(i).token.location.span.stop = location.span.stop then i
      else find_last (i + 1)
    in
    let last = find_last (left + 1) in
    let right = last + 1 in
    let final = items.(last) and delimiter = items.(right) in
    let line item = item.token.location.position.line in
    if
      delimiter.token.kind = Comma
      && delimiter.trailing <> None
      && line delimiter = line final
    then begin
      items.(last) <- { final with trailing = delimiter.trailing };
      items.(right) <- { delimiter with trailing = None }
    end;
    let before = items.(left).trailing in
    let tokens = Array.sub items (left + 1) (last - left) in
    (right, { exposed; before; tokens; delimiter = items.(right) })
  in
  let _, exports = List.fold_left_map read left header.exposing in
  (* Capital letters precede both [_] and lowercase letters in ASCII. The
     key excludes [(..)]. Keep duplicates, in order, for the checker. *)
  let name x = (Ast.exposed_name x.exposed).node in
  let ordered =
    List.stable_sort (fun a b -> String.compare (name a) (name b)) exports
  in
  (* Delimiter tokens stay in order. Fill their two sides independently so
     even the first and last exports can change places. *)
  let write left slot x =
    items.(left) <- { (items.(left)) with trailing = x.before };
    let n = Array.length x.tokens in
    Array.blit x.tokens 0 items (left + 1) n;
    let right = left + n + 1 in
    items.(right) <-
      {
        slot.delimiter with
        leading = x.delimiter.leading;
        separated = x.delimiter.separated;
      };
    right
  in
  ignore (List.fold_left2 write left exports ordered);
  { header with exposing = List.map (fun x -> x.exposed) ordered }

let collect role source (program : Ast.program) tokens =
  let sums = Hashtbl.create 8 in
  if role = `Original then
    List.iter
      (fun (ty : Ast.type_decl) ->
        match ty.constructors with
        | first :: _ :: _ -> Hashtbl.add sums first.name.location.span.start ()
        | _ -> ())
      program.types;
  let rec loop rev previous = function
    | [] -> Array.of_list (List.rev rev)
    | written :: rest ->
        let trailing =
          match rest with [] -> None | next :: _ -> fst (split next)
        in
        let current = item source previous written trailing in
        let { Token.location; lexeme; _ } = current.token in
        let line = location.position.line in
        let last =
          String.fold_left
            (fun n c -> if c = '\n' then n + 1 else n)
            line lexeme
        in
        let rev =
          match rev with
          | prior :: _
            when prior.token.kind <> Token.Bar
                 && Hashtbl.mem sums location.span.start ->
              let token = { Token.kind = Bar; lexeme = "|"; location } in
              { current with leading = []; separated = false }
              :: { current with token; trailing = None }
              :: rev
          | _ -> current :: rev
        in
        loop rev last rest
  in
  let items = loop [] 0 tokens in
  let program =
    match (role, program.header) with
    | `Original, Some header ->
        { program with header = Some (order_exports items header) }
    | _ -> program
  in
  { program; items; newline = newline source }

let parse ~filename role source =
  let ( let* ) = Result.bind in
  let* () = Diagnostics.catch (fun () -> utf8 ~filename source) in
  let* program, tokens = Parser.parse_written ~filename source in
  Ok (collect role source program tokens)

let same_spelling original candidate =
  let same_note a b = a.text = b.text in
  let same_item a b =
    a.token.kind = b.token.kind
    && a.token.lexeme = b.token.lexeme
    && a.trailing = b.trailing
    && List.equal same_note a.leading b.leading
  in
  Array.length original.items = Array.length candidate.items
  && Array.for_all2 same_item original.items candidate.items
