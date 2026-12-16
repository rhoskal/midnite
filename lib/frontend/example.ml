open Common

type t = { lines : string Ast.located list; location : Location.t }

let is_blank c = c = ' ' || c = '\t'

(* [line] without the blanks at its start, up to [indentation] of them. *)
let unindented indentation (line : string Ast.located) : string Ast.located =
  let text = line.node in
  let rec count index =
    if index < indentation && index < String.length text && text.[index] = ' '
    then count (index + 1)
    else index
  in
  let dropped = count 0 in
  if dropped = 0 then line
  else
    Ast.mk
      {
        line.location with
        span =
          { line.location.span with start = line.location.span.start + dropped };
        position =
          {
            line.location.position with
            column = line.location.position.column + dropped;
          };
      }
      (String.sub text dropped (String.length text - dropped))

let of_lines (lines : string Ast.located list) =
  let first = List.hd lines in
  let last = List.nth lines (List.length lines - 1) in
  { lines; location = Location.merge first.location last.location }

(* The examples of one block: [current] is the lines of the example that is
   being read, the last one first, and [examples] the ones before it. *)
let rec grouped current examples = function
  | [] -> List.rev (flush current examples)
  | (line : string Ast.located) :: rest when line.node = "" ->
      grouped current examples rest
  | line :: rest when is_blank line.node.[0] -> (
      match current with
      | [] ->
          Diagnostics.fail line.location
            ~hint:
              "an example starts at the start of its line, and a line that \
               starts with a blank goes on with the example above it; remove \
               the blanks in front of this one"
            "this line goes on with an example, and no example is above it"
      | _ -> grouped (line :: current) examples rest)
  | line :: rest -> grouped [ line ] (flush current examples) rest

and flush current examples =
  match current with
  | [] -> examples
  | _ -> of_lines (List.rev current) :: examples

let of_doc (doc : Ast.doc) =
  Diagnostics.catch (fun () ->
      List.concat_map
        (fun (part : Doc_comment.part) ->
          match part with
          | Code { fence; info = ""; lines; _ } ->
              let rec indentation index =
                if index < String.length fence.node && fence.node.[index] = ' '
                then indentation (index + 1)
                else index
              in
              grouped [] [] (List.map (unindented (indentation 0)) lines)
          | Code _ | Prose _ -> [])
        (Doc_comment.parts doc))

let text (example : t) =
  String.concat " "
    (List.map
       (fun (line : string Ast.located) -> String.trim line.node)
       example.lines)

(* [text] with every [old] in it replaced by [by]. *)
let replaced ~old ~by text =
  let length = String.length old in
  let buffer = Buffer.create (String.length text) in
  let rec from index =
    if index > String.length text - length then
      Buffer.add_string buffer
        (String.sub text index (String.length text - index))
    else if String.sub text index length = old then begin
      Buffer.add_string buffer by;
      from (index + length)
    end
    else begin
      Buffer.add_char buffer text.[index];
      from (index + 1)
    end
  in
  from 0;
  Buffer.contents buffer

let parse (example : t) =
  (* The lines of the example where they are in their file, with blanks and
     line breaks in place of everything else, so that the parser gives every
     token the place it has there: as many bytes in front of a line as the
     file has, as many line breaks, and after the last of those as many
     characters as stand in front of the text on its line. Those are blanks
     and the [##], so a character is a byte there. *)
  let source = Buffer.create 256 in
  let at = ref 0 and on_line = ref 1 in
  List.iter
    (fun (line : string Ast.located) ->
      let start = line.location.span.start in
      let breaks = line.location.position.line - !on_line in
      if breaks = 0 then
        Buffer.add_string source (String.make (start - !at) ' ')
      else begin
        let lead = line.location.position.column - 1 in
        Buffer.add_string source (String.make (start - !at - breaks - lead) ' ');
        Buffer.add_string source (String.make breaks '\n');
        Buffer.add_string source (String.make lead ' ')
      end;
      Buffer.add_string source line.node;
      at := start + String.length line.node;
      on_line := line.location.position.line)
    example.lines;
  (* The source ends where the example does, and that is what a message says
     of it. *)
  let ends text =
    replaced ~old:"the end of the file" ~by:"the end of the example" text
  in
  Result.map_error
    (fun (diagnostic : Diagnostics.t) ->
      {
        diagnostic with
        message = ends diagnostic.message;
        hint = Option.map ends diagnostic.hint;
      })
    (Parser.parse_expression ~filename:example.location.filename
       (Buffer.contents source))
