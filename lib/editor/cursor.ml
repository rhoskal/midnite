open Common
open Frontend
open Token

type paren = {
  callee_end : int;
  opening : int;
  comma : int option;
  named : bool;
}

type delimiter =
  | Paren of paren
  | Bracket
  | Subject
  | Target
  | Branches
  | Bindings
  | Condition
  | Then_branch

type t = {
  offset : int;
  word : Location.span;
  prefix : string;
  qualifier : string option;
  named : bool;
  followed_by_equals : bool;
  piped : bool;
  context : [ `Expression | `Upper | `Constraint | `Pattern | `None ];
  previous : int;
  stack : delimiter list;
}

let offset t = t.offset
let word t = t.word
let prefix t = t.prefix
let qualifier t = t.qualifier
let named t = t.named
let followed_by_equals t = t.followed_by_equals
let piped t = t.piped
let context t = t.context
let stop = function [] -> -1 | (tok : token) :: _ -> tok.location.span.stop

(* Only unmatched delimiters before the cursor matter. The parser, not this
   stack, decides whether parentheses belong to a call, and where each
   argument ends. A comma in a list or a nested call cannot advance it. *)
let push stack previous (tok : token) =
  let at = tok.location.span.start in
  match (tok.kind, stack) with
  | LParen, _ ->
      Paren
        {
          callee_end = stop previous;
          opening = at;
          comma = None;
          named = false;
        }
      :: stack
  | Tilde, Paren p :: rest -> Paren { p with named = true } :: rest
  | Comma, Paren p :: rest -> Paren { p with comma = Some at } :: rest
  | LBracket, _ -> Bracket :: stack
  | Match, _ -> Subject :: stack
  | Handle, _ -> Target :: stack
  | With, (Subject | Target) :: rest -> Branches :: rest
  | Let, _ -> Bindings :: stack
  | If, _ -> Condition :: stack
  | Then, Condition :: rest -> Then_branch :: rest
  | RParen, Paren _ :: rest
  | RBracket, Bracket :: rest
  | End, Branches :: rest
  | In, Bindings :: rest
  | Else, Then_branch :: rest ->
      rest
  | _ -> stack

let argument t (callee : Ast.expr) args =
  List.find_map
    (function
      | Paren p when p.callee_end = callee.location.span.stop ->
          let separator = Option.value p.comma ~default:p.opening in
          let before arg =
            (Ast.argument_value arg).location.span.stop <= separator
          in
          let index = List.length (List.take_while before args) in
          Some (index, t.previous = separator + 1)
      | _ -> None)
    t.stack

(* The lexer has already skipped comments. Inspect only the gap between the
   last token and the cursor, so a # inside quotes is never a comment. *)
let in_comment source previous offset =
  let rec loop i =
    i >= max 0 (stop previous)
    && source.[i] <> '\n'
    && (source.[i] = '#' || loop (i - 1))
  in
  loop (offset - 1)

(* A colon in a where clause asks for a constraint, not a type. There
   may be other constraints or effect bounds before this one. *)
let rec in_where = function
  | { kind = Where; _ } :: _ -> true
  | {
      kind = LowerIdent _ | UpperIdent _ | Colon | Comma | Dot | LParen | RParen;
      _;
    }
    :: rest ->
      in_where rest
  | _ -> false

let at ~filename source offset =
  let lexer = Lexer.create source filename in
  let rec scan stack previous =
    let tok = Lexer.next_token lexer in
    let { Location.start; stop = last } = tok.location.span in
    let word =
      match tok.kind with
      | LowerIdent _ | UpperIdent _ -> true
      | _ -> Option.is_some (Token.keyword tok.lexeme)
    in
    if last < offset || (last = offset && (not word) && tok.kind <> EOF) then
      match tok.kind with
      | Error _ | EOF -> None
      | _ -> scan (push stack previous tok) (tok :: previous)
    else if in_comment source previous (min start offset) then None
    else
      let touching = word && start <= offset in
      let on_tilde = tok.kind = Tilde && start = offset in
      let start, stop_word, next =
        if touching then (start, last, (Lexer.next_token lexer).kind)
        else if on_tilde then
          match Lexer.next_token lexer with
          | { kind = LowerIdent _; location; _ } when location.span.start = last
            ->
              (start, location.span.stop, (Lexer.next_token lexer).kind)
          | next -> (start, last, next.kind)
        else (offset, offset, tok.kind)
      in
      let rec dots at parts = function
        | { kind = Dot; location = dot; _ }
          :: { kind = UpperIdent part; location; _ }
          :: rest
          when dot.span.stop = at && location.span.stop = dot.span.start ->
            dots location.span.start (part :: parts) rest
        | before -> (parts, before)
      in
      let parts, before = dots start [] previous in
      let qualifier =
        match parts with [] -> None | _ -> Some (String.concat "." parts)
      in
      let start, named, before =
        match before with
        | { kind = Tilde; location; _ } :: rest
          when parts = [] && location.span.stop = start ->
            (location.span.start, true, rest)
        | _ -> (start, on_tilde, before)
      in
      let context =
        if (not touching) && tok.location.span.start < offset then `None
        else
          match before with
          | { kind = Dot | DotDot | Tilde | Import | Module | As | Fun; _ } :: _
            ->
              `None
          | { kind = Colon; _ } :: rest when in_where rest -> `Constraint
          | {
              kind =
                ( Colon
                | LowerIdent "uses"
                | LowerIdent "for"
                | LowerIdent "implement" );
              _;
            }
            :: _ ->
              `Upper
          | { kind = Bar; _ } :: _ -> `Pattern
          | {
              kind =
                RParen | RBracket | Int _ | Decimal | Char _ | String _ | End;
              _;
            }
            :: _ ->
              `None
          | _ -> `Expression
      in
      let piped =
        match before with { kind = Pipe; _ } :: _ -> true | _ -> false
      in
      Some
        {
          offset;
          word = { start; stop = stop_word };
          prefix = String.sub source start (offset - start);
          qualifier;
          named;
          followed_by_equals = next = Equals;
          piped;
          context;
          previous = stop before;
          stack;
        }
  in
  scan [] []

let closing = function
  | Paren _ -> ")"
  | Bracket -> "]"
  | Subject -> " with | _ -> missing end"
  | Target -> " with | missing() -> missing end"
  | Branches -> " end"
  | Bindings -> " in missing"
  | Condition -> " then missing else missing"
  | Then_branch -> " else missing"

let recover ~filename source t =
  let { Location.start; stop } = t.word in
  let after_named =
    match t.stack with
    | Paren { named = true; comma = Some at; _ } :: _ ->
        t.previous = at + 1 && t.qualifier = None
    | _ -> false
  in
  let name =
    match t.context with
    | `Upper | `Constraint | `Pattern -> "Missing"
    | _ when t.named || after_named -> "~missing"
    | _ when t.piped -> "missing()"
    | _ -> "missing"
  in
  let left = String.sub source 0 start in
  let right = String.sub source stop (String.length source - stop) in
  let close = String.concat "" (List.map closing t.stack) in
  let rec try_each = function
    | text :: rest -> (
        match Parser.parse_program ~filename text with
        | Ok program -> Some program
        | Error _ -> try_each rest)
    | [] -> (
        (* A syntax error elsewhere needn't hide a valid imported interface.
             Never infer imports from the filename or a previous buffer. *)
        match Parser.parse_prelude ~filename source with
        | Error _ -> None
        | Ok (header, imports) ->
            let last =
              match (List.rev imports, header) with
              | i :: _, _ -> i.location.span.stop
              | [], Some h -> h.location.span.stop
              | [], None -> 0
            in
            Result.to_option
              (Parser.parse_program ~filename (String.sub source 0 last)))
  in
  let filled = left ^ name in
  let with_closing =
    if close = "" then []
    else [ String.sub source 0 stop ^ close ^ right; filled ^ close ^ right ]
  in
  try_each (with_closing @ [ filled ^ right; filled ^ close ])

let prepare ~filename source ~offset =
  let ( let* ) = Option.bind in
  if offset < 0 || offset > String.length source then None
  else
    let* t = at ~filename source offset in
    match Parser.parse_program ~filename source with
    | Ok program -> Some (t, program, None)
    | Error _ ->
        let* program = recover ~filename source t in
        (* A placeholder might resolve to a real name in this program. The
           surrounding declaration is useful for scope, never for inference. *)
        let repaired (d : Ast.decl) =
          let { Location.start; stop } = d.location.span in
          if start <= t.word.start && t.word.start <= stop then
            Some (Ast.decl_name d).node
          else None
        in
        Some (t, program, List.find_map repaired program.declarations)
