open Frontend
open Semantics

type counts = { stable : int; experimental : int; unspecified : int }
type t = Written of Ast.doc | Overview of Ast.doc option * counts

let source = function Written doc -> Some doc | Overview (doc, _) -> doc
let of_doc = Option.map (fun doc -> Written doc)

(* An unmarked entry isn't experimental. Report gaps alongside explicit
   choices, but leave a wholly unmarked module as written. *)
let overview doc entries =
  let count totals (entry : Ast.doc option) =
    match Option.bind entry (fun d -> d.stability) with
    | Some { node = Stable; _ } -> { totals with stable = totals.stable + 1 }
    | Some { node = Experimental; _ } ->
        { totals with experimental = totals.experimental + 1 }
    | None -> { totals with unspecified = totals.unspecified + 1 }
  in
  let totals =
    List.fold_left count
      { stable = 0; experimental = 0; unspecified = 0 }
      entries
  in
  if totals.stable = 0 && totals.experimental = 0 then of_doc doc
  else Some (Overview (doc, totals))

let of_page (page : Reference.page) =
  overview page.doc
    (List.map (fun (entry : Type_checker.documented) -> entry.doc) page.exposes)

let of_module (file : Type_checker.checked) =
  overview file.module_doc (Type_checker.public_docs file)

let stability = function
  | Written { stability = None; _ } -> []
  | Written { stability = Some tag; _ } -> (
      match tag.node with
      | Stable -> [ "Stable" ]
      | Experimental -> [ "Experimental" ])
  | Overview (_, { stable; experimental; unspecified }) ->
      List.filter_map
        (function
          | 0, _ -> None | n, label -> Some (Printf.sprintf "%d %s" n label))
        [
          (stable, "stable");
          (experimental, "experimental");
          (unspecified, "unspecified");
        ]

let render ~strong body comment =
  let doc = source comment in
  let notice =
    match doc with
    | Some { deprecated = Some tag; _ } ->
        Some
          (strong ("Deprecated since " ^ tag.node.version)
          ^ " — " ^ tag.node.message)
    | _ -> None
  in
  let since =
    match doc with
    | Some { since = Some tag; _ } -> [ "Since " ^ tag.node ]
    | _ -> []
  in
  let footer =
    match List.map strong (stability comment) @ since with
    | [] -> None
    | labels -> Some (String.concat " · " labels)
  in
  [ notice; Option.map body doc; footer ]
  |> List.filter_map Fun.id |> String.concat "\n\n"

let plain_text = render ~strong:Fun.id Doc_comment.text

let markdown_body example_language (doc : Ast.doc) =
  let tagged =
    doc.stability <> None || doc.since <> None || doc.deprecated <> None
  in
  (* Leave the author's layout alone in untagged comments. An editor can
     still request a language for the examples in those comments. *)
  if (not tagged) && example_language = None then Doc_comment.text doc
  else
    let language = Option.value ~default:"midnite" example_language in
    let buffer = Buffer.create 256 in
    let line text =
      if Buffer.length buffer > 0 then Buffer.add_char buffer '\n';
      Buffer.add_string buffer text
    in
    let paragraph text =
      let n = Buffer.length buffer in
      if n > 0 && Buffer.nth buffer (n - 1) <> '\n' then line "";
      line text
    in
    let written (l : string Ast.located) = line l.node in
    List.iter
      (function
        | Ast.Prose lines -> List.iter written lines
        | Code { fence; indentation; kind; lines; closing } ->
            (match kind with
            | Display _ -> written fence
            | Examples ->
                if tagged then begin
                  paragraph (String.make indentation ' ' ^ "**Example**");
                  line ""
                end;
                line (fence.node ^ language));
            List.iter written lines;
            written closing)
      doc.parts;
    Buffer.contents buffer

let markdown ?example_language comment =
  render
    ~strong:(fun text -> "**" ^ text ^ "**")
    (markdown_body example_language)
    comment
