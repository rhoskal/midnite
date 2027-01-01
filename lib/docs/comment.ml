open Frontend

let metadata ~strong (doc : Ast.doc) =
  let stability (tag : Ast.stability Ast.located) =
    strong
      (match tag.node with
      | Stable -> "Stable"
      | Experimental -> "Experimental")
  in
  let since (tag : string Ast.located) = "Since " ^ tag.node in
  let fields =
    [ Option.map stability doc.stability; Option.map since doc.since ]
  in
  let footer =
    match List.filter_map Fun.id fields with
    | [] -> None
    | labels -> Some (String.concat " · " labels)
  in
  let notice (tag : Ast.deprecation Ast.located) =
    strong ("Deprecated since " ^ tag.node.version) ^ " — " ^ tag.node.message
  in
  (Option.map notice doc.deprecated, footer)

let plain_text doc =
  let notice, footer = metadata ~strong:Fun.id doc in
  [ notice; Some (Doc_comment.text doc); footer ]
  |> List.filter_map Fun.id |> String.concat "\n\n"

let markdown ?example_language doc =
  let notice, footer = metadata ~strong:(fun text -> "**" ^ text ^ "**") doc in
  let tagged = Option.is_some notice || Option.is_some footer in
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
    Option.iter
      (fun text ->
        line text;
        line "")
      notice;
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
    Option.iter paragraph footer;
    Buffer.contents buffer
