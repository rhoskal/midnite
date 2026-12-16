open Frontend
open Semantics

let extension = ".html"

let escaped text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buffer "&amp;"
      | '<' -> Buffer.add_string buffer "&lt;"
      | '>' -> Buffer.add_string buffer "&gt;"
      | '"' -> Buffer.add_string buffer "&quot;"
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.contents buffer

(* Where a link to [target] leads from the page [on], or from the index. *)
let address ~(on : Reference.page option) (target : Reference.target) =
  match (target, on) with
  | Name (module_name, name), Some page when page.name = module_name ->
      "#" ^ name
  | Name (module_name, name), _ ->
      Reference.file_name ~extension module_name ^ "#" ^ name
  | Module module_name, _ -> Reference.file_name ~extension module_name

(* The Markdown [text] as HTML. A code span that is exactly a name of the
   reference becomes a link to it, unless it is the text of a link already. *)
let rendered pages ~on text =
  let inline _ (inline : Cmarkit.Inline.t) =
    match inline with
    | Cmarkit.Inline.Code_span (span, _) -> (
        match
          Reference.target pages ~on (Cmarkit.Inline.Code_span.code span)
        with
        | Some target ->
            let definition =
              Cmarkit.Link_definition.make
                ~dest:(address ~on target, Cmarkit.Meta.none)
                ()
            in
            Cmarkit.Mapper.ret
              (Cmarkit.Inline.Link
                 ( Cmarkit.Inline.Link.make inline
                     (`Inline (definition, Cmarkit.Meta.none)),
                   Cmarkit.Meta.none ))
        | None -> Cmarkit.Mapper.default)
    | Cmarkit.Inline.Link _ -> Cmarkit.Mapper.ret inline
    | _ -> Cmarkit.Mapper.default
  in
  Cmarkit.Doc.of_string ~strict:true text
  |> Cmarkit.Mapper.map_doc (Cmarkit.Mapper.make ~inline ())
  |> Cmarkit_html.of_doc ~safe:true

let style =
  {|:root { color-scheme: light dark; }
body { font: 16px/1.55 system-ui, sans-serif; max-width: 46rem; margin: 2rem auto; padding: 0 1rem; }
code, pre { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 0.9em; }
pre { padding: 0.75rem 1rem; overflow-x: auto; border: 1px solid #8884; border-radius: 4px; }
nav { margin-bottom: 2rem; }
section { margin-top: 2.5rem; padding-top: 0.5rem; border-top: 1px solid #8884; }
h2 a { color: inherit; text-decoration: none; }
dl.contents dt { margin-top: 0.5rem; }
dl.contents dd { margin-left: 1.5rem; }
dl.contents dd p { margin: 0; }|}

(* A whole document with the heading [heading], which is also its title, and
   [body] under it. *)
let document ~heading ~navigation body =
  String.concat ""
    [
      "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n";
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n";
      Printf.sprintf "<title>%s</title>\n" (escaped heading);
      Printf.sprintf "<style>\n%s\n</style>\n" style;
      "</head>\n<body>\n";
      navigation;
      Printf.sprintf "<main>\n<h1>%s</h1>\n" (escaped heading);
      body;
      "</main>\n</body>\n</html>\n";
    ]

let page ~title pages (page : Reference.page) =
  let on = Some page in
  let buffer = Buffer.create 4096 in
  Option.iter
    (fun doc ->
      Buffer.add_string buffer (rendered pages ~on (Doc_comment.text doc)))
    page.doc;
  if page.exposes <> [] then begin
    Buffer.add_string buffer "<dl class=\"contents\">\n";
    List.iter
      (fun (documented : Type_checker.documented) ->
        Printf.bprintf buffer "<dt><a href=\"#%s\"><code>%s</code></a></dt>\n"
          (escaped documented.name) (escaped documented.name);
        Option.iter
          (fun doc ->
            Printf.bprintf buffer "<dd>\n%s</dd>\n"
              (rendered pages ~on (Doc_comment.summary doc)))
          documented.doc)
      page.exposes;
    Buffer.add_string buffer "</dl>\n"
  end;
  List.iter
    (fun (documented : Type_checker.documented) ->
      Printf.bprintf buffer
        "<section id=\"%s\">\n\
         <h2><a href=\"#%s\"><code>%s</code></a></h2>\n\
         <pre class=\"declaration\"><code>%s</code></pre>\n"
        (escaped documented.name) (escaped documented.name)
        (escaped documented.name)
        (escaped documented.declaration);
      Option.iter
        (fun doc ->
          Buffer.add_string buffer (rendered pages ~on (Doc_comment.text doc)))
        documented.doc;
      Buffer.add_string buffer "</section>\n")
    page.exposes;
  document ~heading:page.name
    ~navigation:
      (Printf.sprintf "<nav><a href=\"%s\">%s</a></nav>\n"
         (Reference.index_name ~extension)
         (escaped title))
    (Buffer.contents buffer)

let index ~title (pages : Reference.page list) =
  let buffer = Buffer.create 1024 in
  if pages <> [] then begin
    Buffer.add_string buffer "<dl class=\"contents\">\n";
    List.iter
      (fun (page : Reference.page) ->
        Printf.bprintf buffer "<dt><a href=\"%s\">%s</a></dt>\n"
          (escaped (Reference.file_name ~extension page.name))
          (escaped page.name);
        Option.iter
          (fun doc ->
            Printf.bprintf buffer "<dd>\n%s</dd>\n"
              (rendered pages ~on:None (Doc_comment.summary doc)))
          page.doc)
      pages;
    Buffer.add_string buffer "</dl>\n"
  end;
  document ~heading:title ~navigation:"" (Buffer.contents buffer)

let files ~title pages =
  (Reference.index_name ~extension, index ~title pages)
  :: List.map
       (fun (each : Reference.page) ->
         (Reference.file_name ~extension each.name, page ~title pages each))
       pages
