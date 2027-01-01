open Frontend
open Semantics

let extension = ".md"

(* The text of a doc comment as a paragraph of its own, or nothing. *)
let add_doc buffer doc =
  Option.iter
    (fun doc -> Printf.bprintf buffer "\n%s\n" (Comment.markdown doc))
    doc

(* What goes after a name in a list: the summary of its doc comment. *)
let summary (doc : Ast.doc option) =
  match doc with Some doc -> ": " ^ Doc_comment.summary doc | None -> ""

let page (page : Reference.page) =
  let buffer = Buffer.create 1024 in
  Printf.bprintf buffer "# %s\n" page.name;
  add_doc buffer (Comment.of_page page);
  if page.exposes <> [] then Buffer.add_char buffer '\n';
  List.iter
    (fun (documented : Type_checker.documented) ->
      Printf.bprintf buffer "- `%s`%s\n" documented.name
        (summary documented.doc))
    page.exposes;
  List.iter
    (fun (documented : Type_checker.documented) ->
      Printf.bprintf buffer "\n## `%s`\n\n```midnite\n%s\n```\n" documented.name
        documented.declaration;
      add_doc buffer (Comment.of_doc documented.doc))
    page.exposes;
  Buffer.contents buffer

let index ~title (pages : Reference.page list) =
  let buffer = Buffer.create 256 in
  Printf.bprintf buffer "# %s\n" title;
  if pages <> [] then Buffer.add_char buffer '\n';
  List.iter
    (fun (page : Reference.page) ->
      Printf.bprintf buffer "- [%s](%s)%s\n" page.name
        (Reference.file_name ~extension page.name)
        (summary page.doc))
    pages;
  Buffer.contents buffer

let files ~title pages =
  (Reference.index_name ~extension, index ~title pages)
  :: List.map
       (fun (each : Reference.page) ->
         (Reference.file_name ~extension each.name, page each))
       pages
