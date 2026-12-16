open Alcotest
open Frontend
open Semantics
open Docs

(* Check a program of several files, which are held in memory: each is its
   name and its text, the entry is the last, and the standard library is the
   real one unless [library] is another. *)
let checked_program ?(library = Standard_library.modules) files =
  let entry, source = List.nth files (List.length files - 1) in
  match
    Result.bind
      (Loader.load ~library
         ~files:
           {
             read =
               (fun path ->
                 Option.to_result ~none:"No such file or directory"
                   (List.assoc_opt path files));
             (* A name with a [/] in it is a file in a directory. *)
             list =
               (fun directory ->
                 let prefix = if directory = "." then "" else directory ^ "/" in
                 List.sort_uniq compare
                   (List.filter_map
                      (fun (name, _) ->
                        if String.starts_with ~prefix name then
                          let length = String.length prefix in
                          Some
                            (List.hd
                               (String.split_on_char '/'
                                  (String.sub name length
                                     (String.length name - length))))
                        else None)
                      files));
           }
         ~path:entry ~source)
      (Type_checker.check_program ~library)
  with
  | Error diagnostic -> fail ("error: " ^ diagnostic.message)
  | Ok program -> program

let pages files = Reference.of_program (checked_program files)

(* The standard library with one more module in it, under a name that is kept
   for the library and that it has no module for. *)
let with_unit source = Standard_library.modules @ [ ("Unit", source) ]

let library_pages library =
  match Reference.of_library ~library with
  | Ok pages -> pages
  | Error diagnostic -> fail ("error: " ^ diagnostic.message)

(* A module that exposes one of each kind of thing, and keeps some to itself. *)
let shape =
  ( "Shape.nite",
    "## Shapes, and how large they are.\n\
     ##\n\
     ## A shape is flat.\n\
     module Shape exposing (Shape(..), Id, Box, area, largest, unit, same?)\n\n\
     ## A shape: a `Circle` or a `Square`.\n\
     type Shape = Circle(radius : Float) | Square(Float)\n\n\
     type Id = Id(Int)\n\n\
     ## Something in a box.\n\
     type Box(a) = Box(a)\n\n\
     ## The area of a shape.\n\
     ##\n\
     ## See `largest` and `Shape.unit`.\n\
     fun area(shape, ~scale) =\n\
    \  match shape with\n\
    \  | Circle(radius) -> scale *. radius *. radius\n\
    \  | Square(side) -> scale *. side *. side\n\
    \  end\n\n\
     ## The larger of two.\n\
     fun largest(one, other) = if one < other then other else one\n\n\
     unit = Square(double(0.5))\n\n\
     ## Whether two are the same.\n\
     fun same?(a : Shape, b : Shape) = a == b\n\n\
     ## Private, and in no reference.\n\
     fun double(x) = x *. 2.0" )

(* A module that imports the one above, and a script that reaches both. *)
let drawing =
  ( "Drawing.nite",
    "## What is drawn.\n\
     module Drawing exposing (Drawing, of_shapes, main)\n\n\
     import Shape exposing (Shape)\n\n\
     type Drawing = Drawing(List(Shape))\n\n\
     ## A drawing of some shapes, as `Shape.Shape` has them.\n\
     fun of_shapes(shapes : List(Shape), id : Shape.Id) = Drawing(shapes)\n\n\
     main = 1" )

let script = ("main.nite", "import Drawing\nimport Shape\nmain = Shape.unit")

(* A page as its name, the summary of its doc comment, and what it exposes:
   the declaration of each, with the summary of its doc comment. *)
let shown (page : Reference.page) =
  ( page.name,
    Option.map Doc_comment.summary page.doc,
    List.map
      (fun (documented : Type_checker.documented) ->
        (documented.declaration, Option.map Doc_comment.summary documented.doc))
      page.exposes )

let page_list =
  list (triple string (option string) (list (pair string (option string))))

let test_pages () =
  check page_list "the modules of a program, by name"
    [
      ( "Drawing",
        Some "What is drawn.",
        [
          ("type Drawing", None);
          ( "fun of_shapes(shapes : List(Shape), id : Shape.Id) : Drawing",
            Some "A drawing of some shapes, as `Shape.Shape` has them." );
          ("main : Int", None);
        ] );
      ( "Shape",
        Some "Shapes, and how large they are.",
        [
          ( "type Shape = Circle(radius : Float) | Square(Float)",
            Some "A shape: a `Circle` or a `Square`." );
          ("type Id", None);
          ("type Box(a)", Some "Something in a box.");
          ( "fun area(shape : Shape, ~scale : Float) : Float",
            Some "The area of a shape." );
          ( "fun largest(one : a, other : a) : a where a : Comparable",
            Some "The larger of two." );
          ("unit : Shape", None);
          ( "fun same?(a : Shape, b : Shape) : Bool",
            Some "Whether two are the same." );
        ] );
    ]
    (List.map shown (pages [ shape; drawing; script ]))

let test_script_has_no_page () =
  check (list string) "a file without a header exposes nothing" []
    (List.map
       (fun (page : Reference.page) -> page.name)
       (pages [ ("main.nite", "## The answer.\nmain = 42") ]))

let test_dotted_names () =
  check (list string) "a module in a directory has its whole name"
    [ "Geometry.Shape"; "Main" ]
    (List.map
       (fun (page : Reference.page) -> page.name)
       (pages
          [
            ( "Geometry/Shape.nite",
              "module Geometry.Shape exposing (side)\nside = 2" );
            ( "Main.nite",
              "module Main exposing (main)\n\
               import Geometry.Shape as Shape\n\
               main = Shape.side" );
          ]))

let test_library_pages () =
  let pages = library_pages Standard_library.modules in
  check (list string) "a page for each module of the library, by name"
    (List.sort compare (List.map fst Standard_library.modules))
    (List.map (fun (page : Reference.page) -> page.name) pages);
  let float =
    List.find (fun (page : Reference.page) -> page.name = "Float") pages
  in
  check (option string) "a foreign function is a `fun` to whoever calls it"
    (Some "fun round(x : Float) : Int")
    (Option.map
       (fun (documented : Type_checker.documented) -> documented.declaration)
       (List.find_opt
          (fun (documented : Type_checker.documented) ->
            documented.name = "round")
          float.exposes));
  check page_list "a library that a test passes"
    [
      ( "Unit",
        Some "One thing.",
        [
          ("type Unit = Unit", None);
          ("fun twice(n : Int) : Int", Some "Twice a number.");
          ( "fun same?(a : t, b : t) : Bool where t : Eq",
            Some "Whether two are the same." );
        ] );
    ]
    (List.map shown
       (List.filter
          (fun (page : Reference.page) -> page.name = "Unit")
          (library_pages
             (with_unit
                "## One thing.\n\
                 module Unit exposing (Unit(..), twice, same?)\n\
                 ## Twice a number.\n\
                 foreign fun twice(n : Int) : Int\n\
                 ## Whether two are the same.\n\
                 foreign fun same?(a : t, b : t) : Bool where t : Eq\n\
                 ## Private.\n\
                 foreign fun hidden(n : Int) : Int\n\
                 type Unit = Unit"))))

let test_library_error () =
  match
    Reference.of_library
      ~library:(with_unit "module Unit exposing (one)\none = 1 + True")
  with
  | Ok _ -> fail "a library with a mistake was documented"
  | Error diagnostic ->
      check string "the file that the mistake is in" "midnite/Unit.nite"
        diagnostic.location.filename

let target =
  testable
    (fun ppf (target : Reference.target) ->
      match target with
      | Module name -> Format.fprintf ppf "Module %s" name
      | Name (module_name, name) ->
          Format.fprintf ppf "Name (%s, %s)" module_name name)
    ( = )

let test_targets () =
  let pages = pages [ shape; drawing; script ] in
  let on name =
    Some (List.find (fun (page : Reference.page) -> page.name = name) pages)
  in
  let leads_to label expected ~on written =
    check (option target) label expected (Reference.target pages ~on written)
  in
  leads_to "a name of the page's own module"
    (Some (Name ("Shape", "area")))
    ~on:(on "Shape") "area";
  leads_to "a name that ends in `?`"
    (Some (Name ("Shape", "same?")))
    ~on:(on "Shape") "same?";
  leads_to "a type of the page's own module"
    (Some (Name ("Shape", "Shape")))
    ~on:(on "Shape") "Shape";
  leads_to "a name with its module in front"
    (Some (Name ("Shape", "area")))
    ~on:(on "Drawing") "Shape.area";
  leads_to "a type with its module in front"
    (Some (Name ("Shape", "Shape")))
    ~on:(on "Drawing") "Shape.Shape";
  leads_to "a module" (Some (Module "Shape")) ~on:(on "Drawing") "Shape";
  leads_to "a name with its module in front, from the index"
    (Some (Name ("Drawing", "of_shapes")))
    ~on:None "Drawing.of_shapes";
  leads_to "a module, from the index" (Some (Module "Drawing")) ~on:None
    "Drawing";
  leads_to "a bare name of another module" None ~on:(on "Drawing") "area";
  leads_to "a bare name, from the index" None ~on:None "area";
  leads_to "a name that the module keeps to itself" None ~on:(on "Shape")
    "double";
  leads_to "a private name with its module in front" None ~on:(on "Drawing")
    "Shape.double";
  leads_to "a constructor" None ~on:(on "Shape") "Circle";
  leads_to "a call" None ~on:(on "Shape") "area(shape)";
  leads_to "a module of the standard library, which a program has no page for"
    None ~on:(on "Shape") "List.map";
  leads_to "a module that is not there" None ~on:(on "Shape") "Circle.area";
  leads_to "nothing" None ~on:(on "Shape") ""

let page name : Reference.page = { name; doc = None; exposes = [] }

let test_clashes () =
  let clash names = Reference.clash ~extension:".html" (List.map page names) in
  check (option string) "pages with names of their own" None
    (clash [ "Geometry.Shape"; "Shape"; "Indexes" ]);
  check (option string) "a module named like the index"
    (Some
       "Index.html and index.html would be one file where a file system \
        ignores case, and the second is the list of the modules; give the \
        module `Index` another name")
    (clash [ "Drawing"; "Index" ]);
  check (option string) "two modules whose names differ in case"
    (Some
       "UserId.html and UserID.html would be one file where a file system \
        ignores case; give the module `UserID` another name")
    (clash [ "UserId"; "Shape"; "UserID" ]);
  check string "the name of a page" "Geometry.Shape.md"
    (Reference.file_name ~extension:".md" "Geometry.Shape");
  check string "the name of the index" "index.md"
    (Reference.index_name ~extension:".md")

let test_markdown_page () =
  let pages = pages [ shape; drawing; script ] in
  check string "the page of a module"
    "# Shape\n\n\
     Shapes, and how large they are.\n\n\
     A shape is flat.\n\n\
     - `Shape`: A shape: a `Circle` or a `Square`.\n\
     - `Id`\n\
     - `Box`: Something in a box.\n\
     - `area`: The area of a shape.\n\
     - `largest`: The larger of two.\n\
     - `unit`\n\
     - `same?`: Whether two are the same.\n\n\
     ## `Shape`\n\n\
     ```midnite\n\
     type Shape = Circle(radius : Float) | Square(Float)\n\
     ```\n\n\
     A shape: a `Circle` or a `Square`.\n\n\
     ## `Id`\n\n\
     ```midnite\n\
     type Id\n\
     ```\n\n\
     ## `Box`\n\n\
     ```midnite\n\
     type Box(a)\n\
     ```\n\n\
     Something in a box.\n\n\
     ## `area`\n\n\
     ```midnite\n\
     fun area(shape : Shape, ~scale : Float) : Float\n\
     ```\n\n\
     The area of a shape.\n\n\
     See `largest` and `Shape.unit`.\n\n\
     ## `largest`\n\n\
     ```midnite\n\
     fun largest(one : a, other : a) : a where a : Comparable\n\
     ```\n\n\
     The larger of two.\n\n\
     ## `unit`\n\n\
     ```midnite\n\
     unit : Shape\n\
     ```\n\n\
     ## `same?`\n\n\
     ```midnite\n\
     fun same?(a : Shape, b : Shape) : Bool\n\
     ```\n\n\
     Whether two are the same.\n"
    (Markdown.page
       (List.find (fun (page : Reference.page) -> page.name = "Shape") pages))

let test_markdown_index () =
  let pages = pages [ shape; drawing; script ] in
  check string "the index"
    "# Modules\n\n\
     - [Drawing](Drawing.md): What is drawn.\n\
     - [Shape](Shape.md): Shapes, and how large they are.\n"
    (Markdown.index ~title:"Modules" pages);
  check string "a module without a doc comment"
    "# Modules\n\n- [Shape](Shape.md)\n"
    (Markdown.index ~title:"Modules"
       (Reference.of_program
          (checked_program
             [ ("Shape.nite", "module Shape exposing (one)\none = 1") ])));
  check (list string) "the files, the index first"
    [ "index.md"; "Drawing.md"; "Shape.md" ]
    (List.map fst (Markdown.files ~title:"Modules" pages))

let test_markdown_keeps_the_text () =
  check string "the text of a doc comment, as it was written"
    "# M\n\n\
     - `one`: One, and `two`   as   written.\n\n\
     ## `one`\n\n\
     ```midnite\n\
     one : Int\n\
     ```\n\n\
     One, and `two`\n\
    \  as   written.\n\n\
     ```\n\
     M.one == 1\n\
     ```\n\n\
     <b>kept</b>\n"
    (Markdown.page
       (List.hd
          (pages
             [
               ( "M.nite",
                 "module M exposing (one)\n\
                  ## One, and `two`\n\
                  ##   as   written.\n\
                  ##\n\
                  ## ```\n\
                  ## M.one == 1\n\
                  ## ```\n\
                  ##\n\
                  ## <b>kept</b>\n\
                  one = 1" );
             ])))

(* [text] has [part] somewhere in it. *)
let has label text part =
  let length = String.length part in
  let rec from index =
    index + length <= String.length text
    && (String.sub text index length = part || from (index + 1))
  in
  if not (from 0) then
    fail (Printf.sprintf "%s: expected to find\n%s\nin\n%s" label part text)

let has_not label text part =
  let length = String.length part in
  let rec from index =
    index + length <= String.length text
    && (String.sub text index length = part || from (index + 1))
  in
  if from 0 then
    fail (Printf.sprintf "%s: did not expect\n%s\nin\n%s" label part text)

let test_html_page () =
  let pages = pages [ shape; drawing; script ] in
  let html =
    Html.page ~title:"Modules" pages
      (List.find (fun (page : Reference.page) -> page.name = "Shape") pages)
  in
  has "a whole document" html "<!DOCTYPE html>\n<html lang=\"en\">\n<head>";
  has "its title" html "<title>Shape</title>";
  has "the way back to the index" html
    "<nav><a href=\"index.html\">Modules</a></nav>";
  has "its heading" html "<h1>Shape</h1>";
  has "the doc comment of the module" html
    "<p>Shapes, and how large they are.</p>\n<p>A shape is flat.</p>";
  has "a name in the list, with its summary" html
    "<dt><a href=\"#area\"><code>area</code></a></dt>\n\
     <dd>\n\
     <p>The area of a shape.</p>\n\
     </dd>";
  has "a name without a doc comment in the list" html
    "<dt><a href=\"#unit\"><code>unit</code></a></dt>\n<dt>";
  has "a declaration" html
    "<section id=\"area\">\n\
     <h2><a href=\"#area\"><code>area</code></a></h2>\n\
     <pre class=\"declaration\"><code>fun area(shape : Shape, ~scale : Float) \
     : Float</code></pre>\n\
     <p>The area of a shape.</p>";
  has "a name that ends in `?`" html
    "<section id=\"same?\">\n<h2><a href=\"#same?\"><code>same?</code></a></h2>";
  has "a declaration without a doc comment" html
    "<pre class=\"declaration\"><code>type Id</code></pre>\n</section>";
  has "a name of the module between backticks is a link" html
    "See <a href=\"#largest\"><code>largest</code></a> and <a \
     href=\"#unit\"><code>Shape.unit</code></a>.";
  has "a constructor is code" html
    "<code>Circle</code> or a <code>Square</code>";
  has "the end of the document" html "</section>\n</main>\n</body>\n</html>\n";
  has_not "what the module keeps to itself" html "double"

let test_html_links () =
  let pages = pages [ shape; drawing; script ] in
  let html =
    Html.page ~title:"Modules" pages
      (List.find (fun (page : Reference.page) -> page.name = "Drawing") pages)
  in
  has "a name of another module leads to its page" html
    "as <a href=\"Shape.html#Shape\"><code>Shape.Shape</code></a> has them";
  has "in the list of names too" html
    "<dd>\n\
     <p>A drawing of some shapes, as <a \
     href=\"Shape.html#Shape\"><code>Shape.Shape</code></a> has them.</p>\n\
     </dd>";
  has "what a function type is written with is escaped" html
    "List(Shape), id : Shape.Id) : Drawing</code>"

let documented source =
  let pages = pages [ ("M.nite", source) ] in
  Html.page ~title:"Modules" pages (List.hd pages)

let test_html_text () =
  let html =
    documented
      "module M exposing (one, apply)\n\
       ## One, *really* one.\n\
       ##\n\
       ## - a list\n\
       ## - of [`one`](https://example.com) and `M`\n\
       ##\n\
       ## ```\n\
       ## M.one == 1 and 1 < 2\n\
       ## ```\n\
       ##\n\
       ## <script>alert(1)</script>\n\
       ##\n\
       ## Text with <b>tags</b> & more.\n\
       one = 1\n\
       ## Applies `f`.\n\
       fun apply(f : (Int) -> Int, n) = f(n)"
  in
  has "emphasis" html "<p>One, <em>really</em> one.</p>";
  has "a list" html "<ul>\n<li>a list</li>";
  has "a name that is a link already keeps its own, and a module is one" html
    "<li>of <a href=\"https://example.com\"><code>one</code></a> and <a \
     href=\"M.html\"><code>M</code></a></li>";
  has "a code block, escaped" html
    "<pre><code>M.one == 1 and 1 &lt; 2\n</code></pre>";
  has_not "HTML in a doc comment is left out" html "<script>";
  has_not "inline HTML too" html "<b>";
  has "and the text around it stays, escaped" html "tags";
  has "with what HTML would read as its own" html "&amp; more.</p>";
  has "the arrow of a function type is escaped" html
    "<code>fun apply(f : (Int) -&gt; Int, n : Int) : Int</code>"

let test_html_index () =
  let pages = pages [ shape; drawing; script ] in
  let html = Html.index ~title:"Modules" pages in
  has "its title" html "<title>Modules</title>";
  has "its heading" html "<h1>Modules</h1>";
  has "a module with its summary" html
    "<dt><a href=\"Shape.html\">Shape</a></dt>\n\
     <dd>\n\
     <p>Shapes, and how large they are.</p>\n\
     </dd>";
  has_not "no way back to itself" html "<nav>";
  check (list string) "the files, the index first"
    [ "index.html"; "Drawing.html"; "Shape.html" ]
    (List.map fst (Html.files ~title:"Modules" pages));
  let library =
    Html.index ~title:"The standard library"
      (library_pages Standard_library.modules)
  in
  has "a name of a module in a summary leads to its page" library
    "<p>A <a href=\"Float.html\"><code>Float</code></a> as a value of another \
     type"

let () =
  run "Docs tests"
    [
      ( "the reference",
        [
          test_case "a page for each module" `Quick test_pages;
          test_case "a script has none" `Quick test_script_has_no_page;
          test_case "a module with dots in its name" `Quick test_dotted_names;
          test_case "the standard library" `Quick test_library_pages;
          test_case "a mistake in the library" `Quick test_library_error;
          test_case "what a name between backticks leads to" `Quick test_targets;
          test_case "files that would be one" `Quick test_clashes;
        ] );
      ( "markdown",
        [
          test_case "a page" `Quick test_markdown_page;
          test_case "the index" `Quick test_markdown_index;
          test_case "the text is as it was written" `Quick
            test_markdown_keeps_the_text;
        ] );
      ( "html",
        [
          test_case "a page" `Quick test_html_page;
          test_case "links to other pages" `Quick test_html_links;
          test_case "the text of a doc comment" `Quick test_html_text;
          test_case "the index" `Quick test_html_index;
        ] );
    ]
