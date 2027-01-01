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
let with_bool source = Standard_library.modules @ [ ("Bool", source) ]

let library_program library =
  match Reference.library_program ~library with
  | Ok program -> program
  | Error diagnostic -> fail ("error: " ^ diagnostic.message)

let library_pages library = Reference.of_library (library_program library)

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
     type Box<a> = Box(a)\n\n\
     ## The area of a shape.\n\
     ##\n\
     ## See `largest` and `Shape.unit`.\n\
     fun area(shape, ~scale) =\n\
    \  match shape with\n\
    \  | Circle(radius) -> scale * radius * radius\n\
    \  | Square(side) -> scale * side * side\n\
    \  end\n\n\
     ## The larger of two.\n\
     fun largest(one, other) = if one < other then other else one\n\n\
     unit = Square(double(0.5f64))\n\n\
     ## Whether two are the same.\n\
     fun same?(a : Shape, b : Shape) = a == b\n\n\
     ## Private, and in no reference.\n\
     fun double(x) = x * 2.0f64" )

(* A module that imports the one above, and a script that reaches both. *)
let drawing =
  ( "Drawing.nite",
    "## What is drawn.\n\
     module Drawing exposing (Drawing, of_shapes, main)\n\n\
     import Shape exposing (Shape)\n\n\
     type Drawing = Drawing(List<Shape>)\n\n\
     ## A drawing of some shapes, as `Shape.Shape` has them.\n\
     fun of_shapes(shapes : List<Shape>, id : Shape.Id) = Drawing(shapes)\n\n\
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
          ( "fun of_shapes(shapes : List<Shape>, id : Shape.Id) : Drawing",
            Some "A drawing of some shapes, as `Shape.Shape` has them." );
          ("main : Int", None);
        ] );
      ( "Shape",
        Some "Shapes, and how large they are.",
        [
          ( "type Shape =\n\
            \  | Circle(radius : Float)\n\
            \  | Square(Float)\n\
             # derives Eq",
            Some "A shape: a `Circle` or a `Square`." );
          ("type Id", None);
          ("type Box<a>", Some "Something in a box.");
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

let clock =
  ( "Watch.nite",
    {|module Watch exposing (zero, Time(..), sample)
## The clock.
effect Time =
  ## Read the time.
  ##
  ## ```
  ## List.length([Watch.now]) == 1
  ## ```
  fun now() : Int
  ## Compare with a deadline.
  fun after?(instant : Int, ~limit : Int) : Bool
end
fun accept(f : () uses Time -> Int) : Unit = Unit
## Call a function that needs at most the clock.
fun sample(f) = let Unit = accept(f) in f()
zero = 0|}
  )

let test_effect_page () =
  check page_list "a group in header order, its operations in declaration order"
    [
      ( "Watch",
        None,
        [
          ("zero : Int", None);
          ( "effect Time =\n\
            \  fun now() : Int\n\
            \  fun after?(instant : Int, ~limit : Int) : Bool\n\
             end",
            Some "The clock." );
          ("fun now() uses Time : Int", Some "Read the time.");
          ( "fun after?(instant : Int, ~limit : Int) uses Time : Bool",
            Some "Compare with a deadline." );
          ( "fun sample(f : () uses e -> Int) uses e : Int where e fits (Time)",
            Some "Call a function that needs at most the clock." );
        ] );
    ]
    (List.map shown (pages [ clock ]))

let test_constraint_page () =
  let labels =
    ( "Labels.nite",
      {|module Labels exposing (Label(..), Tag)

## A label for a value.
constraint Label<a> =
  ## Read the label.
  fun label(item : a) : String
end

implement Label for Int = decimal
fun decimal(n) = Int.to_string(n)

type Tag<a> = Tag(value : a)
implement Label for Tag<a> where a : Label = tag_label
fun tag_label(tag) = label(tag.value)

constraint Private<a> = fun hidden(item : a) : String end
implement Private for Int = decimal|}
    )
  in
  check page_list "public implementations, not their private functions"
    [
      ( "Labels",
        None,
        [
          ( "constraint Label<a> =\n\
            \  fun label(item : a) : String\n\
             end\n\
             implement Label for Int",
            Some "A label for a value." );
          ( "fun label(item : a) : String where a : Label",
            Some "Read the label." );
          ("type Tag<a>\nimplement Label for Tag<a> where a : Label", None);
        ] );
    ]
    (List.map shown (pages [ labels ]))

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
      ( "Bool",
        Some "One thing.",
        [
          ("type Flag = Flag\n# derives Eq", None);
          ("fun twice(n : Int) : Int", Some "Twice a number.");
          ( "fun same?(a : t, b : t) : Bool where t : Eq",
            Some "Whether two are the same." );
        ] );
    ]
    (List.map shown
       (List.filter
          (fun (page : Reference.page) -> page.name = "Bool")
          (library_pages
             (with_bool
                "## One thing.\n\
                 module Bool exposing (Flag(..), twice, same?)\n\
                 type Flag = Flag\n\
                 ## Twice a number.\n\
                 foreign fun twice(n : Int) : Int\n\
                 ## Whether two are the same.\n\
                 foreign fun same?(a : t, b : t) : Bool where t : Eq\n\
                 ## Private.\n\
                 foreign fun hidden(n : Int) : Int"))))

let test_library_metadata () =
  (* Remove each exception as its module is migrated. New modules start with
     full coverage, and deleting a module's tags cannot opt it out. *)
  let pending =
    [
      "Bitwise";
      "Bytes";
      "Char";
      "Checked";
      "Cli";
      "Clock";
      "Console";
      "Date";
      "Env";
      "File";
      "Function";
      "Http";
      "Http.Server";
      "Int";
      "Json";
      "Json.Decode";
      "List";
      "Map";
      "Option";
      "Order";
      "Pair";
      "Result";
      "Set";
      "String";
      "Task";
      "Test";
      "Time";
      "TimeZone";
      "Timestamp";
      "Tzdb";
      "Unit";
    ]
  in
  List.iter
    (fun (page : Reference.page) ->
      let required = not (List.mem page.name pending) in
      let tag name label (doc : Ast.doc option) read =
        check bool
          (name ^ " " ^ label)
          required
          (Option.is_some (Option.bind doc read))
      in
      let since name doc = tag name "@since" doc (fun d -> d.since) in
      since page.name page.doc;
      List.iter
        (fun (entry : Type_checker.documented) ->
          let name = page.name ^ "." ^ entry.name in
          since name entry.doc;
          tag name "@stability" entry.doc (fun d -> d.stability))
        page.exposes)
    (library_pages Standard_library.modules)

let test_library_error () =
  match
    Reference.library_program
      ~library:(with_bool "module Bool exposing (one)\none = 1 + True")
  with
  | Ok _ -> fail "a library with a mistake was documented"
  | Error diagnostic ->
      check string "the file that the mistake is in" "midnite/Bool.nite"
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

let page name : Reference.page = { name; doc = None; exposes = []; keeps = [] }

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
     type Shape =\n\
    \  | Circle(radius : Float)\n\
    \  | Square(Float)\n\
     # derives Eq\n\
     ```\n\n\
     A shape: a `Circle` or a `Square`.\n\n\
     ## `Id`\n\n\
     ```midnite\n\
     type Id\n\
     ```\n\n\
     ## `Box`\n\n\
     ```midnite\n\
     type Box<a>\n\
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

let test_tagged_docs () =
  let source =
    {|## Counting.
## @since 1.0.0
module Count exposing (one, two, three)

## One.
## ```
## Count.one == 1
## Count.one < 2
## ```
##
## ```midnite
## first = Count.one
## ```
##
## @since 1.1.0
one = 1

## Two.
## @stability experimental
two = 2

## Three.
three = 3|}
  in
  let pages = pages [ ("Count.nite", source) ] in
  let page = List.hd pages in
  let markdown = Markdown.page page in
  check string "the summary, not the tags, in the index"
    "# Modules\n\n- [Count](Count.md): Counting.\n"
    (Markdown.index ~title:"Modules" pages);
  has "module counts and plain summaries" markdown
    "Counting.\n\n\
     **1 experimental** · **2 unspecified** · Since 1.0.0\n\n\
     - `one`: One.\n\
     - `two`: Two.\n\
     - `three`: Three.\n";
  has "one heading for a block, none for a program" markdown
    "One.\n\n\
     **Example**\n\n\
     ```midnite\n\
     Count.one == 1\n\
     Count.one < 2\n\
     ```\n\n\
     ```midnite\n\
     first = Count.one\n\
     ```\n\n\
     Since 1.1.0\n";
  has "an experimental API has no implicit version" markdown
    "Two.\n\n**Experimental**\n";
  check bool "an untagged declaration has no footer" true
    (String.ends_with ~suffix:"Three.\n" markdown);
  let html = Html.page ~title:"Modules" pages page in
  has "one example block as HTML" html
    "<p><strong>Example</strong></p>\n\
     <pre><code class=\"language-midnite\">Count.one == 1\n\
     Count.one &lt; 2\n\
     </code></pre>";
  has "the same counts in HTML" html
    "<p><strong>1 experimental</strong> · <strong>2 unspecified</strong> · \
     Since 1.0.0</p>";
  has "a version alone gives no stability" html "<p>Since 1.1.0</p>";
  has "its own stability" html "<p><strong>Experimental</strong></p>";
  has "neither tag" html "<p>Three.</p>\n</section>";
  has_not "no raw tags in HTML" html "@stability";
  has_not "no raw tags in Markdown" markdown "@since"

let test_module_overview () =
  let source =
    {|module Shapes exposing (Shape(..), Draw(..), Label(..))
## A shape.
## @stability stable
type Shape = Circle | Square

## Drawing.
## @stability experimental
effect Draw =
  ## Draw a shape.
  ## @stability stable
  fun draw(shape : Shape) : Unit
end

constraint Label<a> =
  ## A description.
  ## @stability experimental
  fun label(item : a) : String
end

## Not exposed.
## @stability stable
hidden = 1|}
  in
  let program = checked_program [ ("Shapes.nite", source) ] in
  let page = List.hd (Reference.of_program program) in
  let file =
    List.find
      (fun (m : Type_checker.checked) -> m.name = Some page.name)
      program.modules
  in
  check bool "counts need no module comment" true (page.doc = None);
  check (option string)
    "one per public entry, not per constructor or private name"
    (Some "2 stable · 2 experimental · 1 unspecified")
    (Option.map Comment.plain_text (Comment.of_module file));
  let markdown = Markdown.page page in
  has "the same counts on the page" markdown
    "# Shapes\n\n\
     **2 stable** · **2 experimental** · **1 unspecified**\n\n\
     - `Shape`";
  has "stable without a version" markdown "A shape.\n\n**Stable**\n"

let test_deprecated_docs () =
  let source =
    {|module Scale exposing (twice, double)

## Multiply by two.
## ```
## Scale.twice(4) == 8
## ```
## @deprecated 1.2.0 Use `Scale.double` instead.
fun twice(n) = double(n)

fun double(n : Int) = n + n|}
  in
  let pages = pages [ ("Scale.nite", source) ] in
  let page = List.hd pages in
  let markdown = Markdown.page page in
  has "a plain summary" markdown "- `twice`: Multiply by two.\n";
  has "a notice before the body and one runnable block" markdown
    "**Deprecated since 1.2.0** — Use `Scale.double` instead.\n\n\
     Multiply by two.\n\n\
     **Example**\n\n\
     ```midnite\n\
     Scale.twice(4) == 8\n\
     ```\n";
  has_not "no raw tag" markdown "@deprecated";
  has_not "no counts without any stated stability" markdown "unspecified";
  let html = Html.page ~title:"Modules" pages page in
  has "the replacement is a link" html
    "<p><strong>Deprecated since 1.2.0</strong> — Use <a \
     href=\"#double\"><code>Scale.double</code></a> instead.</p>\n\
     <p>Multiply by two.</p>"

(* The reference of the library is in [docs/library], as Markdown. A rule
   there compares a page with what the doc comments give, and this sees to it
   that every page of the library is there and has such a rule, and that
   nothing else is. *)
let test_library_reference_is_there () =
  let directory = Filename.concat ".." (Filename.concat "docs" "library") in
  let written =
    Markdown.files ~title:"The standard library"
      (library_pages Standard_library.modules)
    |> List.map fst |> List.sort String.compare
  in
  check (list string) "the pages in docs/library" written
    (Sys.readdir directory |> Array.to_list
    |> List.filter (fun name -> Filename.check_suffix name ".md")
    |> List.sort String.compare);
  let rules =
    In_channel.with_open_text
      (Filename.concat directory "dune")
      In_channel.input_all
  in
  List.iter
    (fun name ->
      has "docs/library/dune" rules
        (Printf.sprintf "(diff %s generated/%s)" name name))
    written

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
  has "a type with more than one constructor, each on its line" html
    "<pre class=\"declaration\"><code>type Shape =\n\
    \  | Circle(radius : Float)\n\
    \  | Square(Float)\n\
     # derives Eq</code></pre>";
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
  has "the angle brackets of a type are escaped" html
    "List&lt;Shape&gt;, id : Shape.Id) : Drawing</code>"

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
    "<p>Parity, common factors and conversions from <a \
     href=\"Int.html\"><code>Int</code></a>."

(* What checking the examples of the program [files] gives: nothing, or the
   first mistake as "file:line:column: message". *)
let checked_examples ?(library = Standard_library.modules) files =
  let program = checked_program ~library files in
  Reference.check_examples ~library program (Reference.of_program program)

let examples_pass files () =
  match checked_examples files with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message

let example_error files =
  match checked_examples files with
  | Ok _ -> fail "expected a mistake in an example"
  | Error diagnostic -> diagnostic

let examples_fail_with expected files () =
  let diagnostic = example_error files in
  check string "diagnostic" expected
    (Printf.sprintf "%s:%d:%d: %s" diagnostic.location.filename
       diagnostic.location.position.line diagnostic.location.position.column
       diagnostic.message)

let examples_hint expected files () =
  check (option string) "hint" (Some expected) (example_error files).hint

(* A module with one value, whose doc comment has [example] as its example. *)
let with_example example =
  [
    ( "T.nite",
      Printf.sprintf
        "module T exposing (one, Size(..))\n\
         type Size = Small | Big(Int)\n\
         ## One.\n\
         ##\n\
         ## ```\n\
         ## %s\n\
         ## ```\n\
         one = 1\n\
         hidden = 0"
        example );
  ]

(* An example that names a module that its own module imports. *)
let another_module =
  [
    ("Shape.nite", "module Shape exposing (side)\nside = 2");
    ( "Drawing.nite",
      "module Drawing exposing (width)\n\
       import Shape\n\
       ## The width.\n\
       ## ```\n\
       ## Shape.side == Drawing.width\n\
       ## ```\n\
       width = Shape.side" );
  ]

(* An example in the doc comment of a value that its module does not expose,
   below one that is wrong and is not reached. *)
let kept_to_itself =
  [
    ( "T.nite",
      "module T exposing (one)\n\
       ## One.\n\
       ## ```\n\
       ## T.one == \"one\"\n\
       ## ```\n\
       one = 1\n\
       ## Nothing.\n\
       ## ```\n\
       ## T.one > T.hidden\n\
       ##   and T.hidden == 0\n\
       ## T.hidden == 0\n\
       ## ```\n\
       hidden = 0" );
  ]

(* An example that writes the last part of the name of its module. *)
let by_the_end_of_its_name =
  [
    ( "Geometry/Shape.nite",
      "## Shapes.\n\
       ##\n\
       ## ```\n\
       ## Shape.side == 2\n\
       ## ```\n\
       module Geometry.Shape exposing (side)\n\
       side = 2" );
  ]

let test_examples_in_order () =
  let texts files =
    List.concat_map
      (fun page ->
        match Reference.examples page with
        | Ok examples -> List.map Example.text examples
        | Error diagnostic -> fail diagnostic.message)
      (pages files)
  in
  check (list string)
    "those of the module first, then of each name in the order of the header, \
     and none of what the module keeps to itself"
    [ "T.two == 2"; "T.one == 1"; "T.one < T.two"; "T.two > T.one" ]
    (texts
       [
         ( "T.nite",
           "## Numbers.\n\
            ##\n\
            ## ```\n\
            ## T.two == 2\n\
            ## ```\n\
            module T exposing (one, two)\n\
            ## Two.\n\
            ##\n\
            ## ```\n\
            ## T.two > T.one\n\
            ## ```\n\
            two = 2\n\
            ## Hidden.\n\
            ##\n\
            ## ```\n\
            ## T.hidden == 0\n\
            ## ```\n\
            hidden = 0\n\
            ## One.\n\
            ##\n\
            ## ```\n\
            ## T.one == 1\n\
            ## T.one\n\
            ##   < T.two\n\
            ## ```\n\
            one = 1" );
       ])

(* Only the functions [midnite test] has to call: one for a Boolean, or
   one for each side of a top-level [==], never both forms. *)
let test_examples_come_back () =
  let files =
    [
      ("Bare.nite", "module Bare exposing (zero)\nzero = 0");
      ( "T.nite",
        "module T exposing (one, sizes, Size(..))\n\
         import Bare\n\
         ## A size.\n\
         type Size = Small | Big(Int)\n\
         ## One.\n\
         ##\n\
         ## ```\n\
         ## T.one == 1\n\
         ## T.one < 2\n\
         ## ```\n\
         one = 1\n\
         ## Sizes.\n\
         ##\n\
         ## ```\n\
         ## T.sizes == [Some(T.Big(1))]\n\
         ## T.sizes /= []\n\
         ## ```\n\
         ## @deprecated 1.2.0 Supply sizes directly.\n\
         sizes = [Some(Big(1))]" );
    ]
  in
  match checked_examples files with
  | Error diagnostic -> fail diagnostic.message
  | Ok examples ->
      check
        (list (pair string (list (pair string string))))
        "a module with no example is not among them"
        [
          ( "T",
            [
              ("T.nite:8:4", "left$1 right$1 equal$1 Int");
              ("T.nite:9:4", "example$2");
              ("T.nite:15:4", "left$3 right$3 equal$3 List<Option<T.Size>>");
              ("T.nite:16:4", "example$4");
            ] );
        ]
        (List.map
           (fun (examples : Type_checker.examples) ->
             ( examples.of_module,
               List.map
                 (fun (example : Type_checker.example) ->
                   ( Common.Location.to_string example.written_at,
                     match example.check with
                     | Is_true name -> name
                     | Are_equal { left; right; equal; compared } ->
                         Printf.sprintf "%s %s %s %s" left right equal
                           (Type_checker.string_of_ty compared) ))
                 examples.each ))
           examples);
      check (list string) "compile both operands and their equality"
        [
          "fun left$1() : Int";
          "fun equal$1(a : Int, b : Int) : Bool";
          "fun right$1() : Int";
          "fun example$2() : Bool";
          "fun left$3() : List<Option<T.Size>>";
          "fun equal$3(a : List<Option<T.Size>>, b : List<Option<T.Size>>) : \
           Bool";
          "fun right$3() : List<Option<T.Size>>";
          "fun example$4() : Bool";
        ]
        (List.concat_map
           (fun (examples : Type_checker.examples) ->
             Type_checker.signatures examples.file)
           examples);
      check
        (list (list string))
        "and the imports of an example: what every file has, and its module"
        [ List.map fst Loader.defaults @ [ "T" ] ]
        (List.map
           (fun (examples : Type_checker.examples) ->
             List.map
               (fun (import : Type_checker.import) -> import.module_name)
               examples.file.imports)
           examples)

(* A script exposes nothing, so an example in one of its doc comments is one
   that nothing could run. *)
let test_examples_in_a_script () =
  let said files =
    match Reference.no_examples_in_a_script (checked_program files) with
    | Ok () -> None
    | Error diagnostic ->
        Some
          ( Printf.sprintf "%s:%d:%d: %s" diagnostic.location.filename
              diagnostic.location.position.line
              diagnostic.location.position.column diagnostic.message,
            diagnostic.hint )
  in
  let one =
    ( "T.nite",
      "module T exposing (one)\n\
       ## One.\n\
       ##\n\
       ## ```\n\
       ## T.one == 1\n\
       ## ```\n\
       one = 1" )
  in
  check
    (option (pair string (option string)))
    "an example in a script"
    (Some
       ( "main.nite:5:4: this example is in the doc comment of `main`, and a \
          script exposes nothing",
         Some
           "an example is written the way a file that uses the module writes \
            it, and no file can import a script; give the file a header that \
            lists `main`, or name what the block holds if it is not a list of \
            examples, as in ```` ```midnite ````" ))
    (said
       [
         one;
         ( "main.nite",
           "import T\n\
            ## Twice one.\n\
            ##\n\
            ## ```\n\
            ## main == 2\n\
            ## ```\n\
            main = T.one * 2" );
       ]);
  check
    (option (pair string (option string)))
    "a script without one, whose modules have some" None
    (said [ one; ("main.nite", "import T\n## Twice one.\nmain = T.one * 2") ]);
  check
    (option (pair string (option string)))
    "an entry that is a module" None (said [ one ])

(* The names that the pages of [library] show without an example, each with
   its module in front. *)
let without_example library =
  List.concat_map
    (fun (page : Reference.page) ->
      List.filter_map
        (fun (documented : Type_checker.documented) ->
          match Option.map Example.of_doc documented.doc with
          | Some (Ok (_ :: _)) -> None
          | Some (Ok []) | None -> Some (page.name ^ "." ^ documented.name)
          | Some (Error diagnostic) -> fail diagnostic.message)
        page.exposes)
    (library_pages library)

let test_library_examples () =
  let library = Standard_library.modules in
  let program = library_program library in
  (match
     Reference.check_examples ~library program (Reference.of_library program)
   with
  | Ok _ -> ()
  | Error diagnostic ->
      fail
        (Printf.sprintf "%s:%d: %s" diagnostic.location.filename
           diagnostic.location.position.line diagnostic.message));
  (* Every name that the library exposes has at least one. *)
  check (list string) "what the library exposes without an example" []
    (without_example library);
  check (list string) "a library that leaves some out"
    [ "Bool.twice"; "Bool.same?"; "Bool.one" ]
    (without_example
       (with_bool
          "## Nothing much.\n\
           module Bool exposing (Flag, twice, same?, one)\n\
           ## Twice a number, as in `Bool.twice(2) == 4`.\n\
           foreign fun twice(n : Int) : Int\n\
           ## Whether two are the same.\n\
           ##\n\
           ## ```midnite\n\
           ## Bool.same?(Bool.one, Bool.one)\n\
           ## ```\n\
           fun same?(a : Flag, b : Flag) : Bool = True\n\
           one = Flag\n\
           ## The one value.\n\
           ##\n\
           ## ```\n\
           ## Bool.one == Bool.one\n\
           ## ```\n\
           type Flag = Flag"));
  (* The client for --library can supply a value from another public API,
     without a dependency between the modules themselves. *)
  let library =
    with_bool
      {|module Bool exposing (twice)
## ```
## Bool.twice(Bitwise.shift_left(1, ~by = 2)) == 8
## ```
fun twice(n) = n * 2|}
  in
  let program = library_program library in
  (match
     Reference.check_examples ~library program (Reference.of_library program)
   with
  | Ok _ -> ()
  | Error diagnostic -> fail diagnostic.message);
  (* A mistake in an example of the library is in a file of the library. *)
  let library =
    with_bool
      "module Bool exposing (twice)\n\
       ## Twice a number.\n\
       ##\n\
       ## ```\n\
       ## Bool.twice(2) == \"4\"\n\
       ## ```\n\
       foreign fun twice(n : Int) : Int"
  in
  let program = library_program library in
  match
    Reference.check_examples ~library program (Reference.of_library program)
  with
  | Ok _ -> fail "an example of the wrong type was taken"
  | Error diagnostic ->
      check string "the file" "midnite/Bool.nite" diagnostic.location.filename;
      check string "the message"
        "`==` compares two values of the same type, but the left side is an \
         Int and the right side is a String"
        diagnostic.message

let () =
  run "Docs tests"
    [
      ( "the reference",
        [
          test_case "a page for each module" `Quick test_pages;
          test_case "an effect group and its operations" `Quick test_effect_page;
          test_case "a constraint and its implementations" `Quick
            test_constraint_page;
          test_case "a script has none" `Quick test_script_has_no_page;
          test_case "a module with dots in its name" `Quick test_dotted_names;
          test_case "the standard library" `Quick test_library_pages;
          test_case "module history and explicit tags on public entries" `Quick
            test_library_metadata;
          test_case "a mistake in the library" `Quick test_library_error;
          test_case "what a name between backticks leads to" `Quick test_targets;
          test_case "files that would be one" `Quick test_clashes;
        ] );
      ( "examples",
        [
          test_case "in the order of the page" `Quick test_examples_in_order;
          test_case "an example on a public operation" `Quick
            (examples_pass [ clock ]);
          test_case "come back as a file that can be compiled" `Quick
            test_examples_come_back;
          test_case "a script has none" `Quick test_examples_in_a_script;
          test_case "the ones of the standard library" `Quick
            test_library_examples;
          test_case "written the way a file that uses the module writes it"
            `Quick
            (examples_pass
               [
                 ( "Geometry/Shape.nite",
                   "## Shapes.\n\
                    ##\n\
                    ## ```\n\
                    ## Geometry.Shape.area(Geometry.Shape.unit) == 1\n\
                    ## ```\n\
                    module Geometry.Shape exposing (Shape(..), area, unit)\n\
                    ## A shape.\n\
                    ##\n\
                    ## ```\n\
                    ## Geometry.Shape.Square(2) /= Geometry.Shape.unit\n\
                    ## List.map([Geometry.Shape.Square(2)], Geometry.Shape.area)\n\
                    ##   == [4]\n\
                    ## ```\n\
                    type Shape = Square(Int)\n\
                    ## The area.\n\
                    ##\n\
                    ## ```\n\
                    ## Geometry.Shape.area(Geometry.Shape.Square(3)) == 9\n\
                    ## Some(Geometry.Shape.area(Geometry.Shape.unit)) == \
                    List.first([1])\n\
                    ## not List.empty?([Geometry.Shape.unit])\n\
                    ## ```\n\
                    fun area(shape) =\n\
                   \  match shape with\n\
                   \  | Square(side) -> side * side\n\
                   \  end\n\
                    ## The smallest.\n\
                    unit = Square(1)" );
               ]);
          test_case "an Int" `Quick
            (examples_fail_with
               "T.nite:6:4: an example in a doc comment is `True`, but this is \
                an Int"
               (with_example "T.one + 1"));
          test_case "an Int gets a hint" `Quick
            (examples_hint
               "write what the expression gives after `==`, as in \
                `List.length([1, 2]) == 2`; a block of code that is not a list \
                of examples names what it holds, as in ```` ```midnite ````"
               (with_example "T.one + 1"));
          test_case "a String" `Quick
            (examples_fail_with
               "T.nite:6:4: an example in a doc comment is `True`, but this is \
                a String"
               (with_example "Int.to_string(T.one)"));
          test_case "a list" `Quick
            (examples_fail_with
               "T.nite:6:4: an example in a doc comment is `True`, but this is \
                a List<Bool>"
               (with_example "[T.one == 1]"));
          test_case "a value of a type of the module" `Quick
            (examples_fail_with
               "T.nite:6:4: an example in a doc comment is `True`, but this is \
                a T.Size"
               (with_example "T.Big(T.one)"));
          test_case "a function" `Quick
            (examples_fail_with
               "T.nite:6:4: an example in a doc comment is `True`, but this is \
                a function of type `(Int) -> Bool`"
               (with_example "fn (n) -> n == T.one"));
          test_case "a mistake inside one" `Quick
            (examples_fail_with
               "T.nite:6:13: `==` compares two values of the same type, but \
                the left side is an Int and the right side is a String"
               (with_example "T.one == \"one\""));
          test_case "a name without its module" `Quick
            (examples_fail_with
               "T.nite:6:4: there is no value named `one` in scope"
               (with_example "one == 1"));
          test_case "a constructor without its module" `Quick
            (examples_fail_with
               "T.nite:6:4: there is no constructor named `Small`"
               (with_example "Small /= T.Big(1)"));
          test_case "a name without its module gets a hint" `Quick
            (examples_hint "`T` exposes `one`: write `T.one`"
               (with_example "one == 1"));
          test_case "a constructor without its module gets a hint" `Quick
            (examples_hint
               "`T` exposes the constructor `Small`: write `T.Small`"
               (with_example "Small /= T.Big(1)"));
          test_case "a type without its module" `Quick
            (examples_fail_with "T.nite:6:35: there is no type named `Size`"
               (with_example "List.map([T.Small], fn (size : Size) -> 1) == [1]"));
          test_case "a type without its module gets a hint" `Quick
            (examples_hint "`T` exposes the type `Size`: write `T.Size`"
               (with_example "List.map([T.Small], fn (size : Size) -> 1) == [1]"));
          test_case "a function of the library without its module" `Quick
            (examples_hint
               "`List`, `Option` and `Result` each expose a `map`: write \
                `List.map`, `Option.map` or `Result.map`"
               (with_example "map([T.one], Int.to_string) == [\"1\"]"));
          test_case "a module by the end of its name" `Quick
            (examples_fail_with
               "Geometry/Shape.nite:4:4: the module `Shape` is not imported"
               by_the_end_of_its_name);
          test_case "a module by the end of its name gets a hint" `Quick
            (examples_hint
               "an example writes the whole name of a module: write \
                `Geometry.Shape.side`"
               by_the_end_of_its_name);
          test_case "what the module keeps to itself" `Quick
            (examples_fail_with "T.nite:6:6: `T` does not expose `hidden`"
               (with_example "T.hidden == 0"));
          test_case "a type that nothing settles" `Quick
            (examples_fail_with
               "T.nite:6:4: `==` needs a type for `a` in `Option<a>`"
               (with_example "List.first([]) == None"));
          test_case "the example has no top-level name to annotate" `Quick
            (examples_hint
               "give the value a type with `let x : List<Int> = [] in …` and \
                finish the example with a Bool"
               (with_example "[]"));
          test_case "a call that the function does not take" `Quick
            (examples_fail_with
               "T.nite:6:4: this call leaves out `~count` of `List.take`"
               (with_example "List.take([T.one]) == [1]"));
          test_case "another module of the program" `Quick
            (examples_fail_with
               "Drawing.nite:5:4: the module `Shape` is not imported"
               another_module);
          test_case "another module of the program gets a hint" `Quick
            (examples_hint
               "an example sees only the default imports and the module that \
                it documents, `Drawing`"
               another_module);
          test_case "a standard module that is not a default import" `Quick
            (examples_hint
               "an example sees only the default imports and the module that \
                it documents, `T`"
               (with_example "Cli.Success == Cli.Success"));
          test_case "the first mistake of a page, and of the first page" `Quick
            (examples_fail_with
               "A.nite:9:4: an example in a doc comment is `True`, but this is \
                an Int"
               [
                 ( "A.nite",
                   "module A exposing (two, one)\n\
                    ## One.\n\
                    ## ```\n\
                    ## A.one == \"one\"\n\
                    ## ```\n\
                    one = 1\n\
                    ## Two.\n\
                    ## ```\n\
                    ## A.two\n\
                    ## ```\n\
                    two = 2" );
                 ( "B.nite",
                   "## B.\n\
                    ## ```\n\
                    ## B.three\n\
                    ## ```\n\
                    module B exposing (three)\n\
                    import A\n\
                    three = A.one + A.two" );
               ]);
          test_case "what is not an example is not checked" `Quick
            (examples_pass
               [
                 ( "T.nite",
                   "module T exposing (one)\n\
                    ## One, as in `one == \"one\"`.\n\
                    ##\n\
                    ## ```midnite\n\
                    ## fun two() = one + \"one\"\n\
                    ## ```\n\
                    ##\n\
                    ## ```text\n\
                    ## one\n\
                    ## ```\n\
                    one = 1\n\
                    ## Private, and what it shows is not an example.\n\
                    ##\n\
                    ## ```midnite\n\
                    ## hidden == \"zero\"\n\
                    ## ```\n\
                    hidden = 0" );
               ]);
          test_case "an example of what the module keeps to itself" `Quick
            (examples_fail_with
               "T.nite:9:4: this example is in the doc comment of `hidden`, \
                which `T` does not expose"
               kept_to_itself);
          test_case "an example of what the module keeps to itself gets a hint"
            `Quick
            (examples_hint
               "an example is written the way a file that uses the module \
                writes it, and no such file can name `hidden`; list it in the \
                header, or name what the block holds if it is not a list of \
                examples, as in ```` ```midnite ````"
               kept_to_itself);
          test_case "an example of a type that the module keeps to itself"
            `Quick
            (examples_fail_with
               "T.nite:5:4: this example is in the doc comment of `Size`, \
                which `T` does not expose"
               [
                 ( "T.nite",
                   "module T exposing (one)\n\
                    ## A size.\n\
                    ##\n\
                    ## ```\n\
                    ## T.one == 1\n\
                    ## ```\n\
                    type Size = Small | Big\n\
                    ## One.\n\
                    ##\n\
                    ## ```\n\
                    ## T.one == \"one\"\n\
                    ## ```\n\
                    one = 1" );
               ]);
          test_case "an example that is laid out wrongly" `Quick
            (examples_fail_with
               "T.nite:6:4: this line goes on with an example, and no example \
                is above it"
               (with_example "  T.one == 1"));
          test_case "an example that does not parse" `Quick
            (examples_fail_with
               "T.nite:6:12: expected an expression, but found the end of the \
                example"
               (with_example "T.one == "));
        ] );
      ( "markdown",
        [
          test_case "a page" `Quick test_markdown_page;
          test_case "the index" `Quick test_markdown_index;
          test_case "the text is as it was written" `Quick
            test_markdown_keeps_the_text;
          test_case "API metadata and example blocks" `Quick test_tagged_docs;
          test_case "stability of public declarations" `Quick
            test_module_overview;
          test_case "deprecation and migration advice" `Quick
            test_deprecated_docs;
          test_case "the reference of the library has every page" `Quick
            test_library_reference_is_there;
        ] );
      ( "html",
        [
          test_case "a page" `Quick test_html_page;
          test_case "links to other pages" `Quick test_html_links;
          test_case "the text of a doc comment" `Quick test_html_text;
          test_case "the index" `Quick test_html_index;
        ] );
    ]
