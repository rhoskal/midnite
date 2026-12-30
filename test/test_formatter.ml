open Common

let filename = "Test.nite"

let format source =
  match Formatter.format ~filename source with
  | Ok result -> result
  | Error (Input problem) -> Alcotest.fail (Diagnostics.render ~source problem)
  | Error (Internal message) -> Alcotest.fail message

let expect source wanted =
  let actual = format source in
  Alcotest.(check string) "formatted" wanted actual;
  Alcotest.(check string) "unchanged on save" wanted (format actual)

let table () =
  expect
    {|module Support.Table exposing (Row(..), each, row)
import Test
# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a,b>=Row(index:Int,input:a,output:b)
fun row(input,check,~index)=match check(input) with
| Test.Pass -> Test.Pass
| Test.Fail(message) -> Test.Fail("row " <> Int.to_string(index) <> ": " <> message)
| Test.Different(actual,expected) -> Test.Different(actual=Row(index,input,output=actual),expected=Row(index,input,output=expected)) end
fun each(inputs,check)=let fun walk(remaining,~index)=match remaining with
 | [] -> Test.Pass
 | input::rest -> match row(input,check,~index) with
    | Test.Pass -> walk(rest,~index=index+1)
    | failure -> failure end end
 in if List.empty?(inputs) then Test.Fail("empty table") else walk(inputs,~index=0)|}
    {|module Support.Table exposing
    ( Row(..)
    , each
    , row
    )

import Test


# Keep the input alongside each side of a mismatch. A message-only check
# still gets the zero-based index of the first failing row.
type Row<a, b> = Row(index : Int, input : a, output : b)


fun row(input, check, ~index) =
    match check(input) with
    | Test.Pass -> Test.Pass
    | Test.Fail(message) -> Test.Fail("row " <> Int.to_string(index) <> ": " <> message)
    | Test.Different(actual, expected) ->
        Test.Different(
            actual = Row(index, input, output = actual),
            expected = Row(index, input, output = expected)
        )
    end


fun each(inputs, check) =
    let
        fun walk(remaining, ~index) =
            match remaining with
            | [] -> Test.Pass
            | input :: rest ->
                match row(input, check, ~index) with
                | Test.Pass -> walk(rest, ~index = index + 1)
                | failure -> failure
                end
            end
    in
    if List.empty?(inputs) then
        Test.Fail("empty table")
    else
        walk(inputs, ~index = 0)
|}

let exports () =
  expect
    {|## Some tools.
module Tools.Box exposing (map2, Write(..), empty?, Boxed, map10, Box( .. ), map, Comparable(..), empty, _size)
import Zebra exposing (z, Tree(..), a)
import Alpha as A exposing (last, first)
z = 1
type Box = Full | Empty
a = 2|}
    {|## Some tools.
module Tools.Box exposing
    ( Box(..)
    , Boxed
    , Comparable(..)
    , Write(..)
    , _size
    , empty
    , empty?
    , map
    , map10
    , map2
    )

import Zebra exposing (z, Tree(..), a)
import Alpha as A exposing (last, first)


z = 1


type Box =
    | Full
    | Empty


a = 2
|};
  (* A duplicate is a checker error, not an invitation to merge the names. *)
  expect "module M exposing (x, T(..), T, x)"
    {|module M exposing
    ( T(..)
    , T
    , x
    , x
    )
|}

let export_comments () =
  expect
    {|module Shapes exposing ( # the last value
    zoom, # scale the shape
    # all shapes
    Shape(..)
    , area # in square metres
    , # a colour
    Colour
    # opaque
) # exports|}
    {|module Shapes exposing
    ( # a colour
      Colour
      # opaque
    ,
      # all shapes
      Shape(..)
    , area # in square metres
    , # the last value
      zoom # scale the shape
    ) # exports
|}

let starter () =
  expect
    {|module Greeting exposing (hello)

## Greet someone by name, or the world if the name is empty.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## ```
fun hello(name) = let who = if name == "" then "world" else name in "Hello, " <> who <> "!"|}
    {|module Greeting exposing
    ( hello
    )


## Greet someone by name, or the world if the name is empty.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## ```
fun hello(name) =
    let
        who =
            if name == "" then
                "world"
            else
                name
    in
    "Hello, " <> who <> "!"
|}

let steps () =
  expect
    {|fun start() = match List.first(Cli.arguments()) |> Option.and_then(Span.parse) with
 | Some(span) -> wait(span) | None -> Cli.Failure("expected a duration") end
fun project(id,text,~expected)=match Timestamp.parse(text) with
| Err(_) -> Test.Fail("invalid instant: " <> text)
| Ok(instant) -> lookup(id) |> Result.and_then(fn(zone)->TimeZone.to_local(instant, ~zone))
 |> Result.map(fn (local) -> Pair(reading(local.date,local.time), local.offset_seconds)) |> Test.equal(~expected) end|}
    {|fun start() =
    match
        List.first(Cli.arguments())
        |> Option.and_then(Span.parse)
    with
    | Some(span) -> wait(span)
    | None -> Cli.Failure("expected a duration")
    end


fun project(id, text, ~expected) =
    match Timestamp.parse(text) with
    | Err(_) -> Test.Fail("invalid instant: " <> text)
    | Ok(instant) ->
        lookup(id)
        |> Result.and_then(fn (zone) -> TimeZone.to_local(instant, ~zone))
        |> Result.map(
            fn (local) -> Pair(reading(local.date, local.time), local.offset_seconds)
        )
        |> Test.equal(~expected)
    end
|}

let bindings () =
  expect
    {|fun watch() = let original=now() in fn()->now()/=original
fun row(name)=let path=sources<>"/"<>name<>".nite"
 Ok(source)<-File.read(path)|>Result.map_error(Reading)
 description=source|>String.split(~separator="\n")|>summary(~taken=[])
 in if description=="" then Err(NoSummary(path)) else Ok("- ["<>name<>"]("<>name<>".md): "<>description<>"\n")|}
    {|fun watch() =
    let
        original = now()
    in
    fn () -> now() /= original


fun row(name) =
    let
        path = sources <> "/" <> name <> ".nite"
        Ok(source) <-
            File.read(path)
            |> Result.map_error(Reading)
        description =
            source
            |> String.split(~separator = "\n")
            |> summary(~taken = [])
    in
    if description == "" then
        Err(NoSummary(path))
    else
        Ok("- [" <> name <> "](" <> name <> ".md): " <> description <> "\n")
|}

let local_functions () =
  expect
    {|fun finish(ms) = let
 args = [Fixture.work]
 fun play() = handle Cli.run(Command.program) with
  | Cli.arguments() -> args

  | Console.read_line() -> let Unit=Task.sleep(~milliseconds=ms) in Ok("s") end
 fun record() = handle play() with lines=[]
  | Console.write_line(text) -> Pair(Ok(Unit),text::lines) end
 Pair(status, lines) = Task.simulate(record)

 output = List.reverse(lines)
 in Pair(status,output)|}
    {|fun finish(ms) =
    let
        args = [Fixture.work]

        fun play() =
            handle Cli.run(Command.program) with
            | Cli.arguments() -> args
            | Console.read_line() ->
                let
                    Unit = Task.sleep(~milliseconds = ms)
                in
                Ok("s")
            end

        fun record() =
            handle play() with lines = []
            | Console.write_line(text) -> Pair(Ok(Unit), text :: lines)
            end

        Pair(status, lines) = Task.simulate(record)
        output = List.reverse(lines)
    in
    Pair(status, output)
|}

let operators () =
  expect "main=D.(1_025.000e-3*D.from_int(n+1)+-1.00)"
    "main = D.(1_025.000e-3 * D.from_int(n + 1) + -1.00)\n";
  expect "main=Int.Wide.((a+b)^(n+1))" "main = Int.Wide.((a + b) ^ (n + 1))\n";
  expect "main=Q.((a*x+b*y)/(x+y))" "main = Q.((a * x + b * y) / (x + y))\n";
  expect "main=20.0f64*.F.log10(x/.reference)"
    "main = 20.0f64 *. F.log10(x /. reference)\n";
  expect "main=-2.0f64^.-3.0f64^.x+.(-2.0f64)^.x"
    "main = -2.0f64 ^. -3.0f64 ^. x +. (-2.0f64) ^. x\n";
  expect "main=-.x-.(y+.1.0f64)*.z/.-0.0f64"
    "main = -.x -. (y +. 1.0f64) *. z /. -0.0f64\n";
  expect
    {|fun separators?(text,clock)=if String.at(text,~index=10)/=Some('T') or String.at(clock,~index=5)/=Some(':') then False else True
fun describe(error:Error):String=Int.to_string(error.line)<>":"<>Int.to_string(error.column)<>": "<>error.message|}
    {|fun separators?(text, clock) =
    if
        String.at(text, ~index = 10) /= Some('T')
            or String.at(clock, ~index = 5) /= Some(':')
    then
        False
    else
        True


fun describe(error : Error) : String =
    Int.to_string(error.line)
        <> ":"
        <> Int.to_string(error.column)
        <> ": "
        <> error.message
|}

let data () =
  expect
    {|type Change=Updated | Unchanged
limits=[Pair("0001-01-01",-1),Pair("9999-12-31",1),Pair("0001-01-01",-9223372036854775808),Pair("9999-12-31",9223372036854775807)]|}
    {|type Change =
    | Updated
    | Unchanged


limits =
    [ Pair("0001-01-01", -1)
    , Pair("9999-12-31", 1)
    , Pair("0001-01-01", -9223372036854775808)
    , Pair("9999-12-31", 9223372036854775807)
    ]
|};
  expect
    {|limits =
    [ Pair("0001-01-01", -1)
    , Pair("9999-12-31", 1)
    ]|}
    {|limits = [Pair("0001-01-01", -1), Pair("9999-12-31", 1)]
|}

let arguments () =
  expect
    {|fun check_lists(property : (List<Int>) -> Test.Check<a>, ~seed : Int) : Test.Check<Table.Row<List<Int>, a>> =
 Fuzz.check_and_shrink(short_list,property,~smaller=Fuzz.shorter_lists,~seed,~count=512)|}
    {|fun check_lists(
    property : (List<Int>) -> Test.Check<a>,
    ~seed : Int
) : Test.Check<Table.Row<List<Int>, a>> =
    Fuzz.check_and_shrink(
        short_list,
        property,
        ~smaller = Fuzz.shorter_lists,
        ~seed,
        ~count = 512
    )
|}

let annotations () =
  expect
    {|import Tools.Io as Io exposing(Clock(..),now)

import Test
type Ring<a>= Ring(value:a,next:Option<Ring<a>>)
foreign   type Float64
foreign effect System
constraint Code<a>=fun encode(value:a):String end
foreign fun load(path:String) uses Io.Read : Result<String,Int>
implement Eq for Ring<a> where a: Eq # compare the fields
implement Code for Ring<a> where a:Io.Code=encode_ring
fun apply(f:(Int)uses e->a)uses e:a where e fits(Io.Read,rest)=f(1)
effect Store=fun get():Int fun put(~value:Int):Unit end
fun run()=handle work() with n=0|get()->Pair(n,n)|put(x)->Pair(Unit,x)end|}
    {|import Tools.Io as Io exposing (Clock(..), now)

import Test


type Ring<a> = Ring(value : a, next : Option<Ring<a>>)


foreign type Float64


foreign effect System


constraint Code<a> =
    fun encode(value : a) : String
end


foreign fun load(path : String) uses Io.Read : Result<String, Int>


implement Eq for Ring<a> where a : Eq # compare the fields


implement Code for Ring<a> where a : Io.Code = encode_ring


fun apply(f : (Int) uses e -> a) uses e : a where e fits (Io.Read, rest) =
    f(1)


effect Store =
    fun get() : Int

    fun put(~value : Int) : Unit
end


fun run() =
    handle work() with n = 0
    | get() -> Pair(n, n)
    | put(x) -> Pair(Unit, x)
    end
|}

let syntax () =
  expect
    {|numbers:List<Int>= [0xCA_FE,0b101,-9223372036854775808]
fun f(n,~x)=let Some(y)<-a Pair(z,_)=b in call(n<-1,n>=-3,-1.0f64,- 0.0f64,~x,~y=y)
fun g(x)=if not x then (1+2)*3 else if y then -2^3^4 else --5
p=(make)(1).field |> ((step(~label="\u{41}")))
q=Point(..p,x,y=(n))
r=match a with|(("--"))<>flag::rest->flag|[M.P(x=first,y=_),-1]->first|_->'\n' end|}
    {|numbers : List<Int> = [0xCA_FE, 0b101, -9223372036854775808]


fun f(n, ~x) =
    let
        Some(y) <- a
        Pair(z, _) = b
    in
    call(n < -1, n >= -3, -1.0f64, -0.0f64, ~x, ~y = y)


fun g(x) =
    if not x then
        (1 + 2) * 3
    else if y then
        -2 ^ 3 ^ 4
    else
        --5


p =
    (make)(1).field
    |> ((step(~label = "\u{41}")))


q = Point(..p, x, y = (n))


r =
    match a with
    | (("--")) <> flag :: rest -> flag
    | [M.P(x = first, y = _), -1] -> first
    | _ -> '\n'
    end
|}

let comments () =
  expect "" "";
  expect "  \t\r\n \r\n" "";
  expect "\n  # first  \n\n\n### last\t" "# first  \n\n### last\t\n";
  expect
    {|fun size(item) = match item with
| Some(s) -> # Count characters.
 String.length(s)

| None -> 0 # Nothing to count.
end|}
    {|fun size(item) =
    match item with
    | Some(s) -> # Count characters.
        String.length(s)
    | None -> 0 # Nothing to count.
    end
|};
  expect
    {|type T = # the options
# first
A|B
xs=[1 # one
,2]
ys=[1, # one
2]
fun f(x)=x # start
|>step( # no arguments
) # end
# still here|}
    {|type T = # the options
    # first
    | A
    | B


xs =
    [ 1 # one
    , 2
    ]


ys =
    [
        1, # one
        2
    ]


fun f(x) =
    x # start
    |> step( # no arguments
    ) # end
# still here
|}

let doc_margins () =
  expect
    {|  ## Read the arguments.
effect Arguments =
  ## The arguments in order.
  ##
  ## ```
  ## handle Cli.arguments() with
  ##   | Cli.arguments() -> ["--name", "Ada"]
  ##   end == ["--name", "Ada"]
  ## ```
    fun arguments() : List<String>
end
constraint Code<a> =
## Encode a value.
      ##   Keep this indentation.
fun encode(value:a):String
end|}
    {|## Read the arguments.
effect Arguments =
    ## The arguments in order.
    ##
    ## ```
    ## handle Cli.arguments() with
    ##   | Cli.arguments() -> ["--name", "Ada"]
    ##   end == ["--name", "Ada"]
    ## ```
    fun arguments() : List<String>
end


constraint Code<a> =
    ## Encode a value.
    ##   Keep this indentation.
    fun encode(value : a) : String
end
|};
  expect "\t## Text.  \r\n ##\r\n  ## More.\t\r\nx=1"
    "## Text.  \r\n##\r\n## More.\t\r\nx = 1\r\n"

let protected_text () =
  let uniform =
    [
      "## A page.";
      "## ```";
      {|## """|};
      "##   leaf";
      {|##   """ == "leaf"|};
      "## ```";
    ]
  in
  expect
    ("  " ^ String.concat "\n  " uniform ^ "\ntext=1")
    (String.concat "\n" uniform ^ "\ntext = 1\n");
  let docs =
    "  ## An example.  \r\n\
     ## ```\r\n\
     ## \"\"\"\r\n\
    \  ##   leaf\r\n\
     ##   \"\"\" == \"  leaf\"\r\n\
     ## ```\r\n"
  in
  expect (docs ^ "text=\"  leaf\"") (docs ^ "text = \"  leaf\"\r\n");
  let literal = "\"\"\"\r\n  # not a comment  \r\n  \"\"\"" in
  expect
    ("fun f()=foo(" ^ literal ^ ", 1) # last  \n")
    ("fun f() =\n    foo(\n        " ^ literal
   ^ ",\n        1\n    ) # last  \n");
  expect "x=1\r\n\r\ny=2" "x = 1\r\n\r\n\r\ny = 2\r\n";
  expect "x=1\r\ny=2\n" "x = 1\n\n\ny = 2\n"

let width () =
  let comment = "# " ^ String.make 100 'x' in
  expect ("x=1 " ^ comment) ("x = 1 " ^ comment ^ "\n");
  let inner =
    "fun inner(first,second)uses \
     File.Read,Console.Write,Task.Wait:Result<List<String>,Error> where \
     a:Eq=first"
  in
  expect inner
    {|fun inner(
    first,
    second
) uses File.Read, Console.Write, Task.Wait : Result<List<String>, Error> where a : Eq =
    first
|};
  expect
    ("fun outer(x)=let " ^ inner ^ " in inner(x,x)")
    {|fun outer(x) =
    let
        fun inner(first, second)
                uses File.Read, Console.Write, Task.Wait
                : Result<List<String>, Error>
                where a : Eq =
            first
    in
    inner(x, x)
|};
  let count n = String.concat "" (List.init n (fun _ -> "λ")) in
  let arm width frame head next =
    let value = "\"" ^ count (width - String.length (head ^ " \"\"")) ^ "\"" in
    let gap = if width <= 88 then " " else "\n        " in
    expect
      ("fun f()=" ^ frame ^ head ^ value ^ next ^ " end")
      ("fun f() =\n    " ^ frame ^ "\n" ^ head ^ gap ^ value ^ "\n" ^ next
     ^ "\n    end\n")
  in
  List.iter
    (fun width ->
      let a = "\"" ^ count (width - String.length "    echo(\"\", b)") ^ "\"" in
      let call = "echo(" ^ a ^ ", b)" in
      let wanted =
        if width <= 88 then call
        else "echo(\n        " ^ a ^ ",\n        b\n    )"
      in
      expect ("fun f()=" ^ call) ("fun f() =\n    " ^ wanted ^ "\n");
      arm width "match x with" "    | Some(_) ->" "    | None -> \"\"";
      arm width "handle job() with" "    | read() ->" "    | close() -> Unit")
    [ 87; 88; 89 ];
  (* Just the comma after the inner call takes this line over the target. *)
  let x = "\"" ^ String.make 72 'a' ^ "\"" in
  expect
    ("fun f() = outer(inner(" ^ x ^ "), b)")
    ("fun f() =\n    outer(\n        inner(\n            " ^ x
   ^ "\n        ),\n        b\n    )\n")

let refuse () =
  List.iter
    (fun (source, candidate) ->
      match Formatter.verify ~filename ~source candidate with
      | Error (Internal _) -> ()
      | _ ->
          Alcotest.failf "accepted unsafe candidate: %S for %S" candidate source)
    [
      ("a=1", "a = 2\n");
      ("a=1", "a =\n");
      ("a=1", "a=1\n");
      ("a=0x10", "a = 16\n");
      ("a=(1)", "a = 1\n");
      ("a=f(~x)", "a = f(~x = x)\n");
      ("a=1 # hi", "a = 1\n# hi\n");
      ("a=[1, # first\n2]", "a =\n    [ 1 # first\n    , 2\n    ]\n");
      ("a=1 type T=T", "type T = T\n\n\na = 1\n");
      ( "module M exposing (z, A)",
        "module M exposing\n    ( z\n    , A\n    )\n" );
      ( "module M exposing (z, A(..))",
        "module M exposing\n    ( A\n    , z\n    )\n" );
      ("module M exposing (x, x)", "module M exposing\n    ( x\n    )\n");
      ( "module M exposing (z, # z\nA)",
        "module M exposing\n    ( A # z\n    , z\n    )\n" );
      ("import M exposing (z, A)", "import M exposing (A, z)\n");
      ("  ## Text.  \nx=1", "## Text.\nx = 1\n");
      ( {|## A page.
## ```
## """
  ##   leaf
##   """ == "  leaf"
## ```
x=1|},
        {|## A page.
## ```
## """
##   leaf
##   """ == "  leaf"
## ```
x = 1
|}
      );
      ("type T=|A|B", "type T =\n    A\n    | B\n");
    ];
  List.iter
    (fun source ->
      match Formatter.format ~filename source with
      | Error (Input _) -> ()
      | _ -> Alcotest.failf "accepted %S" source)
    [ "# \xff"; "fun fail(x) ="; "## No.\n\nx=1"; "type T = | Only" ]

let variants () =
  let source =
    {|module M exposing (f, A(..), b, Z(..))
import X as Y exposing (T)
type A<a>=B(a) | C
fun f(p,~x)=let Ok(y)<-read(x) z=f(y,~x=x) in match [p,z] |> next() with | B(a)::rest -> a + y * 3 | _ -> if x then z else -1 end|}
  in
  let parse = Frontend.Parser.parse_program ~filename in
  let _, tokens =
    Result.get_ok (Frontend.Parser.parse_written ~filename source)
  in
  let tried = ref 0 in
  List.iter
    (fun (w : Frontend.Parser.written) ->
      let i = w.token.location.span.start in
      List.iter
        (fun gap ->
          let variant =
            String.sub source 0 i ^ gap
            ^ String.sub source i (String.length source - i)
          in
          if Result.is_ok (parse variant) then begin
            incr tried;
            let text = format variant in
            if format text <> text then
              Alcotest.failf "unstable variant: %s" variant
          end)
        [ " \t "; "\n\n"; " # trailing\n"; "\n# above\n" ])
    tokens;
  Alcotest.(check bool) "mutated legal gaps" true (!tried > 250)

let generated () =
  let rng = Random.State.make [| 94 |] in
  let rec expr depth =
    if depth = 0 then "x"
    else
      let next () = expr (depth - 1) in
      let pair prefix sep suffix =
        let a = next () in
        prefix ^ a ^ sep ^ next () ^ suffix
      in
      match Random.State.int rng 9 with
      | 0 -> pair "[" "," "]"
      | 1 -> pair "(if ok then " " else " ")"
      | 2 -> pair "(match x with | Some(y) -> " " | None -> " " end)"
      | 3 -> "(handle job() with|Clock.now()->" ^ next () ^ " end)"
      | 4 -> pair "(let a=" " in " ")"
      | 5 -> pair "(" " ^ " ")"
      | 6 -> pair "(" " <> " ")"
      | 7 -> pair "call(" ",~other=" ")"
      | _ -> "(" ^ next () ^ " |> List.map(fn(x)->x+1))"
  in
  for _ = 1 to 100 do
    let source = "fun generated(x)=" ^ expr 5 in
    let text = format source in
    if format text <> text then Alcotest.failf "unstable: %s" source
  done

let large () =
  let chain op = "v=" ^ String.concat op (List.init 3000 (fun _ -> "x")) in
  List.iter
    (fun source ->
      let text = format source in
      Alcotest.(check bool) "stable" true (text = format text))
    [
      chain " + ";
      chain " <> ";
      "v=x" ^ String.concat "" (List.init 3000 (fun _ -> " |> f()"));
      "v=" ^ String.make 300 '(' ^ "x" ^ String.make 300 ')';
    ];
  List.iter
    (fun (name, source) ->
      let text = format source in
      Alcotest.(check bool) name true (text = format text))
    Standard_library.modules

let () =
  let test name = Alcotest.test_case name `Quick in
  Alcotest.run "formatter"
    [
      ( "layout",
        [
          test "whole module" table;
          test "order module exports only" exports;
          test "starter" starter;
          test "pipelines" steps;
          test "bindings" bindings;
          test "space around local functions" local_functions;
          test "operators" operators;
          test "data and edits" data;
          test "argument lists" arguments;
          test "signatures and effects" annotations;
          test "syntax and grouping" syntax;
          test "88-character margin" width;
        ] );
      ( "safety",
        [
          test "comments" comments;
          test "comments travel with exports" export_comments;
          test "doc comments follow their declaration" doc_margins;
          test "verbatim regions" protected_text;
          test "refuse unsafe output" refuse;
          test "legal token gaps" variants;
          test "generated expressions" generated;
          test "large inputs and embedded library" large;
        ] );
    ]
