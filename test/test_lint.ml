open Alcotest
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> fail d.message

let lint source =
  let library = Standard_library.modules in
  let files =
    Frontend.Loader.load ~library ~path:"main.nite" ~source
      ~files:{ read = (fun _ -> Error "missing"); list = (fun _ -> []) }
    |> get
  in
  let program = get (Type_checker.check_program ~library files) in
  Lint.check (List.hd (List.rev program.modules))

let predicate name = ("predicate-suffix", name)
let unused name = ("unused-parameter", name)

let findings expected source () =
  let at (f : Lint.finding) =
    let span = f.diagnostic.location.span in
    (Lint.id f.rule, String.sub source span.start (span.stop - span.start))
  in
  check (list (pair string string)) source expected (List.map at (lint source))

let rename ~clash source () =
  let hint =
    if clash then
      "`empty?` would clash with another name; choose a different name ending \
       in `?`"
    else "rename `empty` to `empty?` and update its uses"
  in
  match lint source with
  | [ { rule = Predicate_suffix; diagnostic } ] ->
      check (option string) source (Some hint) diagnostic.hint
  | _ -> fail "expected a single predicate"

let library_findings library =
  let program = get (Docs.Reference.library_program ~library) in
  List.concat_map
    (fun (file : Type_checker.checked) ->
      if file.standard then Lint.check file else [])
    program.modules

let () =
  run "Lint"
    [
      ( "predicate-suffix",
        [
          test_case "inferred, constrained, higher-order and recursive" `Quick
            (findings
               (List.map predicate [ "same"; "all"; "even"; "odd" ])
               {|fun same(a, b) = a == b
fun all(xs, f) = List.all?(xs, f)
fun even(n) = if n == 0 then True else odd(n - 1)
fun odd(n) = if n == 0 then False else even(n - 1)
main = 0|});
          test_case "operations, effectful functions and constraint members"
            `Quick
            (findings
               (List.map predicate [ "current"; "live"; "allowed" ])
               {|effect Status = fun current(id : Int) : Bool end
fun live(n) = current(n)
constraint Allowed<a> = fun allowed(item : a) : Bool end
main = 0|});
          test_case "a local result settles through a capture; names can repeat"
            `Quick
            (findings
               [ predicate "read" ]
               {|fun choose(flag) = let fun read() = flag in if read() then 1 else 0
fun other() = let fun read() = 42 in read()
main = choose(True)|});
          test_case "a local function in a value" `Quick
            (findings
               [ predicate "above" ]
               "main = let fun above(n) = n > 0 in List.filter([1], above)");
          test_case "only a named function with a direct Bool result" `Quick
            (findings []
               {|fun identity(x) = x
fun invoke(f, x) = f(x)
fun make(n) = fn (x) -> x > n
fun maybe(x) = Some(x == 0)
fun positive?(n) = n > 0
check = positive?
main = let fun keep(x) = x in invoke(identity, keep(True))|});
          test_case "foreign signature, not its parameters" `Quick (fun () ->
              let library =
                [
                  ( "Bool",
                    "module Bool exposing (valid)\n\
                     foreign fun valid(n : Int) : Bool" );
                ]
              in
              match library_findings library with
              | [ { rule = Predicate_suffix; _ } ] -> ()
              | _ -> fail "expected a foreign predicate");
          test_case "a name already in the module" `Quick
            (rename ~clash:true
               "fun empty() = True\nfun empty?() = empty()\nmain = 0");
          test_case "an unqualified import" `Quick
            (rename ~clash:true
               "import List exposing (empty?)\nfun empty() = True\nmain = 0");
          test_case "a later local declaration" `Quick
            (rename ~clash:true
               "main = let fun empty() = True fun empty?() = empty() in \
                empty?()");
          test_case "a disjoint scope and a qualified import don't conflict"
            `Quick
            (rename ~clash:false
               {|fun a() = let fun empty?() = False in if empty?() then 1 else 0
main = let fun empty(xs) = List.empty?(xs) in empty([])|});
        ] );
      ( "unused-parameter",
        [
          test_case "top-level, local and anonymous; only `_` discards" `Quick
            (findings
               (List.map unused [ "_extra"; "spare"; "ignored" ])
               {|fun build(initial, _extra : Int) =
    let fun add(n, spare) = initial + n in
    fn (_, x, ignored, _) -> add(x, 0)
main = 0|});
          test_case "fields, labels and qualified names aren't uses" `Quick
            (findings
               (List.map unused [ "value"; "count"; "round" ])
               {|type Box = Box(value : Int)
fun read(b, value) = b.value
fun fixed(count) = String.take("abc", ~count = 1)
fun one(round) = Float.round(1.0)
main = 0|});
          test_case "puns, pipelines, forwarding and captures" `Quick
            (findings []
               {|fun take(text, count) = text |> String.take(~count)
fun show(text) = fn () -> "hello " <> text
fun repeat(x) = repeat(x)
fun use(f) = List.map([1], fn (n) -> f(n))
main = (fn (_, _) -> 1)(2, 3)|});
          test_case "parameters in sibling functions are independent" `Quick
            (findings
               [ unused "x" ]
               "main = Pair((fn (x) -> 0)(2), (fn (x) -> x)(1))");
        ] );
      ( "recursive-equality",
        [
          test_case "the implementing function can itself be generic" `Quick
            (findings
               [ ("recursive-equality", "x == y") ]
               {|type Count = Count(Int)
implement Eq for Count = same?
fun same?(x, y) = x == y
main = 0|});
          test_case "an inequality reverses the same comparison" `Quick
            (findings
               [ ("recursive-equality", "right /= left") ]
               {|type Count = Count(Int)
fun equal?(left : Count, right : Count) = not (right /= left)
implement Eq for Count = equal?
main = 0|});
          test_case "smaller arguments and unrelated predicates are fine" `Quick
            (findings []
               {|type Count = Zero | More(Count)
implement Eq for Count = compare?
fun compare?(x, y) =
    match Pair(x, y) with
    | Pair(More(a), More(b)) -> a == b
    | Pair(Zero, Zero) -> True
    | _ -> False
    end
fun equal?(x : Count, y : Count) = x == y
main = 0|});
        ] );
      ( "library",
        [
          test_case "the embedded standard library is clean" `Quick (fun () ->
              let describe (f : Lint.finding) =
                Common.Location.to_string f.diagnostic.location
                ^ ": " ^ f.diagnostic.message
              in
              check (list string) "findings" []
                (List.map describe (library_findings Standard_library.modules)));
        ] );
    ]
