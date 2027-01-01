open Alcotest
open Frontend
open Semantics

(* Check a program of several files, which are held in memory: each is its
   name and its text, the entry is the last, and the standard library is the
   real one unless [library] is another. The loader finds the others from the
   imports, so a file that nothing imports is not part of the program. *)
let load_files ~library files =
  let entry, source = List.nth files (List.length files - 1) in
  Loader.load ~library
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
    ~path:entry ~source

let check_files ?(library = Standard_library.modules) ?runs files =
  Result.bind
    (load_files ~library files)
    (Type_checker.check_program ?runs ~library)

(* The last of the files of a program, which is its entry. *)
let entry (program : Type_checker.program) =
  match List.rev program.modules with
  | entry :: _ -> entry
  | [] -> fail "a program without files"

let check_source source =
  Result.map entry (check_files [ ("test.nite", source) ])

let checked source =
  match check_source source with
  | Ok checked -> checked
  | Error diagnostic -> fail diagnostic.message

let diagnostic source =
  match check_source source with
  | Ok _ -> fail ("expected a type error for: " ^ source)
  | Error diagnostic -> diagnostic

(* [source] type checks and its [main] has type [expected]. *)
let accepts expected source () =
  check string source expected
    (Type_checker.string_of_ty (Option.get (checked source).main_type))

(* Check the actual text of each span as well as its position and label. *)
let check_related files expected related =
  let describe (r : Common.Diagnostics.related) =
    let { Common.Location.filename; span; _ } = r.location in
    let text =
      String.sub (List.assoc filename files) span.start (span.stop - span.start)
    in
    (Common.Location.to_string r.location, text, r.message)
  in
  check
    (list (triple string string string))
    "related locations" expected
    (List.map describe related)

let in_test (position, text, message) = ("test.nite:" ^ position, text, message)

(* [source] is rejected with [expected], written "line:column: message". *)
let rejects ?related expected source () =
  let diagnostic = diagnostic source in
  Option.iter
    (fun other ->
      check_related
        [ ("test.nite", source) ]
        [ in_test other ]
        diagnostic.related)
    related;
  check string source expected
    (Printf.sprintf "%d:%d: %s" diagnostic.location.position.line
       diagnostic.location.position.column diagnostic.message)

let hints expected source () =
  check (option string) source (Some expected) (diagnostic source).hint

(* [source] is rejected, and the diagnostic carries no hint. *)
let has_no_hint source () =
  check (option string) source None (diagnostic source).hint

(* [source] type checks and its top-level declaration [name] has type
   [expected]. *)
let has_type name expected source () =
  check string source expected
    (Type_checker.string_of_ty (List.assoc name (checked source).types))

(* The declarations of [source], as [midnite check] prints them. *)
let signatures expected source () =
  check (list string) source expected (Type_checker.signatures (checked source))

(* The module [module_name] of the standard library exposes the functions
   [expected] and no others, each with its type as a file that passes it
   along sees it. [constructors] are those of the types it exposes. *)
let library_functions ?(constructors = []) module_name expected () =
  let import =
    if List.mem_assoc module_name Loader.defaults then ""
    else Printf.sprintf "import %s\n" module_name
  in
  List.iter
    (fun (name, ty) ->
      let source =
        Printf.sprintf "%sfun it() = %s.%s\nmain = 1" import module_name name
      in
      check (list string) source
        [ Printf.sprintf "fun it() : %s" ty; "main : Int" ]
        (Type_checker.signatures (checked source)))
    expected;
  let exposed =
    List.find_map
      (fun (file : Type_checker.checked) ->
        if file.standard && file.name = Some module_name then file.exposed
        else None)
      (match check_files [ ("test.nite", import ^ "main = 1") ] with
      | Ok program -> program.modules
      | Error diagnostic -> fail diagnostic.message)
  in
  check
    (option (list string))
    "what the module exposes"
    (Some (List.sort compare (constructors @ List.map fst expected)))
    (Option.map (List.sort compare) exposed)

(* A library convention, not a condition on user declarations. Check private
   helpers too. A pair of peers is positional even when both are jobs. A
   single callback applied to the subject is positional, but callbacks with
   different jobs need names, as in [Task.ensure(job, ~cleanup)]. *)
let test_library_argument_roles () =
  let callback (p : Ast.param) =
    match p.annotation with
    | Some { node = TypeFunction _; _ } -> true
    | _ -> false
  in
  let positional module_name name (params : Ast.param list) =
    match (module_name, name) with
    (* Parts or settings, with no subject to pipe in. *)
    | "Date", ("from_parts" | "day_number")
    | "Float", "atan2"
    | "Http", ("request" | "parse_target")
    | "List", ("range" | "range_onto")
    | "Timestamp", ("from_utc" | "from_counts")
    | "TimeZone", ("resolve" | "seconds")
    | "Task", ("sleep" | "delay")
    | "Http.Server", "local" ->
        0
    (* The checked counterpart of [^] takes its operands in order. *)
    | "Numeric", "power" -> 2
    | _ -> (
        match params with
        | l :: r :: _ when l.name.node = "left" && r.name.node = "right" -> 2
        | subject :: f :: rest
          when (not (callback subject))
               && callback f
               && not (List.exists callback rest) ->
            2
        | _ -> 1)
  in
  let checked = ref 0 in
  List.iter
    (fun (module_name, source) ->
      match Parser.parse_program ~filename:(module_name ^ ".nite") source with
      | Error diagnostic -> fail diagnostic.message
      | Ok program ->
          let operation (op : Ast.operation) = (op.name.node, op.params) in
          let functions =
            List.filter_map
              (fun (decl : Ast.decl) ->
                match decl.node with
                | Function { name; params; _ } -> Some (name.node, params)
                | Value _ -> None)
              program.declarations
            @ List.map
                (fun (foreign : Ast.foreign_decl) ->
                  (foreign.name.node, foreign.params))
                program.foreign
            @ List.concat_map
                (fun (group : Ast.effect_decl) ->
                  List.map operation group.operations)
                program.effects
            @ List.map
                (fun (c : Ast.capability) -> operation c.member)
                program.capabilities
          in
          List.iter
            (fun (name, params) ->
              incr checked;
              let count = positional module_name name params in
              List.iteri
                (fun i (p : Ast.param) ->
                  if Option.is_none p.annotation then
                    failf "%s.%s has a parameter without its type" module_name
                      name;
                  check bool
                    (Printf.sprintf "%s.%s names %s" module_name name
                       p.name.node)
                    (i >= count) p.named)
                params)
            functions)
    Standard_library.modules;
  check bool "the functions of the library were looked at" true (!checked > 70)

(* A value that goes through one function and then another is a pipeline in
   the library, [text |> trim_start() |> trim_end()], so no call of a function
   has a call of one as its first argument, nor a pipeline. One call is a
   call. A constructor is no step of a pipeline: [Some(as_int(text))] holds
   what the call gives. *)
let test_library_pipes_through_two_calls () =
  let is_function (callee : Ast.expr) =
    match callee.node with
    | Var _ | QualifiedVar _ -> true
    | Number _ | String _ | Char _ | List _ | Constructor _
    | QualifiedConstructor _ | Unary _ | Binary _ | Call _ | Pipe _ | Access _
    | Update _ | If _ | Let _ | Lambda _ | Match _ | Handle _ ->
        false
  in
  let checked = ref 0 in
  let rec look (expr : Ast.expr) =
    (match expr.node with
    | Call (callee, Positional first :: _) when is_function callee ->
        incr checked;
        check bool
          (Common.Location.to_string expr.location
          ^ ": the first argument of this call is a call, which a pipeline \
             writes in the order it happens")
          false
          (match first.node with
          | Call (inner, _) -> is_function inner
          | Pipe _ -> true
          | _ -> false)
    | _ -> ());
    List.iter look (Ast.children expr)
  in
  List.iter
    (fun (module_name, source) ->
      match Parser.parse_program ~filename:(module_name ^ ".nite") source with
      | Error diagnostic -> fail diagnostic.message
      | Ok program ->
          List.iter
            (fun (decl : Ast.decl) ->
              match decl.node with
              | Function { body; _ } | Value { body; _ } -> look body)
            program.declarations)
    Standard_library.modules;
  check bool "the calls of the library were looked at" true (!checked > 30)

(* What [library] exposes and has no doc comment for, each as [Module.name],
   and each module that has none above its header as its name alone. *)
let undocumented library =
  let program =
    match Docs.Reference.library_program ~library with
    | Ok program -> program
    | Error diagnostic -> fail diagnostic.message
  in
  let names (page : Docs.Reference.page) =
    (if page.doc = None then [ page.name ] else [])
    @ List.filter_map
        (fun (item : Type_checker.documented) ->
          if item.doc = None then Some (page.name ^ "." ^ item.name) else None)
        page.exposes
  in
  List.concat_map names (Docs.Reference.of_library program)

(* Check the whole reference, including every operation of an exposed group. *)
let test_library_is_documented () =
  check (list string) "what the library exposes without a doc comment" []
    (undocumented Standard_library.modules);
  check (list string) "a library that leaves some out"
    [ "Unit"; "Unit.Unit"; "Unit.twice"; "Unit.one"; "Unit.Write"; "Unit.send" ]
    (undocumented
       [
         ( "Unit",
           "module Unit exposing (Unit(..), twice, same, one, Write(..))\n\
            effect Write = fun send(text : String) : Unit end\n\
            foreign fun twice(n : Int) : Int\n\
            ## Whether two are the same.\n\
            fun same(a : Unit, b : Unit) : Bool = True\n\
            one = Unit\n\
            ## Private, so nobody asks for this one.\n\
            fun hidden() = 1\n\
            # Not a doc comment.\n\
            type Unit = Unit" );
       ])

(* A call that omits one label is told the name, and the corrected call works. *)
let test_library_calls_say_the_name () =
  List.iter
    (fun (function_name, name, without, with_name) ->
      let source call = Printf.sprintf "fun it() = %s\nmain = 1" call in
      check string without
        (Printf.sprintf "the argument `%s` of `%s` is passed by name" name
           function_name)
        (diagnostic (source without)).message;
      check (option string) without
        (Some (Printf.sprintf "write `~%s = …`" name))
        (diagnostic (source without)).hint;
      ignore (checked (source with_name)))
    [
      ("List.at", "index", "List.at([1], 0)", "List.at([1], ~index = 0)");
      ( "List.contains?",
        "element",
        "List.contains?([1], 1)",
        "List.contains?([1], ~element = 1)" );
      ( "List.fold",
        "initial",
        "List.fold([1], 0, fn (sum, n) -> sum + n)",
        "List.fold([1], fn (sum, n) -> sum + n, ~initial = 0)" );
      ("List.take", "count", "List.take([1], 1)", "List.take([1], ~count = 1)");
      ("List.drop", "count", "List.drop([1], 1)", "List.drop([1], ~count = 1)");
      ( "List.range",
        "from",
        "List.range(1, ~through = 5)",
        "List.range(~from = 1, ~through = 5)" );
      ( "List.join",
        "separator",
        "List.join([\"a\"], \", \")",
        "List.join([\"a\"], ~separator = \", \")" );
      ( "Bytes.at",
        "index",
        "Bytes.at(Bytes.empty(), 0)",
        "Bytes.at(Bytes.empty(), ~index = 0)" );
      ( "Bytes.take",
        "count",
        "Bytes.take(Bytes.empty(), 1)",
        "Bytes.take(Bytes.empty(), ~count = 1)" );
      ( "Bytes.drop",
        "count",
        "Bytes.drop(Bytes.empty(), 1)",
        "Bytes.drop(Bytes.empty(), ~count = 1)" );
      ( "String.at",
        "index",
        "String.at(\"ab\", 0)",
        "String.at(\"ab\", ~index = 0)" );
      ( "String.take",
        "count",
        "String.take(\"ab\", 1)",
        "String.take(\"ab\", ~count = 1)" );
      ( "String.drop",
        "count",
        "String.drop(\"ab\", 1)",
        "String.drop(\"ab\", ~count = 1)" );
      ( "String.pad_start",
        "width",
        "String.pad_start(\"7\", 3, ~fill = '0')",
        "String.pad_start(\"7\", ~width = 3, ~fill = '0')" );
      ( "String.pad_end",
        "width",
        "String.pad_end(\"7\", 3, ~fill = '0')",
        "String.pad_end(\"7\", ~width = 3, ~fill = '0')" );
      ( "String.split",
        "separator",
        "String.split(\"a,b\", \",\")",
        "String.split(\"a,b\", ~separator = \",\")" );
      ( "String.replace",
        "each",
        "String.replace(\"ab\", \"a\", ~by = \"b\")",
        "String.replace(\"ab\", ~each = \"a\", ~by = \"b\")" );
      ( "String.contains?",
        "part",
        "String.contains?(\"ab\", \"a\")",
        "String.contains?(\"ab\", ~part = \"a\")" );
      ( "String.starts_with?",
        "prefix",
        "String.starts_with?(\"ab\", \"a\")",
        "String.starts_with?(\"ab\", ~prefix = \"a\")" );
      ( "String.ends_with?",
        "suffix",
        "String.ends_with?(\"ab\", \"b\")",
        "String.ends_with?(\"ab\", ~suffix = \"b\")" );
      ( "String.repeat",
        "times",
        "String.repeat(\"ab\", 2)",
        "String.repeat(\"ab\", ~times = 2)" );
      ( "Option.with_default",
        "fallback",
        "Option.with_default(Some(1), 0)",
        "Option.with_default(Some(1), ~fallback = 0)" );
      ( "Result.with_default",
        "fallback",
        "Result.with_default(Ok(1), 0)",
        "Result.with_default(Ok(1), ~fallback = 0)" );
    ]

(* [source] type checks, and [midnite check] prints [expected] for its
   function [name]: the signature in full, constraints included. *)
let has_signature name expected source () =
  let prefix = Printf.sprintf "fun %s(" name in
  match
    List.find_opt
      (String.starts_with ~prefix)
      (Type_checker.signatures (checked source))
  with
  | Some line -> check string source expected line
  | None -> fail ("there is no function named " ^ name)

let checked_files ?library ?runs files =
  match check_files ?library ?runs files with
  | Ok program -> program
  | Error diagnostic -> fail diagnostic.message

let test_entry ?(exposing = "it") body =
  let source =
    Printf.sprintf "module SizeTest exposing (%s)\nimport Test\n%s" exposing
      body
  in
  [ ("test/SizeTest.nite", source) ]

let test_suite () =
  let source =
    {|module SizeTest exposing (second, first)
import Test as T exposing (Check(..))
fun first() = T.equal([Some('a')], ~expected = [])
fun second() : Check<Unit> = Pass|}
  in
  let program = checked_files [ ("test/SizeTest.nite", source) ] in
  check
    (list (triple string int string))
    "header order, location and mismatch type"
    [
      ("SizeTest.second", 4, "Unit"); ("SizeTest.first", 3, "List<Option<Char>>");
    ]
    (List.map
       (fun (test : Type_checker.test) ->
         ( Type_checker.test_id test,
           test.written_at.position.line,
           Type_checker.string_of_ty test.payload ))
       program.tests);
  let application = checked_files [ ("src/SizeTest.nite", source) ] in
  check int "a suffix alone doesn't make a suite" 0
    (List.length application.tests);
  let client =
    checked_files
      [
        ("test/SizeTest.nite", source);
        ( "test/OtherTest.nite",
          "module OtherTest exposing (third)\n\
           import SizeTest\n\
           fun third() = SizeTest.first()" );
      ]
  in
  check (list string)
    "only the entry registers tests, even with an indirect Check"
    [ "OtherTest.third" ]
    (List.map Type_checker.test_id client.tests)

let test_suite_interface () =
  let program =
    checked_files
      (test_entry ~exposing:"second, Size(..), Count(..), first, Show(..)"
         {|type Size = Size(Int)
effect Count = fun count() : Int end
constraint Show<a> = fun show(value : a) : String end
fun first() = Test.equal(Size(1), ~expected = Size(1))
fun second() =
  let n = handle count() with | count() -> 2 end in
  Test.equal(n, ~expected = 2)|})
  in
  check
    (list (pair string string))
    "only directly listed values are tests"
    [ ("SizeTest.second", "Int"); ("SizeTest.first", "Size") ]
    (List.map
       (fun test ->
         (Type_checker.test_id test, Type_checker.string_of_ty test.payload))
       program.tests)

let clock = "effect Time = fun now() : Int end\n"
let clock_and_dice = clock ^ "effect Dice = fun roll() : Int end\n"

let files_effect =
  "effect Files = fun read(n : Int) : Int fun put(n : Int, ~contents : String) \
   : Unit fun all() : String end\n"

let device_clock =
  ( "Device/Clock.nite",
    {|module Device.Clock exposing (Time(..))
effect Time =
  fun now() : Int
  fun after?(instant : Int, ~limit : Int) : Bool
end|}
  )

let using_clock source = [ device_clock; ("test.nite", source) ]

(* The checked entry, not its imports, decides what to run. *)
let action_needs expected files () =
  let program = checked_files ~runs:true files in
  check
    (option (list (pair string string)))
    "the groups of the action" expected
    (Option.map
       (fun (action : Type_checker.action) -> action.requires)
       program.action)

let timed_command =
  ( "Timer.nite",
    {|module Timer exposing (app, main)
import Device.Clock as C
import Cli exposing (Exit(..), program)
fun start() = Failure(Int.to_string(C.now()))
app = program(start)
main = app|}
  )

(* The middle file writes the group both ways. The entry may know it under
   a third name, have a different group called Time, or not import it at all. *)
let using_timer source =
  [
    device_clock;
    ( "Timer.nite",
      {|module Timer exposing (stamp, Timer(..), run, cap, split)
import Device.Clock as C exposing (Time, now)
type Timer = Timer(step : () uses C.Time -> Int)
fun stamp() = Pair(now(), fn () -> C.now())
fun run(f : () uses Time -> Int) uses C.Time : Int = f()
fun allow(f : () uses Time -> Int) : Unit = Unit
fun cap(f) = let Unit = allow(f) in f()
fun skip(f : () uses C.Time, e -> Int) uses e : Int = 0
fun split(f) = Pair(skip(f), f)|}
    );
    ("test.nite", source);
  ]

(* An adapter both takes and returns a callback. Unlike two ordinary
   callback arguments, its allowance must agree in both directions. *)
let using_adapter source =
  [
    device_clock;
    ( "Layer.nite",
      {|module Layer exposing (Adapter(..), preview, cached)
import Device.Clock as Watch
type Adapter<a> = Adapter(wrap : (a) -> a)
fun preview(adapter, job) = Pair(job(), adapter.wrap(job))
fun skip_time(task : () uses Watch.Time, e -> Int) uses e : Int = 0
fun cached(adapter, job) = Pair(job(), adapter.wrap(fn () -> skip_time(job)))|}
    );
    ( "test.nite",
      {|import Device.Clock as C
import Layer exposing (Adapter(..))
fun timestamp(job : () uses C.Time -> Int) : () uses C.Time -> Int =
  fn () -> job() + C.now()
timed : Adapter<() uses C.Time -> Int> = Adapter(wrap = timestamp)
|}
      ^ source );
  ]

(* Instantiate the same functions from another module with every pair of
   subsets of three groups unknown to that module. Compute the expected
   sets independently of the constraint solver and the signature printer. *)
let requirement_profiles () =
  let library =
    {|module Apply exposing (both, later, stage, written, separate)
fun both(x, y) = Pair(x(), y())
fun later(x, y) = fn () -> both(x, y)
fun stage(x, y) = let chosen = if True then x else y in Pair(x(), fn () -> chosen())
fun written(x : () uses e -> a, y : () uses h -> a) uses e : Pair<a, () uses e, h -> a> =
  Pair(x(), fn () -> if True then x() else y())
fun separate(x, y) = Pair(x(), fn () -> y())|}
  in
  let groups = [ ("Dice", "roll"); ("Time", "now"); ("Trace", "count") ] in
  let choices =
    List.init 8 (fun mask ->
        let includes i = mask land (1 lsl i) <> 0 in
        let chosen = List.filteri (fun i _ -> includes i) groups in
        ("step" ^ string_of_int mask, chosen))
  in
  let steps =
    List.map
      (fun (step, chosen) ->
        let calls = List.map (fun (_, op) -> op ^ "()") chosen in
        Printf.sprintf "fun %s() = %s" step
          (String.concat " + " ("zero" :: calls)))
      choices
  in
  let cases =
    List.concat_map
      (fun (left, x) ->
        List.concat_map
          (fun (right, y) ->
            let open Type_checker in
            let x = List.map fst x and y = List.map fst y in
            let union = List.sort_uniq String.compare (x @ y) in
            let pair a b = Named ("Pair", [ a; b ]) in
            let call needs result = Function ([], needs, result) in
            let staged needs = call x (pair Int (call needs Int)) in
            List.map
              (fun (fn, expected) ->
                let name = String.concat "_" [ fn; left; right ] in
                ( name,
                  expected,
                  Printf.sprintf "fun %s() = Apply.%s(%s, %s)" name fn left
                    right ))
              [
                ("both", call union (pair Int Int));
                ("later", call [] (call union (pair Int Int)));
                ("stage", staged union);
                ("written", staged union);
                ("separate", staged y);
              ])
          choices)
      choices
  in
  let source =
    "import Apply\n" ^ clock_and_dice
    ^ "effect Trace = fun count() : Int end\nzero = 0\n"
    ^ String.concat "\n"
        (steps @ List.map (fun (_, _, decl) -> decl) cases @ [ "main = 0" ])
  in
  let types =
    (entry (checked_files [ ("Apply.nite", library); ("test.nite", source) ]))
      .types
  in
  List.iter
    (fun (name, expected, _) ->
      let actual = List.assoc name types in
      if actual <> expected then
        failf "%s: expected %s but got %s" name
          (Type_checker.string_of_ty expected)
          (Type_checker.string_of_ty actual))
    cases

(* Copy the reference entries back onto the original bodies. They must be
   the same signatures as [check], and checking them must preserve the
   clients, not just the spellings. The entry uses another name for the
   clock, and brings a group unknown to the module. *)
let requirement_round_trip () =
  let definitions =
    [
      ("cap", "step", "let Unit = accept(step) in step()");
      (* [accept] allows only [C.Time]. The private [Time] in [skip_private]
         cannot cover it and must not appear in the signature. *)
      ( "capped_split",
        "step",
        "let Unit = accept(step) in Pair(skip_private(step), step)" );
      ("split", "step", "Pair(skip_time(step), step)");
      (* Actual handlers alongside the same paths through allowances. The
         callbacks can also run in answers, outside the selected groups. *)
      ( "fixed",
        "step",
        "handle step() with | C.after?(n, limit) -> n > limit | C.now() -> 0 \
         end" );
      ( "handled",
        "step",
        "let fun go() = handle step() with | C.now() -> 1 | C.after?(_, _) -> \
         True end in Pair(go(), step)" );
      ("nested", "step", "handle fixed(step) with | count() -> 0 end");
      ( "forward",
        "step",
        "handle step() with | C.now() -> C.now() | C.after?(n, limit) -> \
         C.after?(n, ~limit) end" );
      ( "replace",
        "step",
        "handle step() with | C.now() -> count() | C.after?(_, _) -> True end"
      );
      ( "cross",
        "x, y",
        "Pair(handle x() with | C.now() -> y() | C.after?(_, _) -> True end, \
         fn () -> handle y() with | count() -> x() end)" );
      (* A seed is evaluated outside the new handler. A function stored as
         state can be called in a branch, returned, or both. Widening what
         it can need need not widen the seed itself. *)
      ( "tally",
        "step",
        "handle step() with total = 0 | C.now() -> Pair(total, total + 1) | \
         C.after?(n, limit) -> Pair(n > limit, total) end" );
      ( "seeded",
        "x, y",
        "handle x() with n = y() | count() -> Pair(n, n + 1) end" );
      ( "feedback",
        "x, y",
        "handle count() with f = x | count() -> Pair(f(), fn () -> f() + y()) \
         end" );
      ( "change",
        "x, y",
        "Pair(handle count() with f = x | count() -> Pair(f(), y) end, x)" );
      ( "deferred",
        "x, y",
        "handle x() with f = y | count() -> Pair(0, fn () -> f() + C.now()) end"
      );
      ("later", "step", "fn () -> split(step)");
      ("mix", "x, y", "Pair(skip_time(x) + skip_log(y), fn () -> x() + y())");
      ( "swap",
        "x, y",
        "Pair(skip_time(x) + skip_log(y), fn () -> skip_log(x) + skip_time(y))"
      );
      ("shared", "x, y", "Pair(skip_time(x) + skip_time(y), fn () -> x() + y())");
      ( "route",
        "x, y, k",
        "let fun send(step) = k(step) in Pair(x() + send(x), fn () -> y() + \
         send(y))" );
      ("preview", "adapter, job", "Pair(job(), adapter.wrap(job))");
      ( "cached",
        "adapter, job",
        "Pair(job(), adapter.wrap(fn () -> skip_time(job)))" );
      ("at_least", "adapter", "adapter.wrap(C.now)");
      ("make", "", "Runner(fn (run) -> run())");
      ( "local",
        "step",
        "let fun go(f : () uses e -> Int) uses rest : Int where e fits \
         (C.Time, rest) = skip_time(f) in Pair(go(step), step)" );
      ("partial", "step : () uses e -> Int", "skip_time(step)");
      ( "first",
        "step, y, x : a",
        "let z : a = x in if True then Pair(step(), y) else second(step, z, y)"
      );
      ( "second",
        "step, v, u : a",
        "let z : a = u in if True then Pair(step(), u) else first(step, z, v)"
      );
      ("same?", "step, x", "let Unit = accept(step) in step() == x");
      ( "compare?",
        "step, x",
        "let fun apply(j : () uses e -> a) uses e : a where e fits (C.Time) = \
         j() in apply(step) == x and apply(fn () -> 1) == 1" );
    ]
  in
  let api signature =
    let names = List.map (fun (name, _, _) -> name) definitions in
    let define (name, params, body) = signature name params ^ " = " ^ body in
    ( "Apply.nite",
      "module Apply exposing (Log(..), Adapter(..), Runner(..), "
      ^ String.concat ", " names ^ ")\n"
      ^ {|import Device.Clock as C
effect Time = fun now() : Int end
effect Log = fun count() : Int end
type Adapter<a> = Adapter(wrap : (a) -> a)
type Runner<a> = Runner((a) uses C.Time -> Int)
fun accept(f : () uses C.Time -> a) : Unit = Unit
fun skip_private(f : () uses Time, e -> Int) uses e : Int = 0
fun skip_time(f : () uses C.Time, e -> Int) uses e : Int = 0
fun skip_log(f : () uses Log, e -> Int) uses e : Int = 0
|}
      ^ String.concat "\n" (List.map define definitions) )
  in
  let inferred = api (Printf.sprintf "fun %s(%s)") in
  let checked = entry (checked_files [ device_clock; inferred ]) in
  let signatures = Type_checker.signatures checked in
  let entries = Option.get (Type_checker.reference checked) in
  let copied =
    api (fun name _ ->
        let entry =
          List.find
            (fun (doc : Type_checker.documented) -> doc.name = name)
            entries
        in
        check string name entry.declaration
          (List.find
             (String.starts_with ~prefix:("fun " ^ name ^ "("))
             signatures);
        entry.declaration)
  in
  let choices = List.init 8 Fun.id in
  let groups mask =
    List.filter_map
      (fun (bit, name) -> if mask land bit <> 0 then Some name else None)
      [ (4, "Dice"); (2, "P.Log"); (1, "Wall.Time") ]
  in
  let job n = "job" ^ string_of_int n
  and adapter n = "adapter" ^ string_of_int n in
  let steps n =
    let uses = Types.uses (groups n) in
    Printf.sprintf
      "fun %s()%s : Int = 0\n\
       fun wrap%d(f : ()%s -> Int) : ()%s -> Int = f\n\
       %s : Adapter<()%s -> Int> = Adapter(wrap = wrap%d)"
      (job n) uses n uses uses (adapter n) uses n
  in
  let source =
    {|import Apply as P exposing (Adapter(..), Runner)
import Device.Clock as Wall
effect Dice = fun roll() : Int end
fun send_any(step : () uses Dice, P.Log, Wall.Time -> Int) : Int = 0
fun send_pure(step : () -> Int) : Int = step()
yes = True
zero = 0
|}
    ^ String.concat "\n" (List.map steps choices)
    ^ "\n"
  in
  let cases = ref [] in
  let open Type_checker in
  let call n ty = Function ([], groups n, ty) in
  let pair n = Named ("Pair", [ Int; call n Int ]) in
  let test fn args expected =
    let name = String.concat "_" (fn :: args) in
    let definition =
      Printf.sprintf "fun %s() = P.%s(%s)" name fn (String.concat ", " args)
    in
    cases := (name, definition, expected) :: !cases
  in
  List.iter
    (fun x ->
      let no_time = x land 6 in
      if no_time = 0 then begin
        test "cap" [ job x ] (call x Int);
        test "capped_split" [ job x ] (call x (pair x))
      end;
      List.iter
        (fun fn -> test fn [ job x ] (call no_time (pair x)))
        [ "split"; "local"; "handled" ];
      test "fixed" [ job x ] (call no_time Int);
      test "tally" [ job x ] (call no_time (Named ("Pair", [ Int; Int ])));
      test "nested" [ job x ] (call (x land 4) Int);
      test "forward" [ job x ] (call (x lor 1) Int);
      test "replace" [ job x ] (call (no_time lor 2) Int);
      test "partial" [ job x ] (call no_time Int);
      test "later" [ job x ] (call 0 (call no_time (pair x)));
      test "first"
        [ job x; "yes"; "zero" ]
        (call x (Named ("Pair", [ Int; Named ("Bool", []) ])));
      test "second"
        [ job x; "yes"; "zero" ]
        (call x (Named ("Pair", [ Int; Int ])));
      List.iter
        (fun y ->
          let jobs = [ job x; job y ] and wrapped = [ adapter y; job x ] in
          let now = no_time lor (y land 5) in
          test "mix" jobs (call now (pair (x lor y)));
          test "cross" jobs (call (no_time lor y) (pair (x lor (y land 5))));
          test "seeded" jobs
            (call (x land 5 lor y) (Named ("Pair", [ Int; Int ])));
          test "feedback" jobs (call (x lor y) (pair (x lor y)));
          test "change" jobs
            (call (x lor y) (Named ("Pair", [ pair (x lor y); call x Int ])));
          test "deferred" jobs (call (x land 5) (pair (y lor 1)));
          test "swap" jobs (call now (pair (x land 5 lor (y land 6))));
          test "shared" jobs (call (x lor y land 6) (pair (x lor y)));
          test "route" (jobs @ [ "send_any" ]) (call x (pair y));
          if x land y = x then test "preview" wrapped (call x (pair y));
          if no_time land y = no_time then
            test "cached" wrapped (call x (pair y)))
        choices)
    choices;
  let valid =
    String.concat "\n" (List.map (fun (_, body, _) -> body) !cases)
    ^ {|
pure : Runner<() -> Int> = P.make()
timed : Runner<() uses Wall.Time -> Int> = P.make()
main = Pair(P.split(Wall.now), P.same?(job0, 0) and P.compare?(fn () -> True, True))|}
  in
  let check_clients file =
    let files body = [ device_clock; file; ("test.nite", source ^ body) ] in
    let types = (entry (checked_files (files valid))).types in
    List.iter
      (fun (name, _, expected) ->
        let actual = List.assoc name types in
        if actual <> expected then
          failf "%s: expected %s but got %s" name (string_of_ty expected)
            (string_of_ty actual))
      !cases;
    List.iter
      (fun bad ->
        match check_files (files (bad ^ "\nmain = 0")) with
        | Ok _ -> fail ("unexpectedly accepted: " ^ bad)
        | Error problem ->
            check bool bad true
              (String.starts_with ~prefix:"this needs `" problem.message))
      [
        "fun bad() = P.cap(roll)";
        "fun bad() = P.capped_split(roll)";
        "fun bad() = P.route(job0, Wall.now, send_pure)";
        "fun bad() = P.preview(adapter0, Wall.now)";
        "fun bad() = P.cached(adapter1, job5)";
        "fun bad() = P.at_least(adapter0)";
        "bad : Runner<() uses Dice -> Int> = P.make()";
        "bad = P.split(roll)";
        "bad = P.forward(job0)";
        "bad = Pair.second(P.handled(Wall.now))()";
        "bad = P.nested(roll)";
        "bad = P.tally(roll)";
        "bad = P.seeded(job0, P.count)";
        "bad = P.feedback(job0, roll)";
        "bad = Pair.second(P.deferred(job0, job0))()";
      ]
  in
  check_clients inferred;
  check_clients copied

(* Infer the library again, private helpers included. Keep the Int annotations
   on counts, indices and range bounds: incrementing or decrementing them
   alone only requires Numeric. Ordinary variables can be named differently
   in a written signature, e.g. [error] rather than [b]. *)
let library_inference () =
  let library = Standard_library.modules in
  let erase (file : Loader.file) =
    let declaration (decl : Ast.decl) =
      match decl.node with
      | Value _ -> decl
      | Function fn ->
          let params =
            List.map
              (fun (param : Ast.param) ->
                match (param.named, param.annotation) with
                | true, Some { node = TypeName ({ node = "Int"; _ }, []); _ } ->
                    param
                | _ -> { param with annotation = None })
              fn.params
          in
          {
            decl with
            node =
              Ast.Function
                {
                  fn with
                  params;
                  uses = [];
                  return_type = None;
                  constraints = [];
                };
          }
    in
    let program = file.program in
    {
      file with
      program =
        {
          program with
          declarations = List.map declaration program.declarations;
        };
    }
  in
  let profile (file : Type_checker.checked) name =
    let variables = Hashtbl.create 4 in
    let rename x =
      match Hashtbl.find_opt variables x with
      | Some n -> n
      | None ->
          let n = string_of_int (Hashtbl.length variables) in
          Hashtbl.add variables x n;
          n
    in
    let rec canonical (ty : Type_checker.ty) : Type_checker.ty =
      match ty with
      | Function (params, uses, result) ->
          let params = List.map canonical params in
          Function (params, uses, canonical result)
      | Named (name, args) -> Named (name, List.map canonical args)
      | Variable x -> Variable (rename x)
      | _ -> ty
    in
    let ty = canonical (List.assoc name file.types) in
    let needs =
      Option.value ~default:[] (List.assoc_opt name file.constraints)
    in
    ( ty,
      ( List.map (fun (x, need) -> (rename x, need)) needs,
        List.assoc_opt name file.effect_bounds ) )
  in
  let get = function
    | Ok x -> x
    | Error (d : Common.Diagnostics.t) -> fail d.message
  in
  let loaded = get (load_files ~library [ ("test.nite", "main = 0") ]) in
  let modules files =
    (get (Type_checker.check_program ~library files)).modules
  in
  List.iter2
    (fun (written : Type_checker.checked) inferred ->
      List.iter
        (fun decl ->
          let name = (Ast.decl_name decl).node in
          let a = profile written name and b = profile inferred name in
          if a <> b then
            failf "%s.%s: declared %s but inferred %s (including constraints)"
              (Option.get written.name) name
              (Type_checker.string_of_ty (fst a))
              (Type_checker.string_of_ty (fst b)))
        written.functions)
    (modules loaded)
    (modules (List.map erase loaded))

let files_diagnostic ?library ?runs files =
  match check_files ?library ?runs files with
  | Ok _ -> fail "expected a type error"
  | Error diagnostic -> diagnostic

(* The program is rejected with [expected], written
   "file:line:column: message". *)
let files_reject ?library ?runs expected files () =
  let diagnostic = files_diagnostic ?library ?runs files in
  check string "diagnostic" expected
    (Printf.sprintf "%s:%d:%d: %s" diagnostic.location.filename
       diagnostic.location.position.line diagnostic.location.position.column
       diagnostic.message)

let files_hint ?library ?runs expected files () =
  check (option string) "hint" (Some expected)
    (files_diagnostic ?library ?runs files).hint

let files_have_no_hint files () =
  check (option string) "hint" None (files_diagnostic files).hint

let files_related expected files () =
  check_related files expected (files_diagnostic files).related

let related position text message source =
  files_related [ in_test (position, text, message) ] [ ("test.nite", source) ]

let has_no_related source = files_related [] [ ("test.nite", source) ]

(* The declarations of the entry, as [midnite check] prints them. *)
let files_have_signatures ?library ?runs expected files () =
  check (list string) "signatures" expected
    (Type_checker.signatures (entry (checked_files ?library ?runs files)))

(* What the entry exposes, as a reference of it shows it: the declaration of
   each name, in the order of the header. *)
let files_have_reference ?library expected files () =
  check
    (option (list string))
    "reference" expected
    (Option.map
       (List.map (fun (documented : Type_checker.documented) ->
            documented.declaration))
       (Type_checker.reference (entry (checked_files ?library files))))

(* The doc comments of the files of a program that have any, the entry last:
   the name of each file, the summary of its module, and each name that has a
   doc comment with the summary of it. The modules of the real standard
   library are left out, which have theirs whatever the program is. *)
let files_have_docs ?library expected files () =
  check
    (list (triple string (option string) (list (pair string string))))
    "doc comments" expected
    (List.filter_map
       (fun (checked : Type_checker.checked) ->
         let of_the_library =
           match checked.name with
           | Some name -> List.mem_assoc name Standard_library.modules
           | None -> false
         in
         if of_the_library || (checked.module_doc = None && checked.docs = [])
         then None
         else
           Some
             ( Option.value checked.name ~default:"(no header)",
               Option.map Doc_comment.summary checked.module_doc,
               List.map
                 (fun (name, doc) -> (name, Doc_comment.summary doc))
                 checked.docs ))
       (checked_files ?library files).modules)

(* A module to import: two types with their constructors and one without, a
   type that it keeps to itself, and values of each. *)
let shape =
  ( "Shape.nite",
    "module Shape exposing (Shape(..), Size, area, unit, big)\n\
     type Shape = Circle(Float) | Rectangle(Float, Float)\n\
     type Size = Small | Big\n\
     type Hidden = Hidden(Int)\n\
     unit = Circle(1.0)\n\
     big = Big\n\
     secret = 42\n\
     fun area(shape) =\n\
    \  match shape with\n\
    \  | Circle(radius) -> 3.0 * radius * radius\n\
    \  | Rectangle(width, height) -> width * height\n\
    \  end" )

(* A program whose entry is [source] and imports {!shape}. *)
let with_shape source = [ shape; ("main.nite", source) ]

(* {!shape} in a directory, which puts a dot in its name. *)
let geometry =
  let header = "module Shape" in
  let source = snd shape in
  ( "Geometry/Shape.nite",
    "module Geometry.Shape"
    ^ String.sub source (String.length header)
        (String.length source - String.length header) )

(* Another module whose name ends that way. *)
let drawing =
  ( "Drawing/Shape.nite",
    "module Drawing.Shape exposing (Shape(..), area, unit)\n\
    \     type Shape = Line(Int)\n\
    \     unit = Line(1)\n\
    \     fun area(shape : Shape) = 0" )

(* A program whose entry is [source] and imports {!geometry}, and {!drawing}
   if it likes. *)
let with_geometry source = [ geometry; drawing; ("main.nite", source) ]

(* A module whose types name their data: one with its constructor and one
   without, and a value of each. *)
let geometry_points =
  ( "Points.nite",
    "module Points exposing (Point(..), Hidden, origin, hidden)\n\
     type Point = Point(x : Float, y : Float)\n\
     type Hidden = Hidden(value : Int)\n\
     origin = Point(x = 0.0, y = 0.0)\n\
     hidden = Hidden(value = 1)" )

(* A program whose entry is [source] and imports {!geometry_points}. *)
let with_points source = [ geometry_points; ("main.nite", source) ]

(* The standard library with one more module in it. [Bool] is a name that is
   kept for the library and that it has no module for, so a test can say what
   one holds: a file of the library is the only one that declares a foreign
   function, and the only one without the default imports. *)
let with_bool source = Standard_library.modules @ [ ("Bool", source) ]

(* A module of the library whose names are the ones that every file has. *)
let lookalikes =
  with_bool
    "module Bool exposing (Option, Choice(..), chosen)\n\
     type Option = Chosen\n\
     type Choice = None | Other\n\
     chosen = Chosen"

(* A module of the library with foreign functions, and a function over one. *)
let foreign =
  with_bool
    "module Bool exposing (twice, same, largest, four_times)\n\
     foreign fun twice(n : Int) : Int\n\
     foreign fun same(a : t, b : t) : Bool where t : Eq\n\
     foreign fun largest(a : t, b : t) : t where t : Comparable\n\
     fun four_times(n) = twice(twice(n))"

(* A foreign function has its type among those of its file, and [signatures]
   leaves it out as before: a reference shows it, as a [fun]. *)
let test_foreign_functions_are_typed () =
  let program =
    checked_files ~library:foreign
      [ ("main.nite", "import Bool\nmain = Bool.four_times(1)") ]
  in
  let file =
    List.find
      (fun (checked : Type_checker.checked) -> checked.name = Some "Bool")
      program.modules
  in
  check
    (list (pair string string))
    "the types of a file of the library, in source order"
    [
      ("twice", "(Int) -> Int");
      ("same", "(t, t) -> Bool");
      ("largest", "(t, t) -> t");
      ("four_times", "(Int) -> Int");
    ]
    (List.map
       (fun (name, ty) -> (name, Type_checker.string_of_ty ty))
       file.types);
  check (list string) "the functions that ask something of a type"
    [ "same"; "largest" ]
    (List.map fst file.constraints);
  check (list string) "the signatures"
    [ "fun four_times(n : Int) : Int" ]
    (Type_checker.signatures file);
  check
    (option (list string))
    "the reference"
    (Some
       [
         "fun twice(n : Int) : Int";
         "fun same(a : t, b : t) : Bool where t : Eq";
         "fun largest(a : t, b : t) : t where t : Comparable";
         "fun four_times(n : Int) : Int";
       ])
    (Option.map
       (List.map (fun (documented : Type_checker.documented) ->
            documented.declaration))
       (Type_checker.reference file))

(* A module with one type, which it exposes with its constructor. *)
let boxed =
  ( "A.nite",
    "module A exposing (T(..), make)\ntype T = T(Int)\nfun make(n) = T(n)" )

let test_what_a_file_imports () =
  let program =
    checked_files
      [
        shape;
        boxed;
        ( "main.nite",
          "import Shape exposing (Shape(..), Size, area)\n\
           import A\n\
           main = area(Circle(1.0))" );
      ]
  in
  let names standard =
    List.filter_map
      (fun (file : Type_checker.checked) ->
        if file.standard = standard then Some file.name else None)
      program.modules
  in
  check
    (list (option string))
    "the files"
    [ Some "Shape"; Some "A"; None ]
    (names false);
  check
    (list (option string))
    "the modules of the standard library"
    [
      Some "Option";
      Some "Int";
      Some "Pair";
      Some "Rounding";
      Some "Rational";
      Some "Char";
      Some "Function";
      Some "Order";
      Some "List";
      Some "Numeric";
      Some "Float";
      Some "NonZero";
      Some "String";
      Some "Bytes";
      Some "Result";
      Some "Unit";
    ]
    (names true);
  let main = entry program in
  check
    (list (triple string (list string) (list string)))
    "imports"
    [
      ("Int", [], []);
      ("Rational", [], []);
      ("Float", [], []);
      ("Numeric", [], []);
      ("NonZero", [], []);
      ("Rounding", [], []);
      ("String", [], []);
      ("Char", [], []);
      ("Bytes", [], []);
      ("List", [], []);
      ("Option", [], [ "None"; "Some" ]);
      ("Result", [], [ "Err"; "Ok" ]);
      ("Pair", [], [ "Pair" ]);
      ("Unit", [], [ "Unit" ]);
      ("Shape", [ "area" ], [ "Circle"; "Rectangle" ]);
      ("A", [], []);
    ]
    (List.map
       (fun (import : Type_checker.import) ->
         (import.module_name, import.values, import.constructors))
       main.imports);
  check (option (list string)) "a script hides nothing" None main.exposed;
  check
    (list (triple string string (list string)))
    "what the file calls each module"
    [
      ("Geometry.Shape", "Shape", [ "area" ]);
      ("Drawing.Shape", "Drawing.Shape", []);
    ]
    (List.filter_map
       (fun (import : Type_checker.import) ->
         if String.contains import.module_name '.' then
           Some (import.module_name, import.called, import.values)
         else None)
       (entry
          (checked_files
             (with_geometry
                "import Geometry.Shape as Shape exposing (area)\n\
                 import Drawing.Shape\n\
                 main = area(Shape.unit)")))
         .imports)

let test_what_a_module_exposes () =
  match
    List.filter
      (fun (file : Type_checker.checked) -> not file.standard)
      (checked_files [ shape ]).modules
  with
  | [ shape ] ->
      (* The constructors of a type listed with [(..)], and no others. *)
      check
        (option (list string))
        "exposed"
        (Some [ "Circle"; "Rectangle"; "area"; "unit"; "big" ])
        shape.exposed;
      check (option string) "name" (Some "Shape") shape.name;
      check bool "no main" true (Option.is_none shape.main_type)
  | _ -> fail "expected one file"

(* Every type of the program, the way the entry writes it and its
   constructors. *)
let all_printed files =
  List.map
    (fun (printed : Type_checker.printed_type) ->
      Printf.sprintf "%s = %s" printed.written
        (String.concat " | "
           (List.map
              (fun ({ carried; written; fields; arguments } :
                     Type_checker.printed_constructor) ->
                Printf.sprintf "%s as %s%s" carried written
                  (match arguments with
                  | [] -> ""
                  | arguments ->
                      let types =
                        List.map Type_checker.string_of_ty arguments
                      in
                      Printf.sprintf "(%s)"
                        (String.concat ", "
                           (match fields with
                           | [] -> types
                           | _ ->
                               List.map2
                                 (fun field ty ->
                                   Printf.sprintf "%s : %s" field ty)
                                 fields types))))
              printed.built_by)))
    (checked_files files).printed

(* The types of the standard library, which every program has, the way every
   file writes them. *)
let standard_types =
  [
    "NonZero = Checked as NonZero.Checked(a)";
    "Option = Some as Some(a) | None as None";
    "Order.Order = Less as Order.Less | Equal as Order.Equal | Greater as \
     Order.Greater";
    "Pair = Pair as Pair(a, b)";
    "Result = Ok as Ok(value) | Err as Err(error)";
    "Rounding.Mode = NearestEven as Rounding.NearestEven | NearestAway as \
     Rounding.NearestAway | NearestTiesPositive as \
     Rounding.NearestTiesPositive | Floor as Rounding.Floor | Ceiling as \
     Rounding.Ceiling | Truncate as Rounding.Truncate";
    "Unit = Unit as Unit";
  ]

(* The types that a program declares. Those of the standard library are
   checked to be there, once for each program, and left out of the answer. *)
let printed files =
  let standard, ours =
    List.partition
      (fun printed -> List.mem printed standard_types)
      (all_printed files)
  in
  check (list string) "the types of the standard library" standard_types
    standard;
  ours

let test_printed_types () =
  check (list string) "a file of its own"
    [ "Slot = Full as Full(a) | Empty as Empty" ]
    (printed
       [
         ("main.nite", "type Slot<a> = Full(a) | Empty\nmain = Empty == Full(1)");
       ]);
  check (list string) "under the module's name"
    [
      "Mine = Mine as Mine(Shape.Shape)";
      "Shape.Hidden = Hidden as Shape.Hidden(Int)";
      "Shape.Shape = Circle as Shape.Circle(Float) | Rectangle as \
       Shape.Rectangle(Float, Float)";
      "Shape.Size = Small as Shape.Small | Big as Shape.Big";
    ]
    (printed
       (with_shape "import Shape\ntype Mine = Mine(Shape.Shape)\nmain = 1"));
  check (list string) "by the names an import lists"
    [
      "Shape.Hidden = Hidden as Shape.Hidden(Int)";
      "Shape = Circle as Circle(Float) | Rectangle as Rectangle(Float, Float)";
      "Size = Small as Shape.Small | Big as Shape.Big";
    ]
    (printed (with_shape "import Shape exposing (Shape(..), Size)\nmain = 1"));
  check (list string) "under the name the entry calls the module"
    [
      "Form.Hidden = Hidden as Form.Hidden(Int)";
      "Form.Shape = Circle as Form.Circle(Float) | Rectangle as \
       Form.Rectangle(Float, Float)";
      "Size = Small as Form.Small | Big as Form.Big";
    ]
    (printed
       (with_geometry "import Geometry.Shape as Form exposing (Size)\nmain = 1"));
  check (list string) "under the whole name of a module in a directory"
    [
      "Geometry.Shape.Hidden = Hidden as Geometry.Shape.Hidden(Int)";
      "Geometry.Shape.Shape = Circle as Geometry.Shape.Circle(Float) | \
       Rectangle as Geometry.Shape.Rectangle(Float, Float)";
      "Geometry.Shape.Size = Small as Geometry.Shape.Small | Big as \
       Geometry.Shape.Big";
    ]
    (printed (with_geometry "import Geometry.Shape\nmain = 1"));
  check (list string) "a module that the entry does not import"
    [ "A.T = T as A.T(Int)"; "B.U = U as B.U(A.T)" ]
    (printed
       [
         boxed;
         ( "B.nite",
           "module B exposing (U, get)\n\
            import A\n\
            type U = U(A.T)\n\
            get = U(A.make(1))" );
         ("main.nite", "import B\nmain = B.get");
       ])

let test_initialization_order () =
  let checked =
    checked
      "main : Int = total\n\
       total = base + helper()\n\
       fun helper() : Int = base * 2\n\
       unrelated = 1\n\
       base = 7"
  in
  let names declarations =
    List.map (fun decl -> (Ast.decl_name decl).node) declarations
  in
  (* [total] reaches [base] both directly and through [helper]. *)
  check (list string) "values"
    [ "base"; "total"; "main"; "unrelated" ]
    (names checked.values);
  check (list string) "functions" [ "helper" ] (names checked.functions)

(* The names of the top-level values of [source], in the order they are
   computed. *)
let value_order source =
  List.map
    (fun decl -> (Ast.decl_name decl).node)
    (checked source).Type_checker.values

let orders expected source () =
  check (list string) source expected (value_order source)

let twice = "fun twice(f : (Int) -> Int, x : Int) : Int = f(f(x))\n"
let adder = "fun adder(n : Int) : (Int) -> Int = fn (x) -> x + n\n"
let square = "fun square(n : Int) : Int = n * n\n"

(* The same kind of helpers, with nothing annotated. *)
let identity = "fun identity(x) = x\n"
let compose = "fun compose(f, g) = fn (x) -> f(g(x))\n"
let apply = "fun apply(f, x) = f(x)\n"
let loop = "fun loop() = loop()\n"

let example =
  "fun identity(x) = x\n\
   fun compose(f, g) = fn (x) -> f(g(x))\n\
   fun twice(f, x) = f(f(x))\n\
   fun apply(f : (a) -> b, x : a) : b = f(x)\n\
   main : Int =\n\
  \  twice(compose(fn (x) -> x + 1, fn (x) -> x * 2), 5)\n\
  \  + (if identity(True) then identity(1) else 0)\n\
  \  + Option.with_default(apply(Float.to_int, 2.0), ~fallback = 0)"

(* Types that many tests declare. Each is one line, so a test that starts with
   two of them has its own source on line 3. [Option] is not among them: it
   is the one of the standard library, which every file has. *)
let shape_type = "type Shape = Circle(Float) | Rectangle(Float, Float)\n"
let tree_type = "type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>)\n"
let pair_type = "type Both<a, b> = Both(a, b)\n"
let handler_type = "type Handler = Handler((Int) -> Int)\n"

(* Only the second parameter can ever occur as data. *)
let marked = "type Marked<p, a> = Here(a) | More(Marked<List<p>, a>)\n"

(* Types whose constructors name their data. *)
let point_type = "type Point = Point(x : Float, y : Float)\n"

let named_shape_type =
  "type Shape = Circle(radius : Float) | Rectangle(width : Float, height : \
   Float)\n"

(* Two records that share the names of two fields, and one that is generic. *)
let user_type = "type User = User(name : String, active : Bool, count : Int)\n"
let company_type = "type Company = Company(name : String, count : Int)\n"
let box_type = "type Box<a> = Box(value : a, label : String)\n"

(* A function that takes two of its arguments by name, and a module that
   exposes it beside one that takes none that way. *)
let pad_function =
  "fun pad(text : String, ~width : Int, ~fill : String) : String = \
   String.repeat(fill, ~times = width - String.length(text)) <> text\n"

let text_module =
  ( "Text.nite",
    "module Text exposing (pad, shout)\n" ^ pad_function
    ^ "fun shout(text) = text <> \"!\"" )

(* A program whose entry is [source] and imports {!text_module}. *)
let with_text source = [ text_module; ("main.nite", source) ]

(* Functions that compare values of a type their definitions leave open. *)
let generic_max = "fun max(a, b) = if a > b then a else b\n"
let generic_same = "fun same(a, b) = a == b\n"
let label_constraint = "constraint Label<a> = fun label(x : a) : String end\n"

let int_label =
  label_constraint
  ^ "implement Label for Int = text\nfun text(x) = Int.to_string(x)\n"

let labels_module =
  ("Labels.nite", "module Labels exposing (Label(..))\n" ^ int_label)

let tagged = "type Tag<a> = Tag(value : a)\n"

let ordered_tag =
  "import Order as O\n" ^ tagged
  ^ "implement Comparable for Tag<a> where a : Comparable = compare\n\
     fun compare(x, y) = O.compare(x.value, y.value)\n"

let generic_contains =
  "fun contains(tree, value) =\n\
  \  match tree with\n\
  \  | Leaf -> False\n\
  \  | Node(left, here, right) ->\n\
  \      here == value or contains(left, value) or contains(right, value)\n\
  \  end\n"

(* The program that custom types were built for. *)
let shapes =
  "type Shape = Circle(Float) | Rectangle(Float, Float)\n\
   type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>)\n\
   fun area(shape) =\n\
  \  match shape with\n\
  \  | Circle(radius) -> 3.0 * radius * radius\n\
  \  | Rectangle(width, height) -> width * height\n\
  \  end\n\
   fun insert(tree, value : Int) =\n\
  \  match tree with\n\
  \  | Leaf -> Node(Leaf, value, Leaf)\n\
  \  | Node(left, here, right) ->\n\
  \      if value < here then Node(insert(left, value), here, right)\n\
  \      else if value > here then Node(left, here, insert(right, value))\n\
  \      else tree\n\
  \  end\n\
   fun smallest(tree) =\n\
  \  match tree with\n\
  \  | Leaf -> None\n\
  \  | Node(Leaf, here, _) -> Some(here)\n\
  \  | Node(left, _, _) -> smallest(left)\n\
  \  end\n\
   fun with_default(option, fallback) =\n\
  \  match option with\n\
  \  | Some(value) -> value\n\
  \  | None -> fallback\n\
  \  end\n\
   main =\n\
  \  with_default(smallest(insert(insert(insert(Leaf, 5), 3), 8)), 0)\n\
  \  + with_default(Float.to_int(area(Rectangle(2.0, 3.5))), 0)\n\
  \  + (if Some(Circle(1.0)) == Some(Circle(1.0)) then 1 else 0)"

let int_to_float_hint =
  "use `Int.to_float(…)` and handle `None`, or allow rounding with \
   `Float.approximate(…)`"

let float_to_int_hint =
  "use `Float.to_int(…)` for a whole number or `Float.round_to_int(…, ~mode = \
   …)` to round; both return an Option<Int>"

(* Check both operands after inference, not the choice of runtime helper. *)
let comparisons expected source () =
  let file = checked source in
  let rec describe (ty : Core.ty) =
    match ty with
    | Int -> "Int"
    | Rational -> "Rational"
    | Float -> "Float"
    | String -> "String"
    | Char -> "Char"
    | Bytes -> "Bytes"
    | Variable _ -> "a"
    | Data (name, []) -> name
    | Data (name, args) ->
        name ^ "<" ^ String.concat ", " (List.map describe args) ^ ">"
    | Arrow _ -> fail "compared functions"
  in
  let rec inside (expr : Ast.expr) =
    let rest = List.concat_map inside (Ast.children expr) in
    match expr.node with
    | Binary (((Eq | NotEq | Lt | LtEq | Gt | GtEq) as op), left, right) ->
        let typ = Core.type_of file.core left in
        check bool "operands agree" true (typ = Core.type_of file.core right);
        (Ast.binary_op_symbol op ^ " " ^ describe typ) :: rest
    | _ -> rest
  in
  let declarations = (Option.get file.syntax).declarations in
  check (list string) source expected
    (List.concat_map (fun decl -> inside (Ast.decl_body decl)) declarations)

(* Which local functions can be called without supplying any groups. *)
let pure_locals expected source () =
  let file = checked source in
  let rec inside (expr : Ast.expr) =
    let here =
      match expr.node with
      | Let (locals, _) ->
          List.filter_map
            (function
              | Ast.Declared { node = Function { name; _ }; _ }
                when (Core.binding file.core name).has_plain_entry ->
                  Some name.node
              | _ -> None)
            locals
      | _ -> []
    in
    here @ List.concat_map inside (Ast.children expr)
  in
  let names =
    List.concat_map
      (fun decl -> inside (Ast.decl_body decl))
      (file.functions @ file.values)
  in
  check (list string) source expected (List.sort String.compare names)

(* What the functions of [source] ask of their type variables, written the
   way a [where] clause is. *)
let constrains expected source () =
  check
    (list (pair string (list string)))
    source expected
    (List.map
       (fun (name, constraints) ->
         ( name,
           List.map
             (fun (variable, (need : Type_checker.need)) ->
               Printf.sprintf "%s : %s" variable
                 (match need with
                 | Eq -> "Eq"
                 | Comparable -> "Comparable"
                 | Numeric -> "Numeric"
                 | Exact -> "Exact"
                 | Fractional -> "Fractional"
                 | Custom name -> name))
             constraints ))
       (checked source).constraints)

(* The program that strings and lists were built for. *)
let greetings =
  "fun length(list) =\n\
  \  match list with\n\
  \  | [] -> 0\n\
  \  | _ :: rest -> 1 + length(rest)\n\
  \  end\n\
   fun map(list, f) =\n\
  \  match list with\n\
  \  | [] -> []\n\
  \  | first :: rest -> f(first) :: map(rest, f)\n\
  \  end\n\
   fun contains?(list, wanted) =\n\
  \  match list with\n\
  \  | [] -> False\n\
  \  | first :: rest -> first == wanted or contains?(rest, wanted)\n\
  \  end\n\
   fun join(words, separator) =\n\
  \  match words with\n\
  \  | [] -> \"\"\n\
  \  | [only] -> only\n\
  \  | first :: rest -> first <> separator <> join(rest, separator)\n\
  \  end\n\
   fun greeting(name) =\n\
  \  match name with\n\
  \  | \"\" -> \"hello, stranger\"\n\
  \  | _ -> \"hello, \" <> name\n\
  \  end\n\
   main =\n\
  \  join(map([\"Ada\", \"\", \"Grace\"], greeting), \"; \")\n\
  \  <> (if contains?([1, 2, 3], length([\"a\", \"b\"])) then \"!\" else \"?\")"

(* A function that takes a list apart, with nothing annotated. *)
let list_length =
  "fun length(list) = match list with | [] -> 0 | _ :: rest -> 1 + \
   length(rest) end\n"

let test_type_declarations () =
  let checked =
    checked ("type Slot<a> = Full(a) | Empty\n" ^ shape_type ^ "main = 1")
  in
  let constructors (declaration : Type_checker.type_declaration) =
    List.map
      (fun ({ name; arguments; _ } : Type_checker.constructor_declaration) ->
        (name, List.map Type_checker.string_of_ty arguments))
      declaration.constructors
  in
  match checked.type_declarations with
  | [ slot; shape ] ->
      check string "name" "Slot" slot.name;
      check (list string) "parameters" [ "a" ] slot.parameters;
      check
        (list (pair string (list string)))
        "constructors"
        [ ("Full", [ "a" ]); ("Empty", []) ]
        (constructors slot);
      check
        (list (pair string (list string)))
        "constructors"
        [ ("Circle", [ "Float" ]); ("Rectangle", [ "Float"; "Float" ]) ]
        (constructors shape);
      check int "where it is declared" 2 shape.declared_at.position.line
  | _ -> fail "expected two type declarations"

(* The processor time that [work] takes, in seconds. *)
let seconds work =
  let start = Sys.time () in
  ignore (work ());
  Sys.time () -. start

(* Choose sizes that take well under one second here, but many seconds
   with the repeated scans these tests guard against. Allow slower builds
   plenty of headroom. *)
let checks_in_time source () =
  check bool "in less than five seconds" true
    (seconds (fun () -> Type_checker.signatures (checked source)) < 5.0)

let many_bindings count declaration use =
  declaration ^ "\nfun big() = let\n"
  ^ String.concat ""
      (List.init count (fun index -> Printf.sprintf "v%d = %s\n" index use))
  ^ "in 0\nmain = big()"

(* Each unused list has a distinct element type. Hashing variables by their
   contents while freezing the types puts all of them in one bucket. *)
let many_instances = many_bindings 40_000 "fun id(x) = x" "id([])"

(* Unifying the capture with another literal must not lengthen every
   previous link, or revisit every previous sibling's constraints. *)
let captured_literals =
  let uses = List.init 20_000 (fun i -> Printf.sprintf "x + %d" i) in
  "fun outer(x) = let fun inner() = [" ^ String.concat ", " uses
  ^ "] in inner()\nmain = List.length(outer(1))"

let capturing_siblings =
  "fun outer(x) = let\n"
  ^ String.concat ""
      (List.init 10_000 (fun i -> Printf.sprintf "fun a%d() = x < %d\n" i i))
  ^ "in a0()\nmain = outer(1)"

(* Many distinct numeric variables in one printed signature, then the same
   two variables shared by every member of a recursive group. *)
let many_parameters =
  let names = List.init 3200 (fun i -> Printf.sprintf "x%d" i) in
  "fun total(" ^ String.concat ", " names ^ ") = "
  ^ String.concat " + " (List.map (fun name -> "(1 /. " ^ name ^ ")") names)
  ^ "\nmain = 0"

let many_recursive =
  let count = 5000 in
  String.concat ""
    (List.init count (fun i ->
         Printf.sprintf
           "fun f%d(x, y) = if x == 0 then y else f%d(x - 1, y * 2)\n" i
           ((i + 1) mod count)))
  ^ "main = f0(1, 2)"

(* Each constructor gets its own field types, not another path through
   every enclosing pair to reach the ordinary variable at a leaf. *)
let nested_pairs =
  let count = 900 in
  let nest part = String.concat "" (List.init count (fun _ -> part)) in
  "fun pairs(x) = " ^ nest "Pair(" ^ "0" ^ nest ", x + 1)" ^ "\nmain = 0"

(* Hashing just the first few parts of an arrow misses the only parameter
   whose type differs between these instances. *)
let wide_instances =
  let fixed = String.concat "" (List.init 10 (fun _ -> "_ : Int, ")) in
  many_bindings 20_000 ("fun wide(" ^ fixed ^ "_) = 0") "wide"

(* Same shape, distinct nodes. A structural hash with physical equality
   puts all the pairs at each depth into a single bucket. Conversely, the
   open tree must keep every leaf's own obligation. *)
let many_needs () =
  let rec tree leaf = function
    | 0 -> leaf ()
    | n -> Types.Named ("Pair", [ tree leaf (n - 1); tree leaf (n - 1) ])
  in
  let requirements need = function
    | Types.Named ("Pair", [ _; _ ]) -> Some [ [ need ]; [ need ] ]
    | Int -> Some []
    | _ -> fail "unexpected type"
  in
  let time leaf count =
    let ty = tree leaf 17 in
    let check_all () =
      let needs = Result.get_ok (Types.outstanding ~requirements Eq ty) in
      check int "outstanding leaves" count (List.length needs)
    in
    check bool "in less than five seconds" true (seconds check_all < 5.0)
  in
  time (fun () -> Types.Int) 0;
  let variables = Types.supply () in
  time (fun () -> Types.fresh variables ~level:0) (1 lsl 17)

let many_declarations =
  String.concat ""
    (List.init 40_000 (fun index -> Printf.sprintf "v%d = %d\n" index index))
  ^ "main = v0"

(* Each type holds the one after it, and only the last one holds a function:
   that is found out one type at a time, from the last to the first. *)
let chain_of_types =
  String.concat ""
    (List.init 10_000 (fun index ->
         Printf.sprintf "type T%d = A%d | B%d(T%d)\n" index index index
           (index + 1)))
  ^ "type T10000 = A10000 | B10000((Int) -> Int)\nmain = 1"

let () =
  run "Type checker tests"
    [
      ( "operators",
        [
          test_case "int arithmetic" `Quick
            (accepts "Int" "main = 1 + 2 * 3 - 4");
          test_case "mod" `Quick (accepts "Int" "main = 7 mod 2");
          test_case "int division" `Quick (accepts "Int" "main = 7 div 2");
          test_case "int power" `Quick (accepts "Int" "main = 2 ^ 10");
          test_case "an Int in hexadecimal" `Quick
            (accepts "Int" "main = 0x1F + -0x10 * 2");
          test_case "all four bases have one type" `Quick
            (accepts "Int" "main = 0b1111_0000 + 0o17 - 0xFF + 1");
          test_case "a negative Int in three bases" `Quick
            (accepts "Int"
               "main = match -9223372036854775808 with | \
                -0x8000_0000_0000_0000 -> -0o1_000_000_000_000_000_000_000 | _ \
                -> 0 end");
          test_case "a hexadecimal literal can be a Float" `Quick
            (accepts "Float" "main : Float = 0x10 + 1.0");
          test_case "a hexadecimal Int cannot become a Float" `Quick
            (rejects
               "3:8: `+` needs two numbers of the same type, but the left side \
                is an Int and the right side is a Float"
               "n = 0x10\nf : Float = 1\nmain = n + f");
          test_case "don't suggest a rounded or invalid Float literal" `Quick
            (fun () ->
              List.iter
                (fun digits ->
                  hints
                    "use an Int or Rational, or allow rounding explicitly with \
                     `Float.approximate(…)`"
                    ("main : Float = " ^ digits ^ " + 1.0")
                    ())
                [ "9007199254740993"; String.make 400 '9' ]);
          test_case "float arithmetic" `Quick
            (accepts "Float" "main = 1.5 + 2.0 * 3.0 - 4.0 /. 2.0 ^ 2");
          test_case "a Float with an exponent" `Quick
            (accepts "Float" "main : Float = 1.5e3 + -2.0e-3 * 6.02214076e23");
          test_case "a decimal with an exponent is not an Int" `Quick
            (rejects
               "1:14: `main` is annotated as an Int, but its definition is a \
                Rational or Float"
               "main : Int = 2.0e3 + 1");
          test_case "negation" `Quick (accepts "Int" "main = -(1 + 2)");
          test_case "float negation" `Quick
            (accepts "Float" "x : Float = 1.5\nmain = -x");
          test_case "a negative decimal in a Float context" `Quick
            (accepts "Float" "main : Float = -1.5");
          test_case "a negative decimal defaults to Rational" `Quick
            (accepts "Rational" "main = -1.5");
          test_case "negative float literal in float arithmetic" `Quick
            (accepts "Float" "main : Float = 2.0 * -1.5 + -0.5");
          test_case "negative float literal under a power" `Quick
            (accepts "Float" "main : Float = -2.0 ^ 2");
          test_case "comparison of ints" `Quick (accepts "Bool" "main = 1 < 2");
          test_case "comparison of floats" `Quick
            (accepts "Bool" "x : Float = 1.0\nmain = x >= 2.0");
          test_case "equality of bools" `Quick
            (accepts "Bool" "main = True /= False");
          test_case "boolean operators" `Quick
            (accepts "Bool" "main = True and not False or False");
          test_case "xor is an ordinary name" `Quick
            (accepts "Bool" "fun xor(a, b) = a /= b\nmain = xor(True, False)");
          test_case "arithmetic on a bool" `Quick
            (rejects "1:12: `+` needs a number, but this is a Bool"
               "main = 1 + True");
          test_case "a decimal beside an Int" `Quick
            (rejects
               "2:8: `+` needs two numbers of the same type, but the left side \
                is an Int and the right side is a Rational or Float"
               "n = 1\nmain = n + 2.5");
          test_case "arithmetic on a decimal and an integer literal" `Quick
            (accepts "Rational" "main = 1.5 * 2");
          test_case "boolean operator on an int" `Quick
            (rejects
               "1:8: `and` needs a Bool on each side, but this is a number"
               "main = 1 and True");
          test_case "not on an int" `Quick
            (rejects "1:12: `not` needs a Bool, but this is a number"
               "main = not 1");
          test_case "minus on a non-numeric value" `Quick
            (rejects "1:9: `-` needs a number, but this is a Bool"
               "main = -True");
          test_case "minus on a parenthesized decimal" `Quick
            (accepts "Rational" "main = -(1.5)");
          test_case "float minus on an integer literal" `Quick
            (accepts "Float" "main : Float = -1");
          test_case "equality across types" `Quick
            (rejects
               "1:13: `==` compares two values of the same type, but the left \
                side is a number and the right side is a Bool"
               "main = 1 == True");
          test_case "ordering across types" `Quick
            (rejects
               "3:8: `<` compares two values of the same type, but the left \
                side is an Int and the right side is a Float"
               "i = 1\nf : Float = 2.0\nmain = i < f");
          test_case "ordering of bools" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is a Bool"
               "main = True < False");
          test_case "int division on decimals" `Quick
            (rejects
               "1:8: `div` needs an Int on each side, but this is a Rational \
                or Float"
               "main = 7.0 div 2.0");
          test_case "mod on decimals" `Quick
            (rejects
               "1:8: `mod` needs an Int on each side, but this is a Rational \
                or Float"
               "main = 7.5 mod 2.0");
          test_case "a decimal exponent isn't an Int" `Quick
            (rejects
               "1:14: `^` needs an Int exponent, but this is a Rational or \
                Float"
               "main = 2.0 ^ 3.0");
          test_case "float power with an integer literal" `Quick
            (accepts "Float" "main : Float = 2.0 ^ 3");
          test_case "rational power with a negative exponent" `Quick
            (accepts "Rational" "main = 2.0 ^ -3");
          test_case "exact division on integer literals" `Quick
            (accepts "Rational" "main = 7 / 2");
          test_case "float division on integer literals" `Quick
            (accepts "Float" "main = 7 /. 2");
        ] );
      ( "hints",
        [
          test_case "a rational and an integer value" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "price = 1.5\nn = 2\nmain = price * n");
          test_case "an integer value on the left" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "price = 1.5\nn = 2\nmain = n * price");
          test_case "keep a decimal exact beside an integer value" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "count = 3\nmain = count * 19.99");
          test_case "compare a quantity with a fraction in either order" `Quick
            (fun () ->
              List.iter
                (fun comparison ->
                  hints "convert this Int with `Int.to_rational(…)`"
                    ("n = 1\nq = 1 / 3\nmain = " ^ comparison)
                    ())
                [ "n == q"; "q < n" ]);
          test_case "point at the exact division beside a Float" `Quick
            (hints "`/` gives a Rational; use `/.` for a Float"
               "x : Float = 0.5\nmain = (1 / 3) * x");
          test_case "a Float result doesn't select approximate division" `Quick
            (hints "`/` gives a Rational; use `/.` for a Float"
               "main : Float = 1 / 3");
          test_case "a literal with a point can't be an Int" `Quick
            (hints
               "a decimal point requires `Rational` or `Float`, even for a \
                whole number"
               "main : Int = 2.0");
          test_case "points to Int.to_float" `Quick
            (hints int_to_float_hint "n = 2\nx : Float = 1.5\nmain = x * n");
          test_case "a decimal constant beside a Float" `Quick
            (hints
               "use `Float.approximate(pi)` to round here, or declare `pi : \
                Float` to round at its definition"
               "pi = 3.14159\nfun area(r : Float) = pi * r ^ 2\nmain = area(2)");
          test_case "an approximate result is a deliberate choice" `Quick
            (hints
               "use `Float.approximate(…)` to allow rounding; \
                `Rational.to_float(…)` returns `None` if it would round"
               "price : Rational = 19.99\nmain : Float = price");
          test_case "make a stored binary fraction exact" `Quick
            (hints
               "use `Float.to_rational(…)` and handle `None` for infinity or \
                NaN"
               "x : Float = 0.1\nmain : Rational = x");
          test_case "a checked conversion must be handled" `Quick (fun () ->
              List.iter
                (fun source ->
                  hints
                    "handle `None` with `match` or use `Some(x) <- …` in a \
                     `let` that returns an `Option`"
                    source ())
                [
                  "main = Int.to_float(9007199254740993) + 1";
                  "main : Float = Rational.to_float(1 / 3)";
                  "main = Float.approximate(Rational.to_float(1 / 3))";
                  "main = 1 div Float.to_int(2.5)";
                ]);
          test_case "an integer quotient, including in a named argument" `Quick
            (fun () ->
              List.iter
                (fun source ->
                  hints
                    "`/` gives a Rational; use `div` for an Int quotient \
                     rounded down"
                    source ())
                [
                  {|main = String.take("abcdef", ~count = String.length("abcdef") / 2)|};
                  "main : Int = -7 / 2";
                  "n = 3\nmain : List<Int> = [n / 2, n]";
                  "fun f(d : NonZero<Int>) : Int = 7 / d\nmain = 1";
                  "fun half(n : Int) : Int = if n == 1 then n else n / 2\n\
                   main = 1";
                ]);
          test_case "don't suggest div for a Rational operand" `Quick (fun () ->
              List.iter
                (fun source ->
                  hints
                    "use `Rational.round_to_int(…, ~mode = …)` to round, or \
                     check for a whole number with `Rational.to_int(…)` and \
                     handle `None`"
                    source ())
                [
                  "price = 19.99\nmain : Int = price";
                  "main : Int = 7 / 2.0";
                  "n = 3\nmain : List<Int> = [0.5, n]";
                  "fun f(x : a) : Int where a : Exact = x / 2\nmain = 1";
                  "fun f(x : Rational) : Int = x / 2\nmain = 1";
                  "fun f(d : NonZero<Rational>) : Int = 7 / d\nmain = 1";
                ]);
          test_case "a requested Float result points at the exact quotient"
            `Quick
            (hints "`/` gives a Rational; use `/.` for a Float"
               "fun f(n : Int, x : Float) : Float = if n == 0 then n / 2 else x\n\
                main = 1");
          test_case "a decimal elsewhere doesn't make the argument a literal"
            `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "zero = 0\n\
                main = List.fold([0.5, 1.5], fn (a, b) -> a + b, ~initial = \
                zero)");
          test_case "keep both alternatives exact, in either order" `Quick
            (fun () ->
              List.iter
                (fun expression ->
                  hints "convert this Int with `Int.to_rational(…)`"
                    ("n = 3\nr = 0.5\nmain = " ^ expression)
                    ())
                [
                  "[n, r]";
                  "[r, n]";
                  "[n, 0.5]";
                  "[0.5, n]";
                  "if True then n else n / 2";
                  "if True then n / 2 else n";
                  "match True with | True -> n | False -> r end";
                  "match True with | True -> r | False -> n end";
                  "n :: [r]";
                ]);
          test_case "an exact fraction in front of integers" `Quick
            (hints "convert the integers with `List.map(…, Int.to_rational)`"
               "n = 3\nmain = (n / 2) :: [n]");
          test_case "suggest converting the value that fixed the type" `Quick
            (rejects
               ~related:("3:15", "r", "this element is a Rational")
               "3:12: the elements of a list must have the same type, but this \
                one is an Int"
               "n = 3\nr = 0.5\nmain = [1, n, r]");
          test_case "a later use fixes the type of the first branch" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "fun f(x) = if True then x else Int.to_rational(x)\nmain = f(1)");
          test_case "inferred fields work the same in either order" `Quick
            (fun () ->
              List.iter
                (fun expr ->
                  hints "convert this Int with `Int.to_rational(…)`"
                    ("type Item = Item(price : Rational, quantity : Int)\n\
                      fun line(item) = " ^ expr ^ "\nmain = 1")
                    ())
                [ "item.price * item.quantity"; "item.quantity * item.price" ]);
          test_case "both divisions allow decimal literals" `Quick
            (hints "use `/` for an exact quotient or `/.` for a Float"
               "main = 7.0 div 2.0");
          test_case "only approximate division takes a Float" `Quick
            (hints "use `/.` for a floating-point quotient"
               "x : Float = 7\nmain = x div 2");
          test_case "an approximate exponent needs Float.pow" `Quick
            (hints "use `Float.pow(…)` for a Float exponent" "main = 2 ^ 0.5");
          test_case "no exact division of a Float" `Quick
            (hints "use `/.` for division with a Float"
               "x : Float = 7\nmain = 1 / x");
          test_case "suggest strengthening a numeric promise" `Quick
            (hints "replace `a : Numeric` with `a : Exact`"
               "fun half(x : a) : Rational where a : Numeric = x / 2\nmain = 1");
          test_case "suggests Int.to_float for an argument" `Quick
            (hints int_to_float_hint
               "fun half(x : Float) : Float = x /. 2.0\nn = 3\nmain = half(n)");
          test_case "suggests rounding for an annotation" `Quick
            (hints float_to_int_hint "main : Int = 7.0 /. 2.0");
          test_case "suggests rounding for a return value" `Quick
            (hints float_to_int_hint "fun f(x : Float) : Int = x\nmain = 1");
        ] );
      ( "exact rationals",
        [
          test_case "from integers, including in an annotation" `Quick
            (accepts "Rational" "main : Rational = Int.to_rational(42)");
          test_case "a type, not an unchecked constructor" `Quick
            (hints
               "`Rational` is a type, not a constructor; use \
                `Int.to_rational(…)` or `Rational.divide(…)`"
               "main = Rational(1, 0)");
          test_case "an Int needs an explicit conversion" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "n = 2\nmain = Rational.numerator(n)");
          test_case "construct a checked ratio" `Quick
            (hints
               "use `Rational.divide(n, d)` for an `Option<Rational>`, or `n / \
                d` when `d` is known to be nonzero"
               "main = Rational.from_ratio(2, ~over = 0)");
          test_case "use an operator instead of a private implementation" `Quick
            (hints "write `left + right` to add fractions"
               "main = Rational.add(1, 2)");
          test_case "use the checked power for all number types" `Quick
            (hints "use `x ^ n` or `Numeric.power(x, n)` for a checked power"
               "main = Rational.power(2, ~exponent = 3)");
          test_case "a Float cannot stand for a Rational" `Quick
            (rejects
               "2:27: argument 1 of `Rational.numerator` must be a Rational, \
                but this is a Float"
               "x : Float = 0.5\nmain = Rational.numerator(x)");
          test_case "to_string depends on the type" `Quick
            (hints
               "`Int.to_string` takes an Int; for a Rational, use \
                `Rational.to_string(…)`"
               "main = Int.to_string(Int.to_rational(1))");
          test_case "comparisons retain the primitive type in Core" `Quick
            (comparisons
               [ ">= Rational"; "/= Rational" ]
               "fun within(x : Rational, y) = x >= y and x /= y\nmain = True");
          test_case "the library exposes only checked construction" `Quick
            (library_functions "Rational"
               [
                 ("numerator", "(Rational) -> Int");
                 ("denominator", "(Rational) -> Int");
                 ( "divide",
                   "(a, b) -> Option<Rational> where a : Exact, b : Exact" );
                 ("to_int", "(Rational) -> Option<Int>");
                 ("to_float", "(Rational) -> Option<Float>");
                 ("round", "(Rational, Int, Rounding.Mode) -> Rational");
                 ("round_to_int", "(Rational, Rounding.Mode) -> Int");
                 ("format", "(Rational, Int, Rounding.Mode) -> String");
                 ("to_string", "(Rational) -> String");
               ]);
        ] );
      ( "numeric and ordering functions",
        [
          test_case "Order signatures" `Quick
            (library_functions "Order"
               ~constructors:[ "Less"; "Equal"; "Greater" ]
               [
                 ("compare", "(a, a) -> Order.Order where a : Comparable");
                 ("min", "(a, a) -> a where a : Comparable");
                 ("max", "(a, a) -> a where a : Comparable");
                 ("clamp", "(a, a, a) -> Option<a> where a : Comparable");
               ]);
          test_case "one magnitude function for all numbers" `Quick
            (hints "the function is `Numeric.abs`" "main = Float.abs(-0.5)");
          test_case "the smallest member of a list" `Quick
            (hints "the function is `List.minimum`" "main = List.min([1, 2])");
          test_case "Numeric signatures" `Quick
            (library_functions "Numeric"
               [
                 ("abs", "(a) -> a where a : Numeric, a : Comparable");
                 ("power", "(a, Int) -> Option<a> where a : Numeric");
               ]);
          test_case "Int signatures" `Quick
            (library_functions "Int"
               [
                 ("divide", "(Int, Int) -> Option<Int>");
                 ("modulo", "(Int, Int) -> Option<Int>");
                 ("gcd", "(Int, Int) -> Int");
                 ("lcm", "(Int, Int) -> Int");
                 ("even?", "(Int) -> Bool");
                 ("odd?", "(Int) -> Bool");
                 ("to_char", "(Int) -> Option<Char>");
                 ("to_float", "(Int) -> Option<Float>");
                 ("to_rational", "(Int) -> Rational");
                 ("to_string", "(Int) -> String");
               ]);
          test_case "Float signatures" `Quick
            (library_functions "Float"
               [
                 ("approximate", "(a) -> Float where a : Numeric");
                 ("average", "(List<a>) -> Option<Float> where a : Numeric");
                 ("pi", "Float");
                 ("nan", "Float");
                 ("infinity", "Float");
                 ("finite?", "(Float) -> Bool");
                 ("infinite?", "(Float) -> Bool");
                 ("nan?", "(Float) -> Bool");
                 ("close?", "(Float, Float, Float) -> Bool");
                 ("format", "(Float, Int, Rounding.Mode) -> String");
                 ("sqrt", "(Float) -> Float");
                 ("log", "(Float) -> Float");
                 ("exp", "(Float) -> Float");
                 ("sin", "(Float) -> Float");
                 ("cos", "(Float) -> Float");
                 ("tan", "(Float) -> Float");
                 ("asin", "(Float) -> Float");
                 ("acos", "(Float) -> Float");
                 ("atan", "(Float) -> Float");
                 ("atan2", "(Float, Float) -> Float");
                 ("pow", "(Float, Float) -> Float");
                 ("to_int", "(Float) -> Option<Int>");
                 ("to_rational", "(Float) -> Option<Rational>");
                 ("round", "(Float, Rounding.Mode) -> Float");
                 ("round_to_int", "(Float, Rounding.Mode) -> Option<Int>");
                 ("to_string", "(Float) -> String");
               ]);
          test_case "Int.to_float is checked even for a small literal" `Quick
            (accepts "Option<Float>" "main = Int.to_float(7)");
          test_case "selecting an approximation doesn't dictate the input"
            `Quick
            (has_signature "convert"
               "fun convert(x : a) : Float where a : Numeric"
               "fun convert(x) = Float.approximate(x)\nmain = convert(1 / 3)");
          test_case "Float to Int with an explicit mode" `Quick
            (accepts "Option<Int>"
               "main = Float.round_to_int(2.5, ~mode = Rounding.NearestAway)");
          test_case "do not disturb the order of top-level values" `Quick
            (accepts "Option<Float>"
               "main = Int.to_float(total)\n\
                total = Rational.round_to_int(2.5, ~mode = \
                Rounding.NearestEven)");
          test_case "argument of the wrong type" `Quick
            (rejects
               "2:21: argument 1 of `Float.to_int` must be a Float, but this \
                is an Int"
               "n = 2\nmain = Float.to_int(n)");
          test_case "converting what is already a float" `Quick
            (hints "this is already a Float, so there is nothing to convert"
               "x : Float = 2.5\nmain = Int.to_float(x)");
          test_case "converting what is already an int" `Quick
            (hints "this is already an Int, so there is nothing to convert"
               "n = 2\nmain = Float.to_int(n)");
          test_case "wrong number of arguments" `Quick
            (rejects
               "1:8: `Float.to_int` takes 1 argument, but this call passes 2"
               "main = Float.to_int(2.5, 1)");
          test_case "passed as a value" `Quick
            (accepts "Option<Int>"
               "fun convert(f : (Float) -> Option<Int>, x : Float) = f(x)\n\
                main = convert(Float.to_int, 2.5)");
          test_case "bound to a name" `Quick
            (accepts "Option<Float>" "widen = Int.to_float\nmain = widen(2)");
          test_case "passed where another function type is needed" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> \
                Option<Float>`"
               (twice ^ "main = twice(Int.to_float, 2)"));
          test_case "without its module, a name is not in scope" `Quick
            (rejects "1:8: there is no function named `round` in scope"
               "main = round(2.5)");
          test_case "without its module, a name is told its module" `Quick
            (hints
               "`Float` and `Rational` each expose a `round`: write \
                `Float.round` or `Rational.round`"
               "main = round(2.5)");
          test_case "former operations are now rounding modes" `Quick (fun () ->
              List.iter
                (fun mode ->
                  hints
                    (Printf.sprintf
                       "use `Float.round(x, ~mode = Rounding.%s)` for a Float \
                        or `Float.round_to_int(x, ~mode = Rounding.%s)` for an \
                        Option<Int>"
                       mode mode)
                    (Printf.sprintf "main = Float.%s(1.5)"
                       (String.lowercase_ascii mode))
                    ())
                [ "Floor"; "Ceiling"; "Truncate" ]);
          test_case "a name that several modules expose is told each" `Quick
            (hints
               "`Bytes`, `Char`, `Float`, `Int`, `List` and `Rational` each \
                expose a `to_string`: write `Bytes.to_string`, \
                `Char.to_string`, `Float.to_string`, `Int.to_string`, \
                `List.to_string` or `Rational.to_string`"
               "main = to_string(1)");
          test_case "the name that Int.to_string had" `Quick
            (rejects "1:8: there is no function named `int_to_string` in scope"
               "main = int_to_string(1)");
          test_case "the name that Int.to_string had is told the new one" `Quick
            (hints "the function is `Int.to_string`" "main = int_to_string(1)");
          test_case "the name that Float.to_string had is told the new one"
            `Quick
            (hints "the function is `Float.to_string`"
               "main = float_to_string(1.5)");
          test_case "a function of a program can have one of the names" `Quick
            (accepts "Int" "fun round(x : Float) : Int = 1\nmain = round(2.5)");
          test_case "a top-level value can have one of the names" `Quick
            (accepts "Int" "ceiling = 10\nmain = ceiling");
          test_case "a parameter can have one of the names" `Quick
            (accepts "Int" "fun f(floor : Int) : Int = floor\nmain = f(1)");
          test_case "a binding can have one of the names" `Quick
            (accepts "Int" "main = let truncate = 1 in truncate");
          test_case "a name in a pattern can be one of them" `Quick
            (accepts "Int" "main = match 1 with | round -> round end");
          test_case "the function of the module is still there beside it" `Quick
            (accepts "Float"
               "fun round(x : Float) : Float = Float.round(x, ~mode = \
                Rounding.NearestAway) + 1\n\
                main = round(2.5)");
          test_case "a name of the former ones can be declared too" `Quick
            (accepts "String"
               "fun int_to_string(n) = Int.to_string(n)\n\
                main = int_to_string(1)");
        ] );
      ( "rounding and aggregates",
        [
          test_case "a closed set of explicit modes" `Quick
            (library_functions "Rounding"
               ~constructors:
                 [
                   "NearestEven";
                   "NearestAway";
                   "NearestTiesPositive";
                   "Floor";
                   "Ceiling";
                   "Truncate";
                 ]
               []);
          test_case "a mode needn't be a literal" `Quick
            (has_signature "display"
               "fun display(x : Rational, mode : Rounding.Mode) : String"
               "fun display(x, mode) = Rational.format(x, ~places = -2, ~mode)\n\
                main = display(1234.5, Rounding.NearestEven)");
          test_case "no implicit rounding mode" `Quick
            (rejects "1:8: this call leaves out `~mode` of `Float.round`"
               "main = Float.round(2.5)");
          test_case "a mode is named" `Quick
            (hints "write `~mode = …`"
               "main = Rational.round_to_int(1.5, Rounding.Floor)");
          test_case "a mode is not a flag" `Quick
            (rejects
               "1:33: the argument `mode` of `Float.round` must be a \
                Rounding.Mode, but this is a Bool"
               "main = Float.round(2.5, ~mode = True)");
          test_case "exact conversion is not a rounding policy" `Quick
            (rejects
               "1:49: the module `Rounding` has no constructor named `Exact`"
               "main = Float.round_to_int(2.5, ~mode = Rounding.Exact)");
          test_case "no implicit number of decimal places" `Quick
            (rejects "1:8: this call leaves out `~places` of `Rational.round`"
               "main = Rational.round(19.995, ~mode = Rounding.NearestEven)");
          test_case "formatting needs the same mode" `Quick
            (rejects "1:8: this call leaves out `~mode` of `Rational.format`"
               "main = Rational.format(19.995, ~places = 2)");
          test_case "empty aggregates default even without literals" `Quick
            (signatures
               [
                 "s : Int";
                 "p : Int";
                 "a : Option<Rational>";
                 "main : Option<Float>";
               ]
               "s = List.sum([])\n\
                p = List.product([])\n\
                a = List.average([])\n\
                main = Float.average([])");
          test_case "averaging needs no equality or ordering" `Quick
            (has_signature "stats"
               "fun stats(xs : List<a>) : Pair<a, Option<Rational>> where a : \
                Exact"
               "fun stats(xs) = Pair(List.sum(xs), List.average(xs))\n\
                main = stats([0.1])");
          test_case "a Float list requires approximate averaging" `Quick
            (hints
               "`List.average` takes a list of exact numbers; for a \
                List<Float>, use `Float.average(…)`"
               "main = List.average([1 /. 3])");
          test_case "a generic sum expects numbers, not necessarily Ints" `Quick
            (rejects
               "1:17: argument 1 of `List.sum` must be a list of numbers, but \
                this is a List<Bool>"
               "main = List.sum([True])");
        ] );
      ( "Bitwise",
        [
          test_case "Bitwise needs an import" `Quick
            (rejects "1:8: the module `Bitwise` is not imported"
               "main = Bitwise.bnot(0)");
          test_case "every function of Bitwise has its type" `Quick
            (library_functions "Bitwise"
               [
                 ("band", "(Int, Int) -> Int");
                 ("bor", "(Int, Int) -> Int");
                 ("bxor", "(Int, Int) -> Int");
                 ("bnot", "(Int) -> Int");
                 ("shift_left", "(Int, Int) -> Int");
                 ("shift_right", "(Int, Int) -> Int");
                 ("shift_right_logical", "(Int, Int, Int) -> Int");
                 ("rotate_left", "(Int, Int, Int) -> Int");
                 ("rotate_right", "(Int, Int, Int) -> Int");
                 ("count_ones", "(Int, Int) -> Int");
                 ("count_zeros", "(Int, Int) -> Int");
                 ("leading_zeros", "(Int, Int) -> Int");
                 ("trailing_zeros", "(Int, Int) -> Int");
                 ("hamming_distance", "(Int, Int, Int) -> Int");
               ]);
          test_case "a mask is named" `Quick
            (hints "write `~mask = …`"
               "import Bitwise\nmain = Bitwise.band(1, 2)");
          test_case "a shift count is named in a pipe too" `Quick
            (hints "write `~by = …`"
               "import Bitwise\nmain = 1 |> Bitwise.shift_left(2)");
          test_case "a rotation requires a named width" `Quick
            (hints "write `~width = …`"
               "import Bitwise\nmain = Bitwise.rotate_right(1, 8, ~by = 2)");
          test_case "Hamming distance compares two peers" `Quick
            (accepts "Int"
               "import Bitwise\n\
                main = Bitwise.hamming_distance(1, 2, ~width = 8)");
          test_case "the complement of an Int, not a Bool" `Quick
            (rejects
               "2:21: argument 1 of `Bitwise.bnot` must be an Int, but this is \
                a Bool"
               "import Bitwise\nmain = Bitwise.bnot(True)");
        ] );
      ( "calendar dates",
        [
          test_case "Date needs an import" `Quick
            (rejects "1:8: the module `Date` is not imported"
               "main = Date.parse(\"1970-01-01\")");
          test_case "the functions and errors of Date" `Quick
            (library_functions "Date"
               ~constructors:
                 [
                   "InvalidFormat";
                   "InvalidYear";
                   "InvalidMonth";
                   "InvalidDay";
                   "OutOfRange";
                 ]
               [
                 ( "from_parts",
                   "(Int, Int, Int) -> Result<Date.Date, Date.Error>" );
                 ("parse", "(String) -> Result<Date.Date, Date.Error>");
                 ("to_string", "(Date.Date) -> String");
                 ( "add_days",
                   "(Date.Date, Int) -> Result<Date.Date, Date.Error>" );
                 ("days_since", "(Date.Date, Date.Date) -> Int");
                 ("before?", "(Date.Date, Date.Date) -> Bool");
                 ("from_epoch_day", "(Int) -> Result<Date.Date, Date.Error>");
                 ("to_epoch_day", "(Date.Date) -> Int");
               ]);
          test_case "all three parts are named" `Quick
            (hints "write `~year = …`"
               "import Date\nmain = Date.from_parts(2024, ~month = 1, ~day = 1)");
          test_case "a date cannot be forged" `Quick
            (rejects
               "1:23: `Date` exposes the type `Date` without its constructors"
               "import Date exposing (Date(..))\nmain = 1");
        ] );
      ( "time of day and timestamps",
        [
          test_case "Time needs an import" `Quick
            (rejects "1:8: the module `Time` is not imported"
               "main = Time.parse(\"09:30\")");
          test_case "Timestamp needs an import" `Quick
            (rejects "1:8: the module `Timestamp` is not imported"
               "main = Timestamp.from_unix_milliseconds(0)");
          test_case "the functions and errors of Time" `Quick
            (library_functions "Time"
               ~constructors:
                 [ "InvalidFormat"; "InvalidTime"; "UnsupportedPrecision" ]
               [
                 ("parse", "(String) -> Result<Time.Time, Time.Error>");
                 ("to_string", "(Time.Time) -> String");
                 ("before?", "(Time.Time, Time.Time) -> Bool");
                 ("from_nanoseconds", "(Int) -> Result<Time.Time, Time.Error>");
                 ("to_nanoseconds", "(Time.Time) -> Int");
               ]);
          test_case "the functions and errors of Timestamp" `Quick
            (library_functions "Timestamp"
               ~constructors:
                 [
                   "InvalidFormat";
                   "BadDate";
                   "BadTime";
                   "InvalidOffset";
                   "OutOfRange";
                   "InexactMilliseconds";
                 ]
               [
                 ("from_utc", "(Date.Date, Time.Time) -> Timestamp.Timestamp");
                 ("date_utc", "(Timestamp.Timestamp) -> Date.Date");
                 ("time_utc", "(Timestamp.Timestamp) -> Time.Time");
                 ( "parse",
                   "(String) -> Result<Timestamp.Timestamp, Timestamp.Error>" );
                 ("to_string", "(Timestamp.Timestamp) -> String");
                 ( "before?",
                   "(Timestamp.Timestamp, Timestamp.Timestamp) -> Bool" );
                 ( "from_unix_milliseconds",
                   "(Int) -> Result<Timestamp.Timestamp, Timestamp.Error>" );
                 ( "to_unix_milliseconds",
                   "(Timestamp.Timestamp) -> Result<Int, Timestamp.Error>" );
               ]);
          test_case "a time cannot be forged" `Quick
            (rejects
               "1:23: `Time` exposes the type `Time` without its constructors"
               "import Time exposing (Time(..))\nmain = 1");
          test_case "the constructor of an instant is private" `Quick
            (rejects
               "1:28: `Timestamp` exposes the type `Timestamp` without its \
                constructors"
               "import Timestamp exposing (Timestamp(..))\nmain = 1");
          test_case "only reading the clock needs a handler" `Quick
            (signatures
               [
                 "fun now() uses Clock.Read : Result<Timestamp.Timestamp, \
                  Timestamp.Error>";
                 "main : Result<Timestamp.Timestamp, Timestamp.Error>";
               ]
               "import Clock\n\
                import Timestamp\n\
                fun now() = Clock.now() |> Timestamp.from_unix_milliseconds()\n\
                main = handle now() with | Clock.now() -> -1 end");
        ] );
      ( "named time zones",
        [
          test_case "TimeZone needs an import" `Quick
            (rejects "1:8: the module `TimeZone` is not imported"
               "main = TimeZone.Gap");
          test_case "Tzdb needs its own import" `Quick
            (rejects "2:8: the module `Tzdb` is not imported"
               "import TimeZone\nmain = Tzdb.v2026f");
          test_case "the snapshots and periods of Tzdb" `Quick
            (library_functions "Tzdb" ~constructors:[ "Period" ]
               [
                 ("v2026c", "Tzdb.Snapshot");
                 ("v2026f", "Tzdb.Snapshot");
                 ("version", "(Tzdb.Snapshot) -> String");
                 ( "periods",
                   "(String, Tzdb.Snapshot) -> Option<List<Tzdb.Period>>" );
               ]);
          test_case "pure lookup and both directions of conversion" `Quick
            (library_functions "TimeZone"
               ~constructors:
                 [
                   "Local";
                   "Gap";
                   "Unique";
                   "Ambiguous";
                   "UnknownZone";
                   "OutsideCoverage";
                   "InvalidRules";
                 ]
               [
                 ( "lookup",
                   "(String, Tzdb.Snapshot) -> Result<TimeZone.TimeZone, \
                    TimeZone.Error>" );
                 ("name", "(TimeZone.TimeZone) -> String");
                 ("version", "(TimeZone.TimeZone) -> String");
                 ( "to_local",
                   "(Timestamp.Timestamp, TimeZone.TimeZone) -> \
                    Result<TimeZone.Local, TimeZone.Error>" );
                 ( "resolve",
                   "(Date.Date, Time.Time, TimeZone.TimeZone) -> \
                    Result<TimeZone.Resolution, TimeZone.Error>" );
               ]);
          test_case "a snapshot cannot be forged" `Quick
            (rejects
               "1:23: `Tzdb` exposes the type `Snapshot` without its \
                constructors"
               "import Tzdb exposing (Snapshot(..))\nmain = 1");
          test_case "a zone cannot be forged" `Quick
            (rejects
               "1:27: `TimeZone` exposes the type `TimeZone` without its \
                constructors"
               "import TimeZone exposing (TimeZone(..))\nmain = 1");
          test_case "the choice of rules is named" `Quick
            (hints "write `~rules = …`"
               "import TimeZone\n\
                import Tzdb\n\
                main = TimeZone.lookup(\"UTC\", Tzdb.v2026f)");
        ] );
      ( "JSON",
        [
          test_case "Json needs an import" `Quick
            (rejects "1:8: the module `Json` is not imported"
               "main = Json.parse(\"null\")");
          test_case "Json.Decode needs its own import" `Quick
            (rejects "2:8: the module `Json.Decode` is not imported"
               "import Json\nmain = Json.Decode.text(Json.Null)");
          test_case "the tree, syntax errors and writers" `Quick
            (library_functions "Json"
               ~constructors:
                 [
                   "Null";
                   "Boolean";
                   "Number";
                   "Text";
                   "Array";
                   "Object";
                   "Error";
                 ]
               [
                 ("spelling", "(Json.Decimal) -> String");
                 ("int", "(Int) -> Json.Value");
                 ("rational", "(Rational) -> Option<Json.Value>");
                 ("float", "(Float) -> Option<Json.Value>");
                 ("describe", "(Json.Error) -> String");
                 ("parse", "(String) -> Result<Json.Value, Json.Error>");
                 ("to_string", "(Json.Value) -> String");
                 ("pretty", "(Json.Value, Int) -> String");
               ]);
          test_case "a number cannot be forged" `Quick
            (rejects "2:13: the constructor `Decimal` is private to `Json`"
               {|import Json
main = Json.Decimal("0,true")|});
          test_case "indentation is named" `Quick
            (hints "write `~indent = …`"
               "import Json\nmain = Json.pretty(Json.Null, 2)");
          test_case "readers are pure functions of a JSON value" `Quick
            (library_functions "Json.Decode"
               ~constructors:
                 [
                   "Syntax";
                   "Missing";
                   "Repeated";
                   "Expected";
                   "Field";
                   "Element";
                 ]
               [
                 ("describe", "(Json.Decode.Error) -> String");
                 ("expected", "(String) -> Result<a, Json.Decode.Error>");
                 ( "parse",
                   "(String, (Json.Value) -> Result<a, Json.Decode.Error>) -> \
                    Result<a, Json.Decode.Error>" );
                 ("text", "(Json.Value) -> Result<String, Json.Decode.Error>");
                 ("bool", "(Json.Value) -> Result<Bool, Json.Decode.Error>");
                 ("int", "(Json.Value) -> Result<Int, Json.Decode.Error>");
                 ( "rational",
                   "(Json.Value) -> Result<Rational, Json.Decode.Error>" );
                 ("float", "(Json.Value) -> Result<Float, Json.Decode.Error>");
                 ( "nullable",
                   "(Json.Value, (Json.Value) -> Result<a, Json.Decode.Error>) \
                    -> Result<Option<a>, Json.Decode.Error>" );
                 ( "array",
                   "(Json.Value, (Json.Value) -> Result<a, Json.Decode.Error>) \
                    -> Result<List<a>, Json.Decode.Error>" );
                 ( "fields",
                   "(Json.Value) -> Result<Json.Decode.Fields, \
                    Json.Decode.Error>" );
                 ( "required",
                   "(Json.Decode.Fields, (Json.Value) -> Result<a, \
                    Json.Decode.Error>, String) -> Result<a, \
                    Json.Decode.Error>" );
                 ( "optional",
                   "(Json.Decode.Fields, (Json.Value) -> Result<a, \
                    Json.Decode.Error>, String) -> Result<Option<a>, \
                    Json.Decode.Error>" );
                 ( "defaulted",
                   "(Json.Decode.Fields, (Json.Value) -> Result<a, \
                    Json.Decode.Error>, String, a) -> Result<a, \
                    Json.Decode.Error>" );
               ]);
          test_case "the representation of object fields is private" `Quick
            (rejects
               "2:10: the constructor `Fields` is private to `Json.Decode`"
               "import Json.Decode as D\nmain = D.Fields([])");
          test_case "the key after a field reader is named even in a pipe"
            `Quick
            (hints "write `~key = …`"
               {|import Json.Decode as D
fun id(fields) = fields |> D.required(D.int, "id")
main = 1|});
          test_case "a defaulted field needs a fallback after the key" `Quick
            (rejects "2:18: this call leaves out `~fallback` of `D.defaulted`"
               {|import Json.Decode as D
fun id(fields) = D.defaulted(fields, D.int, ~key = "id")
main = 1|});
        ] );
      ( "HTTP requests",
        [
          test_case "a request names both the method and the path" `Quick
            (hints
               {|write `Http.request(~method = Http.Get, ~path = ["health"])`|}
               {|import Http
main = Http.request(Http.Get, ["health"])|});
          test_case "a raw target is distinct from a decoded path" `Quick
            (hints
               "the arguments that it takes by name are `~method` and `~target`"
               {|import Http
main = Http.parse_target(~method = Http.Get, ~path = "/health")|});
        ] );
      ( "ordered collections",
        [
          test_case "the functions of Set" `Quick
            (library_functions "Set"
               [
                 ("empty", "() -> Set.Set<a>");
                 ("empty?", "(Set.Set<a>) -> Bool");
                 ("size", "(Set.Set<a>) -> Int");
                 ("contains?", "(Set.Set<a>, a) -> Bool where a : Comparable");
                 ("insert", "(Set.Set<a>, a) -> Set.Set<a> where a : Comparable");
                 ("remove", "(Set.Set<a>, a) -> Set.Set<a> where a : Comparable");
                 ("from_list", "(List<a>) -> Set.Set<a> where a : Comparable");
                 ("to_list", "(Set.Set<a>) -> List<a>");
                 ( "union",
                   "(Set.Set<a>, Set.Set<a>) -> Set.Set<a> where a : Comparable"
                 );
                 ( "intersection",
                   "(Set.Set<a>, Set.Set<a>) -> Set.Set<a> where a : Comparable"
                 );
                 ( "difference",
                   "(Set.Set<a>, Set.Set<a>) -> Set.Set<a> where a : Comparable"
                 );
               ]);
          test_case "the functions of Map" `Quick
            (library_functions "Map"
               [
                 ("empty", "() -> Map.Map<a, b>");
                 ("empty?", "(Map.Map<a, b>) -> Bool");
                 ("size", "(Map.Map<a, b>) -> Int");
                 ("get", "(Map.Map<a, b>, a) -> Option<b> where a : Comparable");
                 ("contains?", "(Map.Map<a, b>, a) -> Bool where a : Comparable");
                 ( "insert",
                   "(Map.Map<a, b>, a, b) -> Map.Map<a, b> where a : Comparable"
                 );
                 ( "remove",
                   "(Map.Map<a, b>, a) -> Map.Map<a, b> where a : Comparable" );
                 ( "update",
                   "(Map.Map<a, b>, (Option<b>) uses e -> Option<b>, a) uses e \
                    -> Map.Map<a, b> where a : Comparable" );
                 ( "from_list",
                   "(List<Pair<a, b>>) -> Map.Map<a, b> where a : Comparable" );
                 ("to_list", "(Map.Map<a, b>) -> List<Pair<a, b>>");
                 ("keys", "(Map.Map<a, b>) -> List<a>");
                 ("values", "(Map.Map<a, b>) -> List<b>");
                 ( "union",
                   "(Map.Map<a, b>, Map.Map<a, b>) -> Map.Map<a, b> where a : \
                    Comparable" );
                 ( "intersection",
                   "(Map.Map<a, b>, Map.Map<a, b>) -> Map.Map<a, b> where a : \
                    Comparable" );
                 ( "difference",
                   "(Map.Map<a, b>, Map.Map<a, b>) -> Map.Map<a, b> where a : \
                    Comparable" );
               ]);
          test_case "a set's constructors are private" `Quick
            (rejects
               "1:22: `Set` exposes the type `Set` without its constructors"
               "import Set exposing (Set(..))\nmain = 1");
          test_case "a map's representation is private" `Quick
            (rejects "2:38: the fields of `Map.Map` are private to `Map`"
               "import Map\nmain = Map.from_list([Pair(1, \"a\")]).entries");
          test_case "set elements must be ordered" `Quick
            (hints
               "`a` needs `Comparable`; there is no implementation of \
                `Comparable` for `Bool`"
               "import Set\nmain = Set.from_list([True])");
          test_case "a map key must be ordered" `Quick
            (rejects
               "2:39: the argument `key` of `Map.insert` must be a value whose \
                type implements `Comparable`, but this is a List<Int>"
               "import Map\n\
                main = Map.insert(Map.empty(), ~key = [1], ~value = True)");
          test_case "a function can be a value but prevents equality" `Quick
            (rejects
               "3:8: `==` can't compare values of type `Map.Map<Int, (Int) -> \
                String>`"
               "import Map\n\
                m = Map.from_list([Pair(1, Int.to_string)])\n\
                main = m == m");
        ] );
      ( "the functions of List and String",
        [
          test_case "identity needs an import" `Quick
            (rejects "1:8: the module `Function` is not imported"
               "main = Function.identity(1)");
          test_case "each use of identity chooses its own type" `Quick
            (accepts "Pair<Int, String>"
               "import Function exposing (identity)\n\
                main = Pair(identity(1), identity(\"one\"))");
          test_case "every function of List has its type" `Quick
            (library_functions "List"
               [
                 ("empty?", "(List<a>) -> Bool");
                 ("length", "(List<a>) -> Int");
                 ("sum", "(List<a>) -> a where a : Numeric");
                 ("product", "(List<a>) -> a where a : Numeric");
                 ("average", "(List<a>) -> Option<Rational> where a : Exact");
                 ("minimum", "(List<a>) -> Option<a> where a : Comparable");
                 ("maximum", "(List<a>) -> Option<a> where a : Comparable");
                 ("first", "(List<a>) -> Option<a>");
                 ("last", "(List<a>) -> Option<a>");
                 ("at", "(List<a>, Int) -> Option<a>");
                 ("contains?", "(List<a>, a) -> Bool where a : Eq");
                 ("find", "(List<a>, (a) uses e -> Bool) uses e -> Option<a>");
                 ("any?", "(List<a>, (a) uses e -> Bool) uses e -> Bool");
                 ("all?", "(List<a>, (a) uses e -> Bool) uses e -> Bool");
                 ("map", "(List<a>, (a) uses e -> b) uses e -> List<b>");
                 ("filter", "(List<a>, (a) uses e -> Bool) uses e -> List<a>");
                 ( "filter_map",
                   "(List<a>, (a) uses e -> Option<b>) uses e -> List<b>" );
                 ( "partition",
                   "(List<a>, (a) uses e -> Bool) uses e -> Pair<List<a>, \
                    List<a>>" );
                 ("fold", "(List<a>, (b, a) uses e -> b, b) uses e -> b");
                 ("sort", "(List<a>) -> List<a> where a : Comparable");
                 ( "sort_by",
                   "(List<a>, (a) uses e -> b) uses e -> List<a> where b : \
                    Comparable" );
                 ("reverse", "(List<a>) -> List<a>");
                 ("take", "(List<a>, Int) -> List<a>");
                 ("drop", "(List<a>, Int) -> List<a>");
                 ("flatten", "(List<List<a>>) -> List<a>");
                 ("zip", "(List<a>, List<b>) -> List<Pair<a, b>>");
                 ("unzip", "(List<Pair<a, b>>) -> Pair<List<a>, List<b>>");
                 ("range", "(Int, Int) -> List<Int>");
                 ("join", "(List<String>, String) -> String");
                 ("to_string", "(List<Char>) -> String");
               ]);
          test_case "the library names arguments by role" `Quick
            test_library_argument_roles;
          test_case "a value that goes through two calls is piped" `Quick
            test_library_pipes_through_two_calls;
          test_case "a call without a name is told the name" `Quick
            test_library_calls_say_the_name;
          test_case "everything it exposes has a doc comment" `Quick
            test_library_is_documented;
          test_case "every function of String has its type" `Quick
            (library_functions "String"
               [
                 ("length", "(String) -> Int");
                 ("at", "(String, Int) -> Option<Char>");
                 ("take", "(String, Int) -> String");
                 ("drop", "(String, Int) -> String");
                 ("pad_start", "(String, Int, Char) -> String");
                 ("pad_end", "(String, Int, Char) -> String");
                 ("to_list", "(String) -> List<Char>");
                 ("split", "(String, String) -> List<String>");
                 ("replace", "(String, String, String) -> String");
                 ("trim", "(String) -> String");
                 ("trim_start", "(String) -> String");
                 ("trim_end", "(String) -> String");
                 ("to_upper", "(String) -> String");
                 ("to_lower", "(String) -> String");
                 ("to_int", "(String) -> Option<Int>");
                 ("to_rational", "(String) -> Option<Rational>");
                 ("to_float", "(String) -> Option<Float>");
                 ("contains?", "(String, String) -> Bool");
                 ("starts_with?", "(String, String) -> Bool");
                 ("ends_with?", "(String, String) -> Bool");
                 ("repeat", "(String, Int) -> String");
               ]);
          test_case "both endpoints of a range are named" `Quick
            (accepts "List<Int>" "main = List.range(~from = 1, ~through = 5)");
          test_case "a positional start is rejected even with a named end"
            `Quick
            (rejects
               "1:19: the argument `from` of `List.range` is passed by name"
               "main = List.range(1, ~through = 5)");
          test_case "give both names when both are missing" `Quick
            (hints "write `List.range(~from = 1, ~through = 5)`"
               "main = List.range(1, 5)");
          test_case "a pipe can't provide a named endpoint" `Quick
            (hints "write the call out: `List.range(~from = …, ~through = …)`"
               "main = 1 |> List.range(~through = 5)");
          test_case "a range under a name of another language" `Quick
            (rejects "1:31: `List.range` has no parameter named `to`"
               "main = List.range(~from = 1, ~to = 5)");
          test_case "a range under a name of another language gets a hint"
            `Quick
            (hints
               "the arguments that it takes by name are `~from` and `~through`"
               "main = List.range(~from = 1, ~to = 5)");
          test_case "an imported range accepts both shorthands" `Quick
            (accepts "List<Int>"
               "import List exposing (range)\n\
                from = 1\n\
                through = 5\n\
                main = range(~from, ~through)");
          test_case "as a function value range takes two positional arguments"
            `Quick
            (accepts "List<Int>" "main = let f = List.range in f(1, 5)");
          test_case "what a search looks for is given by name" `Quick
            (accepts "List<Bool>"
               "main = [\n\
               \  String.contains?(\"hello\", ~part = \"ell\"),\n\
               \  String.starts_with?(\"hello\", ~prefix = \"he\"),\n\
               \  String.ends_with?(\"hello\", ~suffix = \"lo\")\n\
                ]");
          test_case "a part without its name" `Quick
            (rejects
               "1:34: the argument `part` of `String.contains?` is passed by \
                name"
               "main = String.contains?(\"hello\", \"ell\")");
          test_case "a part without its name gets a hint" `Quick
            (hints "write `~part = …`"
               "main = String.contains?(\"hello\", \"ell\")");
          test_case "a prefix without its name" `Quick
            (rejects
               "1:37: the argument `prefix` of `String.starts_with?` is passed \
                by name"
               "main = String.starts_with?(\"hello\", \"he\")");
          test_case "a suffix without its name" `Quick
            (rejects
               "1:35: the argument `suffix` of `String.ends_with?` is passed \
                by name"
               "main = String.ends_with?(\"hello\", \"lo\")");
          test_case "a function over each element" `Quick
            (accepts "List<String>"
               "main = List.map(List.range(~from = 1, ~through = 3), \
                Int.to_string)");
          test_case "the elements a function is True for, and the others" `Quick
            (accepts "Pair<List<Int>, List<Int>>"
               "main = List.partition([1, 2, 3], fn (n) -> n > 1)");
          test_case "the two lists of a partition are taken apart" `Quick
            (has_signature "count"
               "fun count(list : List<a>, f : (a) uses e -> Bool) uses e : Int"
               "fun count(list, f) = let Pair(kept, _) = List.partition(list, \
                f) in List.length(kept)\n\
                main = 1");
          test_case "what a partition is asked has to be a Bool" `Quick
            (rejects
               "1:34: argument 2 of `List.partition` must be a function of \
                type `(Int) -> Bool`, but this is a function of type `(Int) -> \
                Int`"
               "main = List.partition([1, 2, 3], fn (n) -> n + 1)");
          test_case "two lists as one list of pairs" `Quick
            (accepts "List<Pair<Int, String>>"
               "main = List.zip([1, 2], [\"one\", \"two\"])");
          test_case "a list of pairs as two lists" `Quick
            (accepts "Pair<List<Int>, List<String>>"
               "main = List.unzip([Pair(1, \"one\"), Pair(2, \"two\")])");
          test_case "a list that is not of pairs" `Quick
            (rejects
               "1:19: argument 1 of `List.unzip` must be a List<Pair<a, b>>, \
                but this is a List<Int>"
               "main = List.unzip([1, 2])");
          test_case "the function decides the type of the new elements" `Quick
            (accepts "List<Float>"
               "main = List.map([1, 2], fn (n : Int) -> n /. 2)");
          test_case "a fold to another type" `Quick
            (accepts "String"
               "main = List.fold([1, 2], fn (text, n) -> text <> \
                Int.to_string(n), ~initial = \"\")");
          test_case "a fold without what it starts with" `Quick
            (rejects "1:8: this call leaves out `~initial` of `List.fold`"
               "main = List.fold([1, 2], fn (sum, n) -> sum + n)");
          test_case "a fold without what it starts with gets a hint" `Quick
            (hints "write `List.fold(…, …, ~initial = …)`"
               "main = List.fold([1, 2], fn (sum, n) -> sum + n)");
          test_case "an element that may not be there is an Option" `Quick
            (accepts "Int"
               "main = match List.first([1, 2]) with | Some(n) -> n | None -> \
                0 end");
          test_case "a position is an Option too" `Quick
            (accepts "Option<String>"
               "main = List.at([\"a\", \"b\"], ~index = 1)");
          test_case "a list of lists becomes one list" `Quick
            (accepts "List<Int>" "main = List.flatten([[1], [], [2, 3]])");
          test_case "joining takes Strings" `Quick
            (rejects
               "1:18: argument 1 of `List.join` must be a List<String>, but \
                this is a List<Int>"
               "main = List.join([1, 2], ~separator = \", \")");
          test_case "the list comes first" `Quick
            (rejects "1:17: this is a function, but a List<a> is expected here"
               "main = List.map(fn (n) -> n + 1, [1])");
          test_case "a function for elements of another type" `Quick
            (rejects
               "2:22: argument 2 of `List.map` must be a function of type \
                `(Int) -> a`, but this is a function of type `(Float) -> \
                Option<Int>`"
               "n = 1\nmain = List.map([n], Float.to_int)");
          test_case "membership needs elements that can be compared" `Quick
            (rejects
               "1:23: argument 1 of `List.contains?` must be a List<a>, but \
                this is a List<(b) -> b>"
               "main = List.contains?([fn (n) -> n], ~element = fn (n) -> n)");
          test_case "membership among functions gets a hint" `Quick
            (hints "`a` needs `Eq`; functions don't support equality"
               "main = List.contains?([fn (n) -> n], ~element = fn (n) -> n)");
          test_case "wrong number of arguments" `Quick
            (rejects "1:8: `List.map` takes 2 arguments, but this call passes 1"
               "main = List.map([1, 2])");
          test_case "a String function on a list" `Quick
            (rejects
               "1:25: argument 1 of `String.contains?` must be a String, but \
                this is a List<String>"
               "main = String.contains?([\"a\"], ~part = \"a\")");
          test_case "passed as a value" `Quick
            (accepts "List<Bool>" "main = List.map([[1], []], List.empty?)");
          test_case "a foreign function of String passed as a value" `Quick
            (accepts "Bool"
               "fun both(f : (String, String) -> Bool) : Bool = f(\"ab\", \"a\")\n\
                main = both(String.contains?) and both(String.starts_with?)");
          test_case "List is a type and a module" `Quick
            (accepts "List<Int>" "main : List<Int> = List.reverse([1, 2])");
          test_case "String is a type and a module" `Quick
            (accepts "String"
               "main : String = String.repeat(\"ab\", ~times = 2)");
          test_case "the module of List has no type" `Quick
            (rejects "1:10: the module `List` has no type named `List`"
               "x : List.List<Int> = [1]\nmain = 1");
          test_case "the module of List has no type gets a hint" `Quick
            (hints "`List` exposes no types"
               "x : List.List<Int> = [1]\nmain = 1");
          test_case "without its module, a name is not in scope" `Quick
            (rejects "1:8: there is no function named `map` in scope"
               "main = map([1], fn (n) -> n)");
          test_case "without its module, a name is told its module" `Quick
            (hints
               "`List` exposes `filter`: write `List.filter`, or list it in \
                the import, as in `import List exposing (filter)`"
               "main = filter([1], fn (n) -> n > 0)");
          test_case "a name that both modules expose is told both" `Quick
            (hints
               "`List` and `String` each expose a `contains?`: write \
                `List.contains?` or `String.contains?`"
               "main = contains?([1], 1)");
          test_case "a name that three modules expose is told each" `Quick
            (hints
               "`List`, `Option` and `Result` each expose a `map`: write \
                `List.map`, `Option.map` or `Result.map`"
               "main = map([1], fn (n) -> n)");
          test_case "a name that an import lists" `Quick
            (accepts "Int"
               "import List exposing (map, length)\n\
                main = length(map([1], fn (n) -> n + 1))");
          test_case "an import of List that lists nothing" `Quick
            (files_reject "main.nite:1:8: `List` is imported in every file"
               [ ("main.nite", "import List\nmain = 1") ]);
          test_case "one name listed from both modules" `Quick
            (rejects "2:23: `contains?` is already imported"
               "import String exposing (contains?)\n\
                import List exposing (contains?)\n\
                main = 1");
          test_case "a function of a program can have one of the names" `Quick
            (accepts "Int"
               "fun length(list) =\n\
               \  match list with | [] -> 0 | _ :: rest -> 1 + length(rest) end\n\
                main = length([1]) + List.length([2])");
          test_case "a parameter can have one of the names" `Quick
            (accepts "Int"
               "fun f(first : Int, last : Int) : Int = first + last\n\
                main = f(1, 2)");
          test_case "what a module of the library keeps to itself" `Quick
            (rejects "1:13: the module `List` has no value named `length_from`"
               "main = List.length_from([1], 0)");
          test_case "what a module of the library keeps to itself gets a hint"
            `Quick
            (hints
               "`String` exposes `at`, `contains?`, `drop`, `ends_with?`, \
                `length`, `pad_end`, `pad_start`, `repeat`, `replace`, \
                `split`, `starts_with?`, `take`, `to_float`, `to_int`, \
                `to_list`, `to_lower`, `to_rational`, `to_upper`, `trim`, \
                `trim_end` and `trim_start`"
               "main = String.repeat_onto(\"a\", 1, \"\")");
          test_case "what a module of the library keeps to itself, in an import"
            `Quick
            (rejects "1:23: the module `List` has no value named `map_onto`"
               "import List exposing (map_onto)\nmain = 1");
          test_case "a name from another language" `Quick
            (rejects "1:13: the module `List` has no value named `head`"
               "main = List.head([1])");
          test_case "each name from another language is told the function"
            `Quick (fun () ->
              List.iter
                (fun (written, function_name) ->
                  hints
                    (Printf.sprintf "the function is `%s`" function_name)
                    (Printf.sprintf "fun it() = %s\nmain = 1" written)
                    ();
                  (* The function that the hint names is there. *)
                  ignore
                    (checked
                       (Printf.sprintf "fun it() = %s\nmain = 1" function_name)))
                [
                  ("List.head", "List.first");
                  ("List.hd", "List.first");
                  ("List.nth", "List.at");
                  ("List.contains", "List.contains?");
                  ("List.member", "List.contains?");
                  ("List.member?", "List.contains?");
                  ("List.mem", "List.contains?");
                  ("List.find_opt", "List.find");
                  ("List.any", "List.any?");
                  ("List.exists", "List.any?");
                  ("List.all", "List.all?");
                  ("List.for_all", "List.all?");
                  ("List.foldl", "List.fold");
                  ("List.fold_left", "List.fold");
                  ("List.reduce", "List.fold");
                  ("List.rev", "List.reverse");
                  ("List.concat", "List.flatten");
                  ("List.split_with", "List.partition");
                  ("List.combine", "List.zip");
                  ("List.is_empty", "List.empty?");
                  ("List.isEmpty", "List.empty?");
                  ("Bytes.size", "Bytes.length");
                  ("Bytes.get", "Bytes.at");
                  ("String.join", "List.join");
                  ("String.concat", "List.join");
                  ("String.contains", "String.contains?");
                  ("String.starts_with", "String.starts_with?");
                  ("String.startsWith", "String.starts_with?");
                  ("String.ends_with", "String.ends_with?");
                  ("String.endsWith", "String.ends_with?");
                  ("String.fromInt", "Int.to_string");
                  ("String.fromFloat", "Float.to_string");
                  ("String.fromChar", "Char.to_string");
                  ("String.from_char", "Char.to_string");
                  ("String.len", "String.length");
                  ("String.size", "String.length");
                  ("String.get", "String.at");
                  ("String.nth", "String.at");
                  ("String.char_at", "String.at");
                  ("String.charAt", "String.at");
                  ("String.left", "String.take");
                  ("String.drop_left", "String.drop");
                  ("String.dropLeft", "String.drop");
                  ("String.pad_left", "String.pad_start");
                  ("String.padLeft", "String.pad_start");
                  ("String.pad_leading", "String.pad_start");
                  ("String.padStart", "String.pad_start");
                  ("String.pad_right", "String.pad_end");
                  ("String.padRight", "String.pad_end");
                  ("String.pad_trailing", "String.pad_end");
                  ("String.padEnd", "String.pad_end");
                  ("String.toList", "String.to_list");
                  ("String.chars", "String.to_list");
                  ("String.to_chars", "String.to_list");
                  ("String.codepoints", "String.to_list");
                  ("String.to_charlist", "String.to_list");
                  ("String.fromList", "List.to_string");
                  ("String.from_list", "List.to_string");
                  ("String.of_list", "List.to_string");
                  ("String.from_chars", "List.to_string");
                  ("String.split_on_char", "String.split");
                  ("String.split_on", "String.split");
                  ("String.replace_all", "String.replace");
                  ("String.replaceAll", "String.replace");
                  ("String.strip", "String.trim");
                  ("String.trim_left", "String.trim_start");
                  ("String.trimLeft", "String.trim_start");
                  ("String.trim_leading", "String.trim_start");
                  ("String.trimStart", "String.trim_start");
                  ("String.lstrip", "String.trim_start");
                  ("String.trim_right", "String.trim_end");
                  ("String.trimRight", "String.trim_end");
                  ("String.trim_trailing", "String.trim_end");
                  ("String.trimEnd", "String.trim_end");
                  ("String.rstrip", "String.trim_end");
                  ("String.toUpper", "String.to_upper");
                  ("String.toUpperCase", "String.to_upper");
                  ("String.to_uppercase", "String.to_upper");
                  ("String.uppercase", "String.to_upper");
                  ("String.upcase", "String.to_upper");
                  ("String.toLower", "String.to_lower");
                  ("String.toLowerCase", "String.to_lower");
                  ("String.to_lowercase", "String.to_lower");
                  ("String.lowercase", "String.to_lower");
                  ("String.downcase", "String.to_lower");
                  ("String.toInt", "String.to_int");
                  ("String.to_integer", "String.to_int");
                  ("Int.parse", "String.to_int");
                  ("Int.from_string", "String.to_int");
                  ("Int.of_string", "String.to_int");
                  ("String.toFloat", "String.to_float");
                  ("Float.parse", "String.to_float");
                  ("Float.from_string", "String.to_float");
                  ("Float.of_string", "String.to_float");
                  ("Char.toCode", "Char.to_int");
                  ("Char.to_code", "Char.to_int");
                  ("Char.code", "Char.to_int");
                  ("Char.fromCode", "Int.to_char");
                  ("Char.from_code", "Int.to_char");
                  ("Char.from_int", "Int.to_char");
                  ("Char.chr", "Int.to_char");
                  ("Char.isDigit", "Char.digit?");
                  ("Char.is_digit", "Char.digit?");
                  ("Char.digit", "Char.digit?");
                  ("Char.isSpace", "Char.whitespace?");
                  ("Char.is_space", "Char.whitespace?");
                  ("Char.is_whitespace", "Char.whitespace?");
                  ("Char.whitespace", "Char.whitespace?");
                  ("Option.withDefault", "Option.with_default");
                  ("Option.value", "Option.with_default");
                  ("Option.unwrap_or", "Option.with_default");
                  ("Option.unwrap", "Option.with_default");
                  ("Option.andThen", "Option.and_then");
                  ("Option.flat_map", "Option.and_then");
                  ("Option.flatMap", "Option.and_then");
                  ("Option.bind", "Option.and_then");
                  ("Option.try", "Option.and_then");
                  ("Option.chain", "Option.and_then");
                  ("Result.withDefault", "Result.with_default");
                  ("Result.value", "Result.with_default");
                  ("Result.unwrap_or", "Result.with_default");
                  ("Result.unwrap", "Result.with_default");
                  ("Result.mapError", "Result.map_error");
                  ("Result.map_err", "Result.map_error");
                  ("Result.andThen", "Result.and_then");
                  ("Result.flat_map", "Result.and_then");
                  ("Result.flatMap", "Result.and_then");
                  ("Result.bind", "Result.and_then");
                  ("Result.try", "Result.and_then");
                  ("Result.chain", "Result.and_then");
                  ("Pair.fst", "Pair.first");
                  ("Pair.snd", "Pair.second");
                ]);
          test_case "a name from another language in an import" `Quick
            (hints "the function is `List.join`"
               "import String exposing (join)\nmain = 1");
          test_case "a module of a program is not told another language's name"
            `Quick
            (files_hint "`Shape` exposes `area`, `big` and `unit`"
               (with_shape "import Shape\nmain = Shape.head"));
        ] );
      ( "Unit",
        [
          test_case "the module exposes just the constructor" `Quick
            (library_functions "Unit" ~constructors:[ "Unit" ] []);
          test_case "the type and its one value need no import" `Quick
            (accepts "Unit" "main : Unit = Unit");
          test_case "a qualified name denotes the same value" `Quick
            (accepts "Bool" "main = Unit.Unit == Unit");
          test_case "its one pattern covers the type" `Quick
            (has_signature "f" "fun f(x : Unit) : Bool"
               "fun f(x) = match x with | Unit -> True end\nmain = f(Unit)");
          test_case "a binding asks for the whole answer, more than once" `Quick
            (has_signature "both"
               "fun both(f : (a) uses e -> Unit) uses e : b where a : Numeric, \
                b : Numeric"
               "fun both(f) = let Unit = f(1) Unit.Unit = f(2) in 3\nmain = 0");
          test_case "a part can be Unit" `Quick
            (has_signature "f" "fun f(pair : Pair<a, Unit>) : a"
               "fun f(pair) = let Pair(x, Unit) = pair in x\nmain = 1");
          test_case "a binding cannot discard a Result" `Quick
            (rejects
               "1:12: `Unit` is a constructor of `Unit`, but the value matched \
                here is a Result<Unit, a>"
               "main = let Unit = Ok(Unit) in 1");
          test_case "a binding cannot discard a Result, with a hint" `Quick
            (hints
               "`Unit = …` checks the whole answer; use a `match` to handle \
                both cases of the `Result`"
               "main = let Unit = Ok(Unit) in 1");
          test_case "a binding cannot discard an Option" `Quick
            (hints
               "`Unit = …` checks the whole answer; use a `match` to handle \
                both cases of the `Option`"
               "main = let Unit = Some(Unit) in 1");
          test_case "a type named Unit" `Quick
            (rejects "1:6: the type `Unit` is already defined"
               "type Unit = Unit\nmain = Unit");
          test_case "a copy of the standard type gets a hint" `Quick
            (hints
               "every file has `type Unit = Unit` without an import; leave \
                this declaration out"
               "type Unit = Unit\nmain = Unit");
          test_case "a different type named Unit needs a different name" `Quick
            (hints
               "`Unit` is a type of the standard library, and every file has \
                it without an import; give this one another name"
               "type Unit = Meter | Foot\nmain = Meter");
          test_case "a constructor of the same name in a file of the library"
            `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (x)\n\
                     type Mark = Unit\n\
                     x = let Unit = Unit in 1")
               "midnite/Bool.nite:3:9: only the `Unit` of the standard library \
                can stand alone in a binding"
               [ ("main.nite", "import Bool\nmain = Bool.x") ]);
        ] );
      ( "pairs",
        [
          test_case "every function of Pair has its type" `Quick
            (library_functions "Pair" ~constructors:[ "Pair" ]
               [
                 ("first", "(Pair<a, b>) -> a"); ("second", "(Pair<a, b>) -> b");
               ]);
          test_case "two values of two types" `Quick
            (accepts "Pair<Int, String>" "main = Pair(1, \"one\")");
          test_case "a pair in a pair" `Quick
            (accepts "Pair<Pair<Int, Rational>, List<Bool>>"
               "main = Pair(Pair(1, 2.5), [True])");
          test_case "the first of the two" `Quick
            (accepts "Int" "main = Pair.first(Pair(1, \"one\"))");
          test_case "the second of the two" `Quick
            (accepts "String" "main = Pair.second(Pair(1, \"one\"))");
          test_case "a function that returns two things" `Quick
            (has_signature "halves" "fun halves(n : Int) : Pair<Int, Int>"
               "fun halves(n) = Pair(n div 2, n - n div 2)\nmain = 1");
          test_case "a pair is matched like any value" `Quick
            (has_signature "swap" "fun swap(pair : Pair<a, b>) : Pair<b, a>"
               "fun swap(pair) = match pair with | Pair(a, b) -> Pair(b, a) end\n\
                main = 1");
          test_case "two values are matched together" `Quick
            (has_signature "merge"
               "fun merge(left : List<a>, right : List<a>) : List<a> where a : \
                Comparable"
               "fun merge(left, right) =\n\
               \  match Pair(left, right) with\n\
               \  | Pair([], _) -> right\n\
               \  | Pair(_, []) -> left\n\
               \  | Pair(l :: ls, r :: rs) ->\n\
               \      if l <= r then l :: merge(ls, right) else r :: \
                merge(left, rs)\n\
               \  end\n\
                main = 1");
          test_case "a match on a pair covers both parts" `Quick
            (rejects
               "2:3: this `match` does not cover every case: nothing matches \
                `Pair(False, True)`"
               "fun both(a, b) =\n\
               \  match Pair(a, b) with\n\
               \  | Pair(True, _) -> 1\n\
               \  | Pair(False, False) -> 2\n\
               \  end\n\
                main = 1");
          test_case "two pairs are compared" `Quick
            (accepts "Bool" "main = Pair(1, \"one\") == Pair(1, \"one\")");
          test_case "a pair of functions is not" `Quick
            (rejects
               "2:8: `==` can't compare values of type `Pair<(Int) -> Int, \
                Int>`"
               "fun f(n) = n + 1\nmain = Pair(f, 1) == Pair(f, 1)");
          test_case "in a module of a program too" `Quick
            (files_have_signatures
               [ "main : Pair<Int, Int>" ]
               [
                 ( "A.nite",
                   "module A exposing (twice)\nfun twice(n) = Pair(n, n)" );
                 ("main.nite", "import A\nmain = A.twice(1)");
               ]);
          test_case "a function of Pair that an import lists" `Quick
            (accepts "Int"
               "import Pair exposing (first)\nmain = first(Pair(1, \"one\"))");
          test_case "a type named Pair" `Quick
            (rejects "1:6: the type `Pair` is already defined"
               "type Pair<a, b> = Pair(a, b)\nmain = 1");
          test_case "a type named Pair gets a hint" `Quick
            (hints
               "`Pair` is a type of the standard library, and every file has \
                it without an import; give this one another name"
               "type Pair<a, b> = Pair(a, b)\nmain = 1");
          test_case "a constructor named Pair" `Quick
            (rejects "1:12: the constructor `Pair` is already defined"
               "type Two = Pair(Int, Int)\nmain = 1");
          test_case "three values" `Quick
            (rejects "1:8: `Pair` takes 2 arguments, but this call passes 3"
               "main = Pair(1, 2, 3)");
          test_case "three values are told where they belong" `Quick
            (hints
               "a pair is two values; three or more belong in a type that \
                names each one, as in `type Point = Point(x : Float, y : \
                Float, z : Float)`"
               "main = Pair(1, 2, 3)");
          test_case "one value has nothing more to say" `Quick
            (has_no_hint "main = Pair(1)");
          test_case "a part read with a dot" `Quick
            (rejects "1:19: `Pair` has no named fields"
               "main = Pair(1, 2).first");
          test_case "a part read with a dot is told the function" `Quick
            (hints "write `Pair.first(…)` or `… |> Pair.first()`"
               "main = Pair(1, 2).first");
          test_case "fst, as in OCaml and Haskell" `Quick
            (rejects "1:8: there is no function named `fst` in scope"
               "main = fst(Pair(1, 2))");
          test_case "fst is told the function" `Quick
            (hints "the function is `Pair.first`" "main = fst(Pair(1, 2))");
          test_case "snd is told the function" `Quick
            (hints "the function is `Pair.second`" "main = snd(Pair(1, 2))");
          test_case "the module Tuple, as in Elm" `Quick
            (rejects "1:8: the module `Tuple` is not imported"
               "main = Tuple.first(Pair(1, 2))");
          test_case "the module Tuple is told Pair" `Quick
            (hints
               "two values together are a pair, and its module is `Pair`: \
                write `Pair.first`"
               "main = Tuple.first(Pair(1, 2))");
          test_case "the constructor Tuple is told Pair" `Quick
            (hints
               "two values together are written `Pair(…, …)`, as in `Pair(1, \
                \"one\")`"
               "main = Tuple(1, 2)");
          test_case "the type Tuple is told Pair" `Quick
            (hints
               "the type of two values together is `Pair`, as in `Pair<Int, \
                String>`"
               "x : Tuple<Int, Int> = Pair(1, 2)\nmain = 1");
        ] );
      ( "the functions of Option and Result",
        [
          test_case "every function of Option has its type" `Quick
            (library_functions "Option" ~constructors:[ "Some"; "None" ]
               [
                 ("with_default", "(Option<a>, a) -> a");
                 ("map", "(Option<a>, (a) uses e -> b) uses e -> Option<b>");
                 ( "and_then",
                   "(Option<a>, (a) uses e -> Option<b>) uses e -> Option<b>" );
               ]);
          test_case "every function of Result has its type" `Quick
            (library_functions "Result" ~constructors:[ "Ok"; "Err" ]
               [
                 ("with_default", "(Result<a, b>, a) -> a");
                 ( "map",
                   "(Result<a, b>, (a) uses e -> c) uses e -> Result<c, b>" );
                 ( "and_then",
                   "(Result<a, b>, (a) uses e -> Result<c, b>) uses e -> \
                    Result<c, b>" );
                 ( "map_error",
                   "(Result<a, b>, (b) uses e -> c) uses e -> Result<a, c>" );
               ]);
          test_case "a default for an element that may not be there" `Quick
            (accepts "Int"
               "main = Option.with_default(List.first([1, 2]), ~fallback = 0)");
          test_case "the default has the type of the value" `Quick
            (rejects
               "1:60: the argument `fallback` of `Option.with_default` must be \
                a number, but this is a String"
               "main = Option.with_default(List.first([1, 2]), ~fallback = \
                \"none\")");
          test_case "the Option comes first" `Quick
            (rejects
               "1:28: argument 1 of `Option.with_default` must be an \
                Option<a>, but this is a number"
               "main = Option.with_default(0, ~fallback = Some(1))");
          test_case "a function over the value decides the new type" `Quick
            (accepts "Option<String>"
               "main = Option.map(List.first([1, 2]), Int.to_string)");
          test_case "a function over the value of another type" `Quick
            (rejects
               "2:28: argument 2 of `Option.map` must be a function of type \
                `(Int) -> a`, but this is a function of type `(Float) -> \
                Option<Int>`"
               "n = 1\nmain = Option.map(Some(n), Float.to_int)");
          test_case "a default for a Result needs no type for the error" `Quick
            (accepts "Int" "main = Result.with_default(Ok(1), ~fallback = 0)");
          test_case "a function over the value keeps the error" `Quick
            (accepts "Result<String, Bool>"
               "fun check(n) = if n > 0 then Ok(n) else Err(False)\n\
                main = Result.map(check(1), Int.to_string)");
          test_case "a function over the error keeps the value" `Quick
            (accepts "Result<Int, String>"
               "fun check(n) = if n > 0 then Ok(n) else Err(n)\n\
                main = Result.map_error(check(1), Int.to_string)");
          test_case "a function over the error takes the error" `Quick
            (rejects
               "2:35: argument 2 of `Result.map_error` must be a function of \
                type `(Bool) -> a`, but this is a function of type `(Int) -> \
                String`"
               "fun check(n) = if n > 0 then Ok(n) else Err(False)\n\
                main = Result.map_error(check(1), Int.to_string)");
          test_case "passed as a value" `Quick
            (accepts "List<Int>"
               "fun or_zero(option) = Option.with_default(option, ~fallback = 0)\n\
                main = List.map([Some(1), None], or_zero)");
          test_case "listed in an import" `Quick
            (accepts "Int"
               "import Option exposing (with_default)\n\
                main = with_default(Some(1), ~fallback = 0)");
          test_case "the same name listed from both modules" `Quick
            (rejects "2:25: `with_default` is already imported"
               "import Option exposing (with_default)\n\
                import Result exposing (with_default)\n\
                main = 1");
          test_case "a program can have a function of one of the names" `Quick
            (accepts "Int"
               "fun with_default(option, fallback) =\n\
               \  match option with | Some(value) -> value | None -> fallback \
                end\n\
                main = with_default(Some(1), 0) + Option.with_default(None, \
                ~fallback = 2)");
          test_case "a next step that may have no answer" `Quick
            (accepts "Option<String>"
               "fun named(n) = if n > 0 then Some(Int.to_string(n)) else None\n\
                main = Option.and_then(List.first([1, 2]), named)");
          test_case "a next step makes no Option of an Option" `Quick
            (accepts "Option<Int>"
               "main = Option.and_then(Some(Some(1)), fn (inner) -> inner)");
          test_case "the steps of an Option through a pipe" `Quick
            (accepts "String"
               "fun chosen(places, names) =\n\
               \  places\n\
               \  |> List.first()\n\
               \  |> Option.and_then(fn (index) -> List.at(names, ~index))\n\
               \  |> Option.with_default(~fallback = \"nobody\")\n\
                main = chosen([1], [\"ann\", \"bob\"])");
          test_case "a step that always has an answer is for map" `Quick
            (rejects
               "1:33: argument 2 of `Option.and_then` must be a function of \
                type `(Int) -> Option<a>`, but this is a function of type \
                `(Int) -> Int`"
               "main = Option.and_then(Some(1), fn (n) -> n + 1)");
          test_case "a next step that can fail" `Quick
            (accepts "Result<Int, String>"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                main = Result.and_then(half(8), half)");
          test_case "the steps of a Result through a pipe" `Quick
            (accepts "Result<String, String>"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                main =\n\
               \  half(8)\n\
               \  |> Result.and_then(half)\n\
               \  |> Result.and_then(half)\n\
               \  |> Result.map(Int.to_string)");
          test_case "every step of a Result has one type of error" `Quick
            (rejects
               "2:35: argument 2 of `Result.and_then` must be a function of \
                type `(Int) -> Result<a, String>`, but this is a function of \
                type `(Int) -> Result<Int, Int>`"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                main = half(4) |> Result.and_then(fn (n) -> if n > 1 then \
                Ok(n) else Err(0))");
          test_case "the error of a step made into the one of the others" `Quick
            (accepts "Result<Int, String>"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                fun small(n) = if n < 10 then Ok(n) else Err(n)\n\
                main =\n\
               \  half(4)\n\
               \  |> Result.and_then(fn (n) -> small(n) |> \
                Result.map_error(Int.to_string))");
          test_case "an Option in the chain of a Result" `Quick
            (rejects
               "2:8: the value before a `|>` is the first argument of \
                `Result.and_then`, which must be a Result<a, b>, but this is \
                an Option<Int>"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                main = Some(4) |> Result.and_then(half)");
          test_case "a Result in the chain of an Option" `Quick
            (rejects
               "2:8: the value before a `|>` is the first argument of \
                `Option.and_then`, which must be an Option<a>, but this is a \
                Result<Int, String>"
               "fun half(n) = if n mod 2 == 0 then Ok(n div 2) else Err(\"odd\")\n\
                main = half(4) |> Option.and_then(fn (n) -> Some(n))");
          test_case "the next step has no name" `Quick
            (rejects
               "1:36: the parameter `f` of `Option.and_then` has no `~`, so \
                its argument is not given by name"
               "main = Some(1) |> Option.and_then(~f = fn (n) -> Some(n))");
          test_case "the same name listed from one of the modules" `Quick
            (accepts "Option<Int>"
               "import Option exposing (and_then)\n\
                main = and_then(Some(1), fn (n) -> Some(n + 1))");
          test_case "a function that turns one into the other is not there"
            `Quick
            (rejects "1:15: the module `Option` has no value named `to_result`"
               "main = Option.to_result(Some(1), ~error = \"none\")");
          test_case "a name that is not there is told what the module has"
            `Quick
            (hints "`Option` exposes `and_then`, `map` and `with_default`"
               "main = Option.to_result(Some(1), ~error = \"none\")");
        ] );
      ( "if",
        [
          test_case "branches of the same type" `Quick
            (accepts "Int" "main = if 1 < 2 then 3 else 4");
          test_case "condition must be a bool" `Quick
            (rejects
               "1:11: the condition of an `if` must be a Bool, but this is a \
                number"
               "main = if 1 then 2 else 3");
          test_case "branches must agree" `Quick
            (rejects
               ~related:("1:21", "1", "the `then` branch is a number")
               "1:28: both branches of an `if` must have the same type, but \
                the `else` branch is a Bool"
               "main = if True then 1 else False");
          test_case
            "the else branch can settle the parameter in the then branch" `Quick
            (has_no_related
               {|fun choose(x, b) = if b then x else let doubled = x * 2 in "text"
main = 0|});
        ] );
      ( "functions",
        [
          test_case "recursion" `Quick
            (accepts "Int"
               "fun factorial(n : Int) : Int =\n\
               \  if n <= 1 then 1 else n * factorial(n - 1)\n\
                main = factorial(5)");
          test_case "mutual recursion in any order" `Quick
            (accepts "Bool"
               "main = is_even(10)\n\
                fun is_even(n : Int) : Bool = if n == 0 then True else \
                is_odd(n - 1)\n\
                fun is_odd(n : Int) : Bool = if n == 0 then False else \
                is_even(n - 1)");
          test_case "no parameters" `Quick
            (accepts "Float" "fun half() : Float = 0.5\nmain = half()");
          test_case "too many arguments" `Quick
            (rejects "2:8: `f` takes 1 argument, but this call passes 2"
               "fun f(a : Int) : Int = a\nmain = f(1, 2)");
          test_case "too few arguments" `Quick
            (rejects "2:8: `f` takes 2 arguments, but this call passes 1"
               "fun f(a : Int, b : Int) : Int = a\nmain = f(1)");
          test_case "argument of the wrong type" `Quick
            (rejects
               "2:13: argument 2 of `f` must be a Bool, but this is a number"
               "fun f(a : Int, b : Bool) : Int = a\nmain = f(1, 2)");
          test_case "body of the wrong type" `Quick
            (rejects
               "1:25: `f` is declared to return a Bool, but its body is an Int"
               "fun f(a : Int) : Bool = a\nmain = 1");
          test_case "unknown function" `Quick
            (rejects "1:8: there is no function named `f` in scope"
               "main = f(1)");
          test_case "calling a value" `Quick
            (rejects
               "2:8: `x` is an Int, not a function, so it cannot be called"
               "x = 1\nmain = x(2)");
          test_case "calling the result of a call that is not a function" `Quick
            (rejects
               "2:8: this is an Int, not a function, so it cannot be called"
               "fun f() : Int = 1\nmain = f()()");
        ] );
      ( "functions whose names end in a question mark",
        [
          test_case "one that returns a Bool" `Quick
            (accepts "Bool" "fun even?(n) = n mod 2 == 0\nmain = even?(2)");
          test_case "its signature" `Quick
            (has_signature "even?" "fun even?(n : Int) : Bool"
               "fun even?(n) = n mod 2 == 0\nmain = even?(2)");
          test_case "with the return type written as well" `Quick
            (accepts "Bool"
               "fun even?(n : Int) : Bool = n mod 2 == 0\nmain = even?(2)");
          test_case "a body that is not a Bool" `Quick
            (rejects
               "1:15: `big?` ends in `?`, so it returns a Bool, but its body \
                is a number"
               "fun big?(n) = n + 1\nmain = 1");
          test_case "a body that is not a Bool gets a hint" `Quick
            (hints
               "a function whose name ends in `?` answers with `True` or \
                `False`; leave the `?` out of the name if `big?` is meant to \
                return something else"
               "fun big?(n) = n + 1\nmain = 1");
          test_case "a return type that is not Bool" `Quick
            (rejects
               "1:15: `big?` ends in `?`, so it returns a Bool, but it is \
                declared to return an Int"
               "fun big?(n) : Int = n + 1\nmain = 1");
          test_case "a return type that is not Bool gets a hint" `Quick
            (hints
               "a function whose name ends in `?` answers with `True` or \
                `False`; leave the `?` out of the name if `big?` is meant to \
                return something else"
               "fun big?(n) : Int = n + 1\nmain = 1");
          test_case "a return type that is a type variable" `Quick
            (rejects
               "1:20: `same?` ends in `?`, so it returns a Bool, but it is \
                declared to return a value of type `a`"
               "fun same?(x : a) : a = x\nmain = 1");
          test_case "a return type that holds a Bool" `Quick
            (rejects
               "1:15: `any?` ends in `?`, so it returns a Bool, but it is \
                declared to return an Option<Bool>"
               "fun any?(x) : Option<Bool> = Some(x)\nmain = 1");
          test_case "the name states the result, as a return type would" `Quick
            (has_signature "same?" "fun same?(x : Bool) : Bool"
               "fun same?(x) = x\nmain = same?(True)");
          test_case "the name completes the type for recursive calls" `Quick
            (has_signature "nested?" "fun nested?(x : a, n : Int) : Bool"
               "fun nested?(x : a, n : Int) =\n\
               \  if n == 0 then True else nested?(Some(x), n - 1)\n\
                main = nested?(1, 2)");
          test_case "it can be used before its definition" `Quick
            (accepts "Bool"
               "main = even?(10)\n\
                fun even?(n) = if n == 0 then True else odd?(n - 1)\n\
                fun odd?(n) = if n == 0 then False else even?(n - 1)");
          test_case "a use that takes its result for something else" `Quick
            (rejects "1:16: `+` needs a number, but this is a Bool"
               "fun f(n) = n + positive?(n)\nfun positive?(n) = n > 0\nmain = 1");
          test_case "generic, with a constraint" `Quick
            (has_signature "same?" "fun same?(a : t, b : t) : Bool where t : Eq"
               "fun same?(a : t, b : t) where t : Eq = a == b\n\
                main = same?(1, 1) and same?(\"a\", \"b\")");
          test_case "passed as a value" `Quick
            (accepts "List<Int>"
               "fun even?(n) = n mod 2 == 0\n\
                main = List.filter([1, 2, 3], even?)");
          test_case "in a let block" `Quick
            (accepts "Bool" "main = let fun small?(n) = n < 10 in small?(1)");
          test_case "in a let block, with a body that is not a Bool" `Quick
            (rejects
               "1:28: `small?` ends in `?`, so it returns a Bool, but its body \
                is a number"
               "main = let fun small?(n) = n + 10 in small?(1)");
          test_case "a function without one can return a Bool too" `Quick
            (has_signature "is_even" "fun is_even(n : Int) : Bool"
               "fun is_even(n) = n mod 2 == 0\nmain = is_even(2)");
          test_case "the two spellings are two functions" `Quick
            (accepts "Bool"
               "fun even(n) = n mod 2 == 0\n\
                fun even?(n) = even(n)\n\
                main = even?(2)");
          test_case "one that is not defined" `Quick
            (rejects "1:8: there is no function named `ready?` in scope"
               "main = ready?(1)");
          test_case "one of the library, without its module" `Quick
            (hints
               "`List` exposes `empty?`: write `List.empty?`, or list it in \
                the import, as in `import List exposing (empty?)`"
               "main = empty?([1])");
          test_case "one of the library, listed in an import" `Quick
            (accepts "Bool"
               "import List exposing (empty?)\nmain = not empty?([1])");
          test_case "exposed by a module and used in another" `Quick
            (files_have_signatures [ "main : List<Bool>" ]
               [
                 ( "Parity.nite",
                   "module Parity exposing (even?, odd?)\n\
                    fun even?(n) = n mod 2 == 0\n\
                    fun odd?(n) = not even?(n)" );
                 ( "main.nite",
                   "import Parity exposing (odd?)\n\
                    main = [Parity.even?(2), odd?(2)]" );
               ]);
          test_case "one that a module keeps to itself" `Quick
            (files_reject "main.nite:2:15: `Parity` does not expose `odd?`"
               [
                 ( "Parity.nite",
                   "module Parity exposing (even?)\n\
                    fun even?(n) = n mod 2 == 0\n\
                    fun odd?(n) = not even?(n)" );
                 ("main.nite", "import Parity\nmain = Parity.odd?(2)");
               ]);
          test_case "a foreign function" `Quick
            (files_have_signatures
               ~library:
                 (with_bool
                    "module Bool exposing (odd?)\n\
                     foreign fun odd?(n : Int) : Bool")
               [ "main : Bool" ]
               [ ("main.nite", "import Bool\nmain = Bool.odd?(1)") ]);
          test_case "a foreign function that does not return a Bool" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (odd?)\n\
                     foreign fun odd?(n : Int) : Int")
               "midnite/Bool.nite:2:29: `odd?` ends in `?`, so it returns a \
                Bool, but it is declared to return an Int"
               [ ("main.nite", "import Bool\nmain = 1") ]);
        ] );
      ( "functions as values",
        [
          test_case "passed, returned and written in place" `Quick
            (accepts "Int"
               (twice ^ adder ^ square
              ^ "main : Int =\n\
                \  twice(adder(3), 10) + twice(square, 2) + twice(fn (x) -> x \
                 * 2, 5)"));
          test_case "a returned function can be called at once" `Quick
            (accepts "Int" (adder ^ "main = adder(3)(10)"));
          test_case "bound to a top-level value" `Quick
            (accepts "Int"
               (adder ^ "add_three = adder(3)\nmain = add_three(10)"));
          test_case "bound in a let block" `Quick
            (accepts "Int"
               (adder ^ "main = let add_three = adder(3) in add_three(10)"));
          test_case "a local fun is a value too" `Quick
            (accepts "Int"
               (twice
              ^ "fun start(n : Int) : Int =\n\
                \  let fun step(x : Int) : Int = x + n in twice(step, n)\n\
                 main = start(1)"));
          test_case "chosen by an if" `Quick
            (accepts "Int"
               (adder ^ square
              ^ "main = (if 1 < 2 then square else adder(1))(5)"));
          test_case "a function that takes a function and returns one" `Quick
            (accepts "Int"
               "fun compose(f : (Int) -> Int, g : (Int) -> Int) : (Int) -> Int =\n\
               \  fn (x) -> f(g(x))\n\
                fun inc(n : Int) : Int = n + 1\n\
                main = compose(inc, inc)(1)");
          test_case "several parameters and none" `Quick
            (accepts "Bool"
               "fun both(f : (Int, Float) -> Bool, g : () -> Bool) : Bool =\n\
               \  f(1, 2.0) and g()\n\
                fun check(n : Int, x : Float) : Bool = Float.approximate(n) < x\n\
                fun yes() : Bool = True\n\
                main = both(check, yes)");
          test_case "a function that returns a function that returns one" `Quick
            (accepts "Int"
               "fun add(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (c) -> a + b + c\n\
                main = add(1)(2)(3)");
          test_case "a function of another type" `Quick
            (rejects
               "3:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> Bool`"
               (twice ^ "fun even(n : Int) : Bool = n mod 2 == 0\n"
              ^ "main = twice(even, 2)"));
          test_case "a function with other parameters" `Quick
            (rejects
               "3:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int, Int) -> Int`"
               (twice ^ "fun add(a : Int, b : Int) : Int = a + b\n"
              ^ "main = twice(add, 2)"));
          test_case "a value that is not a function" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a number"
               (twice ^ "main = twice(1, 2)"));
          test_case "a function where a number is needed" `Quick
            (rejects
               "2:12: `+` needs a number, but this is a function of type \
                `(Int) -> Int`"
               (square ^ "main = 1 + square"));
          test_case "returning something that is not the declared function"
            `Quick
            (rejects
               "1:37: `adder` is declared to return a function of type `(Int) \
                -> Int`, but its body is an Int"
               "fun adder(n : Int) : (Int) -> Int = n\nmain = 1");
          test_case "annotation that does not match" `Quick
            (rejects
               "2:23: `op` is annotated as a function of type `(Float) -> \
                Int`, but its definition is a function of type `(Int) -> Int`"
               (square
              ^ "op : (Float) -> Int = if True then square else square\n"
              ^ "main = 1"));
          test_case "branches of different function types" `Quick
            (rejects
               ~related:
                 ( "2:22",
                   "square",
                   "the `then` branch is a function of type `(Int) -> Int`" )
               "2:34: both branches of an `if` must have the same type, but \
                the `else` branch is a function of type `(Float) -> \
                Option<Int>`"
               (square ^ "main = (if True then square else Float.to_int)(1)"));
          test_case "unknown type inside a function type" `Quick
            (rejects "1:20: there is no type named `Foo`"
               "fun f(g : (Int) -> Foo) : Int = 1\nmain = 1");
          test_case "too many arguments for an unnamed function" `Quick
            (rejects
               "2:8: this function takes 1 argument, but this call passes 2"
               (adder ^ "main = adder(3)(1, 2)"));
          test_case "wrong argument for an unnamed function" `Quick
            (rejects
               "2:17: argument 1 of this function must be an Int, but this is \
                a Bool"
               (adder ^ "main = adder(3)(True)"));
          test_case "calling a parameter that is not a function" `Quick
            (rejects
               "1:24: `x` is an Int, not a function, so it cannot be called"
               "fun f(x : Int) : Int = x(1)\nmain = f(1)");
          test_case "calling a parenthesized value" `Quick
            (rejects
               "1:8: this is a number, not a function, so it cannot be called"
               "main = (1 + 2)(3)");
        ] );
      ( "anonymous functions",
        [
          test_case "parameter types from the function that is called" `Quick
            (accepts "Int" (twice ^ "main = twice(fn (x) -> x * 2, 5)"));
          test_case "parameter types from the declared return type" `Quick
            (accepts "Int" (adder ^ "main = adder(1)(2)"));
          test_case "parameter types from an annotation, through an if" `Quick
            (accepts "Int"
               (square
              ^ "op : (Int) -> Int = if True then fn (x) -> x + 1 else square\n\
                 main = op(1)"));
          test_case "parameter types through a let" `Quick
            (accepts "Int"
               "fun scaled(k : Int) : (Int) -> Int =\n\
               \  let double = k * 2 in fn (x) -> x * double\n\
                main = scaled(2)(3)");
          test_case "parameter types through an enclosing fn" `Quick
            (accepts "Int"
               "fun add(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (c) -> a + b + c\n\
                main = add(1)(2)(3)");
          test_case "annotated parameters need no context" `Quick
            (accepts "Int" "main = (fn (x : Int) -> x + 1)(5)");
          test_case "annotations are optional one by one" `Quick
            (accepts "Int"
               "fun fold(f : (Int, Int) -> Int) : Int = f(1, 2)\n\
                main = fold(fn (a : Int, b) -> a + b)");
          test_case "no parameters" `Quick
            (accepts "Int"
               "fun force(f : () -> Int) : Int = f()\nmain = force(fn () -> 42)");
          test_case "the body can use its surroundings" `Quick
            (accepts "Int"
               (twice
              ^ "base = 10\n\
                 fun start(n : Int) : Int =\n\
                \  let k = n + 1 in twice(fn (y) -> y + n + k + base, 0)\n\
                 main = start(1)"));
          test_case "the body can hold a let" `Quick
            (accepts "Int"
               (twice ^ "main = twice(fn (x) -> let y = x + 1 in y * 2, 5)"));
          test_case "parameter types from the body" `Quick
            (accepts "Int" "main = (fn (x) -> x + 1)(5)");
          test_case "parameter types from the argument" `Quick
            (accepts "Bool" "main = (fn (x) -> x)(True)");
          test_case "parameter types from the other branch of an if" `Quick
            (has_type "f" "(Int) -> Int"
               (square ^ "f = if True then square else fn (x) -> x\nmain = f(1)"));
          test_case "parameter types from a later use in the declaration" `Quick
            (accepts "Rational"
               "main =\n\
               \  let f = if True then fn (x) -> x else fn (y) -> y in f(1.5)");
          test_case "parameter types that nothing settles" `Quick
            (rejects "1:1: `f` needs a type for `a` in `(a) -> a`"
               "f = if True then fn (x) -> x else fn (x) -> x\nmain = f(1)");
          test_case "a parameter that is never used" `Quick
            (accepts "Int" "main = (fn (x) -> 1)(True) + (fn (y) -> 2)(2.5)");
          test_case "annotation that disagrees with the context" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Float) -> Float`"
               (twice ^ "main = twice(fn (x : Float) -> x, 5)"));
          test_case "body of the wrong type" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int) -> Bool`"
               (twice ^ "main = twice(fn (x) -> x == 1, 5)"));
          test_case "annotated parameters, but too many" `Quick
            (rejects
               "2:14: argument 1 of `twice` must be a function of type `(Int) \
                -> Int`, but this is a function of type `(Int, Int) -> Int`"
               (twice ^ "main = twice(fn (a : Int, b : Int) -> a + b, 5)"));
          test_case "unannotated parameters, but too many" `Quick
            (rejects
               "2:14: this function takes 2 parameters, but a function of type \
                `(Int) -> Int` is expected here"
               (twice ^ "main = twice(fn (a, b) -> a, 5)"));
          test_case "an fn where something else is expected" `Quick
            (rejects "2:27: this is a function, but an Int is expected here"
               (twice ^ "main = twice(fn (a) -> a, fn (b) -> b)"));
          test_case "a type error inside the body" `Quick
            (rejects "2:28: `+` needs a number, but this is a Bool"
               (twice ^ "main = twice(fn (x) -> x + True, 5)"));
        ] );
      ( "inference",
        [
          test_case "from multiplication" `Quick
            (has_signature "double" "fun double(x : a) : a where a : Numeric"
               "fun double(x) = x * 2\nmain = double(4)");
          test_case "from approximate division" `Quick
            (has_signature "half" "fun half(x : a) : Float where a : Numeric"
               "fun half(x) = x /. 2.0\nmain = half(1.0)");
          test_case "from a boolean operator" `Quick
            (has_type "neither" "(Bool, Bool) -> Bool"
               "fun neither(a, b) = not a and not b\nmain = neither(True, True)");
          test_case "from a prefix minus" `Quick
            (has_signature "negate" "fun negate(x : a) : a where a : Numeric"
               "fun negate(x) = -x\nmain = negate(1)");
          test_case "from a negated Float result" `Quick
            (has_type "negate" "(Float) -> Float"
               "fun negate(x) : Float = -x\nmain = negate(1.5)");
          test_case "from a call" `Quick
            (has_type "widen" "(Int) -> Option<Float>"
               "fun widen(n) = Int.to_float(n)\nmain = widen(1)");
          test_case "from the condition and the branches of an if" `Quick
            (has_type "pick" "(Bool, a, a) -> a"
               "fun pick(c, a, b) = if c then a else b\nmain = pick(True, 1, 2)");
          test_case "from being called" `Quick
            (has_type "apply" "((a) uses e -> b, a) uses e -> b"
               (apply ^ "main = apply(Float.to_int, 2.5)"));
          test_case "no parameters" `Quick
            (has_type "one" "() -> a" "fun one() = 1\nmain = one()");
          test_case "a function that returns an fn" `Quick
            (has_signature "adder"
               "fun adder(n : a) : (a) -> a where a : Numeric"
               "fun adder(n) = fn (x) -> x + n\nmain = adder(1)(2)");
          test_case "only some parameters annotated" `Quick
            (has_type "scale" "(Float, Float) -> Float"
               "fun scale(a : Float, b) = a * b\nmain = scale(1.0, 2.0)");
          test_case "only the return type annotated" `Quick
            (has_type "same" "(Int) -> Int"
               "fun same(x) : Int = x\nmain = same(1)");
          test_case "only the parameters annotated" `Quick
            (has_type "is_big" "(Int) -> Bool"
               "fun is_big(n : Int) = n > 100\nmain = is_big(1)");
          test_case "recursion" `Quick
            (has_signature "factorial"
               "fun factorial(n : a) : a where a : Numeric, a : Comparable"
               "fun factorial(n) = if n <= 1 then 1 else n * factorial(n - 1)\n\
                main = factorial(5)");
          test_case "mutual recursion in any order" `Quick
            (has_signature "is_odd"
               "fun is_odd(n : a) : Bool where a : Numeric, a : Eq"
               "main = is_even(10)\n\
                fun is_even(n) = if n == 0 then True else is_odd(n - 1)\n\
                fun is_odd(n) = if n == 0 then False else is_even(n - 1)");
          test_case "a local function and a local value" `Quick
            (has_signature "sum_of_squares"
               "fun sum_of_squares(a : a, b : a) : a where a : Numeric"
               "fun sum_of_squares(a, b) =\n\
               \  let\n\
               \    fun square(n) = n * n\n\
               \    total = square(a) + square(b)\n\
               \  in\n\
               \  total\n\
                main = sum_of_squares(3, 4)");
          test_case "the example program" `Quick (accepts "Int" example);
          test_case "an annotation still has to match" `Quick
            (rejects
               "1:19: `f` is declared to return a Bool, but its body is a \
                number"
               "fun f(x) : Bool = x + 1\nmain = 1");
          test_case "an inferred type is checked where the function is used"
            `Quick
            (rejects
               "2:15: argument 1 of `double` must be a number, but this is a \
                Bool"
               "fun double(x) = x * 2\nmain = double(True)");
          test_case "an inferred type keeps the conversion hint" `Quick
            (hints float_to_int_hint
               "fun halve(x) = x div 2\nf : Float = 1.5\nmain = halve(f)");
          test_case "an inferred return type is checked where it is used" `Quick
            (rejects
               "2:17: `and` needs a Bool on each side, but this is a number"
               "fun double(x) = x * 2\nmain = True and double(1)");
          test_case "wrong number of arguments for an inferred function" `Quick
            (rejects "2:8: `double` takes 1 argument, but this call passes 2"
               "fun double(x) = x * 2\nmain = double(1, 2)");
        ] );
      ( "generic functions",
        [
          test_case "identity" `Quick
            (has_type "identity" "(a) -> a" (identity ^ "main = identity(1)"));
          test_case "compose" `Quick
            (has_type "compose"
               "((a) uses e -> b, (c) uses e -> a) -> (c) uses e -> b" example);
          test_case "twice" `Quick
            (has_type "twice" "((a) uses e -> a, a) uses e -> a" example);
          test_case "a parameter that is not used" `Quick
            (has_type "first" "(a, b) -> a"
               "fun first(x, y) = x\nmain = first(1, True)");
          test_case "used at several types" `Quick
            (accepts "Int"
               (identity ^ "main = if identity(True) then identity(1) else 0"));
          test_case "used at a function type" `Quick
            (accepts "Int" (identity ^ square ^ "main = identity(square)(3)"));
          test_case "passed to a generic function" `Quick
            (accepts "Option<Float>"
               (identity ^ compose
              ^ "main = compose(identity, Int.to_float)(identity(2))"));
          test_case "a function of the library passed to a generic function"
            `Quick
            (accepts "Option<Float>" (apply ^ "main = apply(Int.to_float, 2)"));
          test_case "an fn passed to a generic function" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x == 1, 2)"));
          test_case "a local fun is generic" `Quick
            (accepts "Int"
               "main = let fun id(x) = x in if id(True) then id(1) else 0");
          test_case "a local fun is not generic in what surrounds it" `Quick
            (has_type "outer" "(a) -> a"
               "fun outer(x) = let fun or_x(y) = if True then x else y in \
                or_x(x)\n\
                main = outer(1)");
          test_case "a local fun shares the type of what surrounds it" `Quick
            (rejects
               "3:27: argument 1 of `or_x` must be a Bool, but this is a number"
               "fun outer(x) =\n\
               \  let fun or_x(y) = if True then x else y in\n\
               \  if or_x(True) then or_x(1) else 0\n\
                main = 1");
          test_case "functions that call each other are generic afterwards"
            `Quick
            (has_signature "pong"
               "fun pong(x : a, n : b) : a where b : Numeric, b : Eq"
               "fun ping(x, n) = if n == 0 then x else pong(x, n - 1)\n\
                fun pong(x, n) = ping(x, n)\n\
                main = if ping(True, 1) then pong(1, 1) else 0");
          test_case "a function has one type inside its own definition" `Quick
            (rejects
               "2:52: argument 1 of `count` must be a Bool, but this is a \
                number"
               "fun count(x, n) =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = 1");
          test_case "a function with one type in its definition gets a hint"
            `Quick
            (hints
               "inside its own definition `count` has one type, and an earlier \
                use made this parameter a Bool; to use it at more than one \
                type there, annotate every parameter and the result"
               "fun count(x, n) =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = 1");
          test_case "functions that depend on each other get that hint too"
            `Quick
            (hints
               "`a` and `b` depend on each other, so `a` has one type inside \
                `b`, and an earlier use made this parameter a Bool; to use it \
                at more than one type there, annotate every parameter and the \
                result of `a`"
               "fun a(x) = b(x)\n\
                fun b(y) = if y then a(1) else a(True)\n\
                main = 1");
          test_case "an annotated parameter gets no such hint" `Quick
            (has_no_hint "fun f(x : Int, y) = f(True, y)\nmain = 1");
          test_case "a finished function gets no such hint" `Quick
            (has_no_hint "fun f(x, y) = x + 1\nmain = f(True, 2)");
          test_case "unless its signature is complete" `Quick
            (accepts "Int"
               "fun count(x : a, n : Int) : Int =\n\
               \  if n == 0 then 0 else count(True, n - 1) + count(1, n - 1)\n\
                main = count(1.5, 3)");
          test_case "a parameter has one type inside the function" `Quick
            (rejects
               "1:33: argument 1 of `f` must be a Bool, but this is a number"
               "fun both(f) = if f(True) then f(1) else 0\nmain = 1");
          test_case "the types of two uses do not mix" `Quick
            (rejects "2:8: `+` needs a number, but this is a Bool"
               (identity ^ "main = identity(True) + identity(1)"));
          test_case "a generic function still checks its arguments together"
            `Quick
            (rejects
               "2:31: argument 2 of `apply` must be a number, but this is a \
                Bool"
               (apply ^ "main = apply(fn (x) -> x + 1, True)"));
          test_case "an fn with too many parameters for a generic function"
            `Quick
            (rejects
               "2:14: this function takes 2 parameters, but a function of type \
                `(a) -> b` is expected here"
               (apply ^ "main = apply(fn (a, b) -> a, 5)"));
        ] );
      ( "type variables",
        [
          test_case "in a signature" `Quick
            (has_type "apply" "((a) -> b, a) -> b" example);
          test_case "keep the names they were given" `Quick
            (has_type "first" "(left, right) -> left"
               "fun first(x : left, y : right) : left = x\nmain = first(1, 2)");
          test_case "inferred ones get the letters that are free" `Quick
            (has_type "second" "(a, b, c) -> c"
               "fun second(x : a, y : b, z) = z\nmain = second(1, 2, 3)");
          test_case "can share a name with a value" `Quick
            (accepts "Int" "fun f(a : a) : a = a\nmain = f(7)");
          test_case "next to parameters without annotations" `Quick
            (has_type "either" "(a, a) -> a"
               "fun either(x : a, y) = if True then x else y\n\
                main = either(1, 2)");
          test_case "only in the return type" `Quick
            (has_type "never" "(Int) -> a"
               "fun never(n : Int) : a = never(n)\nmain = 1");
          test_case "are a promise" `Quick
            (rejects "1:20: `+` needs `a : Numeric`"
               "fun f(x : a) : a = x + 1\nmain = f(1)");
          test_case "that the hint explains" `Quick
            (hints "add `where a : Numeric` to the signature of `f`"
               "fun f(x : a) : a = x + 1\nmain = f(1)");
          test_case "are a promise about the result too" `Quick
            (rejects
               "1:20: `f` is declared to return a value of type `a`, but its \
                body is a number"
               "fun f(x : a) : a = 1\nmain = f(1)");
          test_case "cannot be mixed with a type in an if" `Quick
            (rejects
               ~related:("1:42", "x", "the `then` branch is a value of type `a`")
               "1:49: both branches of an `if` must have the same type, but \
                the `else` branch is an Int"
               "fun f(x : a, y : Int) : a = if True then x else y\nmain = 1");
          test_case "two of them are two types" `Quick
            (rejects
               "1:27: `f` is declared to return a value of type `a`, but its \
                body is a value of type `b`"
               "fun f(x : a, y : b) : a = y\nmain = 1");
          test_case "two of them get their own hint" `Quick
            (hints
               "`a` and `b` are type variables, and each can stand for a \
                different type"
               "fun f(x : a, y : b) : a = y\nmain = 1");
          test_case "inside a function type" `Quick
            (rejects
               "1:31: argument 1 of `g` must be a value of type `a`, but this \
                is a number"
               "fun f(g : (a) -> a) : Int = g(1)\nmain = 1");
          test_case "a value of one cannot be called" `Quick
            (rejects
               "1:22: `x` is a value of type `a`, not a function, so it cannot \
                be called"
               "fun f(x : a) : Int = x(1)\nmain = 1");
          test_case "a value of one cannot be called, with a hint" `Quick
            (hints
               "`a` is a type variable of `f`, so it can stand for any type, \
                and nothing can be assumed about it"
               "fun f(x : a) : Int = x(1)\nmain = 1");
          test_case "stay in scope through the body" `Quick
            (accepts "Int"
               "fun pair(x : a) : a =\n\
               \  let\n\
               \    y : a = x\n\
               \    fun keep(z : a) : a = z\n\
               \  in\n\
               \  (fn (w : a) -> w)(keep(y))\n\
                main = pair(3)");
          test_case "mean the same type through the body" `Quick
            (rejects
               "2:42: argument 1 of `g` must be a value of type `a`, but this \
                is a Bool"
               "fun f(x : a) : Int =\n\
               \  let fun g(y : a) : Int = 1 in g(x) + g(True)\n\
                main = 1");
          test_case "a local fun can introduce its own" `Quick
            (accepts "Int"
               "fun first(x : a, y) =\n\
               \  let fun other(z : b) : b = z in\n\
               \  if other(True) then x else other(x)\n\
                main = first(1, 2.0)");
          test_case "cannot take the type of something outside the function"
            `Quick
            (rejects
               "1:43: `inner` is declared to return a value of type `a`, but \
                its body is a value of type `b`"
               "fun outer(y) = let fun inner(x : a) : a = y in inner(1)\n\
                main = outer(1)");
          test_case "cannot take the type of something outside, with a hint"
            `Quick
            (hints
               "`a` is a type variable of `inner`, so it can stand for any \
                type, but what it meets here has one type, decided outside \
                that function"
               "fun outer(y) = let fun inner(x : a) : a = y in inner(1)\n\
                main = outer(1)");
          test_case "belong to one fun among functions that call each other"
            `Quick
            (rejects
               "1:43: argument 1 of `g` must be a value of type `a`, but this \
                is a value of type `a2`"
               "fun f(x : a, n) = if n == 0 then x else g(x, n - 1)\n\
                fun g(y : a, n) = f(y, n)\n\
                main = g(1, 2)");
          test_case "of the same name in two funs get their own hint" `Quick
            (hints
               "each `fun` has its own `a`, and the two can stand for \
                different types; functions that call each other can only use \
                one another at any type when the signature of the one used is \
                complete"
               "fun f(x : a, n) = if n == 0 then x else g(x, n - 1)\n\
                fun g(y : a, n) = f(y, n)\n\
                main = g(1, 2)");
          test_case "are not introduced by a value" `Quick
            (rejects "2:9: there is no type variable named `a` in scope"
               (identity ^ "keep : (a) -> a = identity\nmain = 1"));
          test_case "are not introduced by a value, with a hint" `Quick
            (hints
               "a value has one type, so its annotation cannot introduce a \
                type variable; only the signature of a `fun` can"
               (identity ^ "keep : (a) -> a = identity\nmain = 1"));
          test_case "are not introduced by a local value" `Quick
            (rejects "1:28: there is no type variable named `b` in scope"
               "fun f(x : a) : a = let y : b = x in y\nmain = 1");
          test_case "are not introduced by an fn" `Quick
            (rejects "1:17: there is no type variable named `a` in scope"
               "main = (fn (x : a) -> x)(1)");
          test_case "are not introduced by an fn, with a hint" `Quick
            (hints
               "only the signature of a `fun` introduces a type variable; \
                write a type such as `Int`, or leave the annotation out"
               "main = (fn (x : a) -> x)(1)");
          test_case "cannot be spelled like a type" `Quick
            (rejects "1:11: expected a type, but found the name `int`"
               "fun f(x : int) : Int = x\nmain = 1");
          test_case "spelled like a type are pointed to it" `Quick
            (hints "type names start with an uppercase letter, like `Int`"
               "fun f(x : int) : Int = x\nmain = 1");
          test_case "spelled like another type are pointed to that one" `Quick
            (hints "type names start with an uppercase letter, like `Float`"
               "fun f(x : (float) -> bool) = x\nmain = 1");
          test_case "spelled like a type on a value" `Quick
            (rejects "1:8: expected a type, but found the name `bool`"
               "main : bool = True");
        ] );
      ( "comparisons",
        [
          test_case "of something a literal constrains" `Quick
            (has_type "is_zero" "(a) -> Bool"
               "fun is_zero(n) = n == 0\nmain = is_zero(1)");
          test_case "of something an annotation settles" `Quick
            (has_type "max" "(Int, Int) -> Int"
               "fun max(a : Int, b) = if a > b then a else b\nmain = max(1, 2)");
          test_case "of floats that an annotation settles" `Quick
            (has_type "max" "(Float, Float) -> Float"
               "fun max(a, b : Float) = if a > b then a else b\n\
                main = max(1.0, 2.0)");
          test_case "of something an operator constrains" `Quick
            (has_signature "f"
               "fun f(x : a, y : a) : Bool where a : Numeric, a : Comparable"
               "fun f(x, y) = -x < -y\nmain = f(1, 2)");
          test_case "of something the other side constrains" `Quick
            (has_signature "f"
               "fun f(x : a, y : a) : Bool where a : Fractional, a : Comparable"
               "fun f(x, y) = x <= y + 1.0\nmain = f(1.0, 2.0)");
          test_case "of something settled later in the declaration" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x < x, 2)"));
          test_case "of something the surrounding function constrains" `Quick
            (has_type "outer" "(a) -> Bool"
               "fun outer(n) = let fun below(b) = n < b in below(1)\n\
                main = outer(0)");
          test_case "equality of bools settled later" `Quick
            (accepts "Bool" (apply ^ "main = apply(fn (x) -> x /= x, True)"));
          test_case "ordering that the function is not generic in" `Quick
            (rejects
               "1:45: `<` needs `Comparable`, but the type of `a` is unknown"
               "fun f() = let h = if True then fn (a, b) -> a < b else fn (c, \
                d) -> c > d in 1\n\
                main = 1");
          test_case
            "ordering that the function is not generic in says what to write"
            `Quick
            (hints "give one side a type in `f`, for example `a : Int`"
               "fun f() = let h = if True then fn (a, b) -> a < b else fn (c, \
                d) -> c > d in 1\n\
                main = 1");
          test_case "equality that the function is not generic in" `Quick
            (rejects "1:42: `==` needs `Eq`, but the type of `a` is unknown"
               "fun g() = let h = if True then fn (a) -> a == a else fn (b) -> \
                True in 1\n\
                main = 1");
          test_case
            "equality that the function is not generic in says what to write"
            `Quick
            (hints "give one side a type in `g`, for example `a : Int`"
               "fun g() = let h = if True then fn (a) -> a == a else fn (b) -> \
                True in 1\n\
                main = 1");
          test_case "the name can be on the right" `Quick
            (hints "give one side a type in `f`, for example `b : Int`"
               "fun f() = let h = if True then fn (b) -> (if True then b else \
                b) <= b else fn (c) -> True in 1\n\
                main = 1");
          test_case "with no name to annotate" `Quick
            (hints "give one side a type in `f`, for example `x : Int = …`"
               "fun f() = let h = if True then fn (g) -> g(1) < g(2) else fn \
                (k) -> True in 1\n\
                main = 1");
          test_case "in a value" `Quick
            (rejects
               "2:37: `<` needs `Comparable`, but the type of `a` is unknown"
               "main =\n\
               \  let f = if True then fn (a, b) -> a < b else fn (c, d) -> c \
                > d in 1");
          test_case "in a value, the hint leaves the callers out" `Quick
            (hints "give one side a type, for example `a : Int`"
               "main =\n\
               \  let f = if True then fn (a, b) -> a < b else fn (c, d) -> c \
                > d in 1");
          test_case "ordering of a type variable" `Quick
            (rejects "1:32: `t` can be any type, but `>` needs `Comparable`"
               "fun max(a : t, b : t) : t = if a > b then a else b\nmain = 1");
          test_case "ordering of a type variable says what to write" `Quick
            (hints "add `where t : Comparable` to the signature of `max`"
               "fun max(a : t, b : t) : t = if a > b then a else b\nmain = 1");
          test_case "equality of a type variable" `Quick
            (rejects "1:33: `t` can be any type, but `==` needs `Eq`"
               "fun same(a : t, b : t) : Bool = a == b\nmain = 1");
          test_case "equality of a type variable says what to write" `Quick
            (hints "add `where t : Eq` to the signature of `same`"
               "fun same(a : t, b : t) : Bool = a == b\nmain = 1");
          test_case "a type variable on the right" `Quick
            (rejects "1:30: `t` can be any type, but `<` needs `Comparable`"
               "fun f(a : t, b) : Bool = b < a\nmain = 1");
          test_case "ordering settled later as something that has no order"
            `Quick
            (rejects
               "2:24: `<` needs a type that implements `Comparable`, but this \
                is a Bool"
               (apply ^ "main = apply(fn (x) -> x < x, True)"));
          test_case "ordering against something that has no order" `Quick
            (rejects
               "1:16: `<` needs a type that implements `Comparable`, but this \
                is a Bool"
               "fun f(x) = x < True\nmain = 1");
          test_case "equality settled later as a function" `Quick
            (rejects
               "1:15: this has type `(Int) -> Int`, and `==` can't compare \
                functions"
               "fun f(g) = if g == g then g(1) else 0\nmain = 1");
          test_case "equality of a generic function's result" `Quick
            (rejects
               "3:8: this has type `(Int) -> Int`, and `==` can't compare \
                functions"
               (identity ^ square
              ^ "main = identity(square) == identity(square)"));
          test_case "the two sides still have to agree" `Quick
            (rejects
               "1:23: `==` compares two values of the same type, but the left \
                side is a Bool and the right side is a number"
               "fun f(x) = (not x) == 1\nmain = 1");
        ] );
      ( "values are not generic",
        [
          test_case "a value that holds a function" `Quick
            (has_type "inc_twice" "(Int) -> Int"
               (compose ^ "fun inc(n) = n + 1\n"
              ^ "inc_twice = compose(inc, inc)\nmain = inc_twice(1)"));
          test_case "a value that a generic function leaves open" `Quick
            (rejects "3:1: `id_twice` needs a type for `a` in `(a) -> a`"
               (identity ^ compose
              ^ "id_twice = compose(identity, identity)\nmain = id_twice(1)"));
          test_case "is told to annotate or to use fun" `Quick
            (hints
               "try `id_twice : (Int) -> Int = …`, or use `fun` to allow \
                different types at each call"
               (identity ^ compose
              ^ "id_twice = compose(identity, identity)\nmain = id_twice(1)"));
          test_case "how the value is used does not count" `Quick
            (rejects "2:1: `keep` needs a type for `a` in `(a) -> a`"
               (identity ^ "keep = identity\nmain = keep(1)"));
          test_case "several things left open" `Quick
            (rejects
               "2:1: `k` needs types for `a`, `b` and `c` in `(a, b, c) -> b`"
               "fun pick(x, y, z) = y\nk = pick\nmain = 1");
          test_case "two things left open" `Quick
            (rejects "2:1: `k` needs types for `a` and `b` in `(a, b) -> a`"
               "fun first(x, y) = x\nk = first\nmain = 1");
          test_case "a value that is not a function" `Quick
            (rejects "2:1: Midnite can't tell what type `x` should have"
               (loop ^ "x = loop()\nmain = 1"));
          test_case "a value that is not a function is told to annotate" `Quick
            (hints "try `x : Int = …`" (loop ^ "x = loop()\nmain = 1"));
          test_case "an annotation settles it" `Quick
            (has_type "keep" "(Int) -> Int"
               (identity ^ "keep : (Int) -> Int = identity\nmain = keep(1)"));
          test_case "a local value is settled by its use" `Quick
            (accepts "Int" (identity ^ "main = let id = identity in id(1)"));
          test_case "a local value that is never settled" `Quick
            (accepts "Int" (identity ^ "main = let id = identity in 1"));
          test_case "a local value has one type" `Quick
            (rejects
               "2:49: argument 1 of `id` must be a Bool, but this is a number"
               (identity
              ^ "main = let id = identity in if id(True) then id(1) else 0"));
          test_case "a local value with one type is pointed to fun" `Quick
            (hints
               "`id` is a value, so it has one type, and an earlier use made \
                it a function of type `(Bool) -> Bool`; only a `fun` can work \
                for more than one type"
               (identity
              ^ "main = let id = identity in if id(True) then id(1) else 0"));
        ] );
      ( "types that contain themselves",
        [
          test_case "a function passed to itself" `Quick
            (rejects
               "1:14: this would need a type that contains itself: `a` would \
                have to be `(a) -> b`"
               "fun f(x) = x(x)\nmain = 1");
          test_case "a function that returns itself" `Quick
            (rejects
               "1:12: this would need a type that contains itself: `a` would \
                have to be `(b) -> a`"
               "fun f(x) = f\nmain = 1");
          test_case "a recursive call without its arguments" `Quick
            (rejects
               "1:40: this would need a type that contains itself: `a` would \
                have to be `(b) -> a`"
               "fun loop(n) = if n == 0 then loop else loop(n - 1)\nmain = 1");
          test_case "gets a hint" `Quick
            (hints
               "no type contains itself; this usually comes from a function \
                that is passed to itself or returned from itself, so look for \
                a call that is missing its arguments"
               "fun f(x) = x(x)\nmain = 1");
        ] );
      ( "types settled by an earlier use",
        [
          test_case "a parameter used as two types" `Quick
            (rejects "1:22: `+` needs a number, but this is a Bool"
               "fun f(x) = if x then x + 1 else 0\nmain = 1");
          test_case "a parameter used as two types gets a hint" `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a Bool"
               "fun f(x) = if x then x + 1 else 0\nmain = 1");
          test_case "the left operand is settled before the right one" `Quick
            (rejects
               "1:16: `x` is a number, not a function, so it cannot be called"
               "fun f(x) = x + x(1)\nmain = 1");
          test_case "a parameter called in two ways" `Quick
            (hints
               "`f` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a function of type `(Bool) -> Bool`"
               "fun both(f) = if f(True) then f(1) else 0\nmain = 1");
          test_case "a parameter called with two numbers of arguments" `Quick
            (rejects "1:19: `g` takes 1 argument, but this call passes 2"
               "fun f(g) = g(1) + g(1, 2)\nmain = 1");
          test_case
            "a parameter called with two numbers of arguments gets a hint"
            `Quick
            (hints
               "`g` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a function of type `(Int) -> Int`"
               "fun f(g) = g(1) + g(1, 2)\nmain = 1");
          test_case "an fn parameter used as two types" `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a Bool"
               (apply ^ "main = apply(fn (x) -> if x then x + 1 else 2, 5)"));
          test_case "an fn parameter whose type the context states gets none"
            `Quick
            (has_no_hint
               (twice ^ "main = twice(fn (x) -> if x then 1 else 2, 5)"));
          test_case "an annotated parameter gets none" `Quick
            (has_no_hint
               "fun f(x : Bool) = if x then x and 1 else False\nmain = 1");
          test_case "a more specific hint wins" `Quick
            (hints "`+` works on numbers; use `<>` to join Strings"
               "fun f(x) = let y = String.length(x) in x + y\nmain = 1");
          test_case "a return type settled by a recursive call" `Quick
            (rejects
               "1:12: `f` is used as if it returned a number, but its body is \
                a Bool"
               "fun f(n) = let k = f(n) + 1 in True\nmain = 1");
          test_case "a return type settled by a recursive call gets a hint"
            `Quick
            (hints
               "`f` has no return type, so until its body is checked the type \
                comes from how it is used; write `fun f(…) : Bool = …`, and \
                the use that disagrees is reported instead"
               "fun f(n) = let k = f(n) + 1 in True\nmain = 1");
          test_case "with the return type written, the use is reported" `Quick
            (rejects "1:27: `+` needs a number, but this is a Bool"
               "fun f(n) : Bool = let k = f(n) + 1 in True\nmain = 1");
        ] );
      ( "order of checking",
        [
          test_case "a function can be used above its definition" `Quick
            (accepts "Int" "main = double(2)\nfun double(x) = x * 2");
          test_case "a function's own mistake comes before its misuse" `Quick
            (rejects "2:16: `+` needs a number, but this is a Bool"
               "main = f(True)\nfun f(x) = x + False");
          test_case "a misuse is reported where the function is used" `Quick
            (rejects
               "1:10: argument 1 of `f` must be a number, but this is a Bool"
               "main = f(True)\nfun f(x) = x + 1");
          test_case "a function that uses a value defined below it" `Quick
            (has_type "next" "() -> Float"
               "fun next() = base + 1.0\nmain = next()\nbase : Float = 2.0");
          test_case "a chain of functions in reverse order" `Quick
            (has_signature "a"
               "fun a(x : a) : Bool where a : Numeric, a : Comparable"
               "main = a(1)\nfun a(x) = b(x)\nfun b(x) = c(x)\nfun c(x) = x > 0");
          test_case "a generic function below its uses" `Quick
            (accepts "Int" "main = if id(True) then id(1) else 0\nfun id(x) = x");
          test_case "an annotated function in a cycle with an inferred one"
            `Quick
            (has_type "down" "(Int) -> Int"
               "fun step(x : Int) : Int = down(x)\n\
                fun down(x) = if x == 0 then 0 else step(x - 1)\n\
                main = down(3)");
          test_case "values keep their order" `Quick
            (orders
               [ "base"; "total"; "main" ]
               "total = force(get)\n\
                fun force(f) = f()\n\
                fun get() = base\n\
                main = total\n\
                base = 7");
          test_case "a value defined with itself through an inferred function"
            `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = f()\nfun f() = a\nmain = a");
        ] );
      ( "operations and invocation promises",
        [
          test_case "library declarations agree with inference" `Quick
            library_inference;
          test_case
            "map keeps failures as answers and passes on what read needs" `Quick
            (has_signature "load_all"
               "fun load_all(paths : List<String>) uses Read : \
                List<Result<String, Error>>"
               "effect Read = fun read(path : String) : Result<String, Error> \
                end\n\
                type Error = Missing\n\
                fun load_all(paths) = List.map(paths, read)\n\
                main = 0");
          test_case "a static callback allowance even on an empty list" `Quick
            (rejects
               "2:31: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock ^ "main = List.map([], fn (n) -> now() + n)"));
          test_case "list, option and result pass on independent requirements"
            `Quick
            (has_signature "go"
               "fun go() uses Dice, Time : Result<a, Int> where a : Numeric"
               (clock_and_dice
              ^ "fun go() = let v = [1] |> List.first() |> Option.map(fn (n) \
                 -> n + now()) in Err(Option.with_default(v, ~fallback = 0)) \
                 |> Result.map_error(fn (n) -> n + roll()) |> \
                 Result.and_then(fn (n) -> Ok(n + 1))\n\
                 main = 0"));
          test_case "a step of a fold passes on what its own callback needs"
            `Quick
            (has_signature "total"
               "fun total(lines : List<String>) uses Lookup : Int"
               {|effect Lookup = fun score(key : Int) : Option<Int> end
fun total(lines) =
  let
    fun step(sum, line) =
      let entry = String.to_int(line) |> Option.and_then(score) in
      sum + Option.with_default(entry, ~fallback = 0)
  in
  lines |> List.fold(step, ~initial = 0)
main = 0|});
          test_case "mapping a function that returns an operation stays pure"
            `Quick
            (accepts "List<() uses Time -> Int>"
               (clock ^ "main = List.map([1], fn (_) -> now)"));
          test_case "client groups, now and later, all 64 pairs" `Quick
            requirement_profiles;
          test_case "copying check and docs preserves the clients" `Quick
            requirement_round_trip;
          test_case "a group, named arguments, a pipe and a stored operation"
            `Quick
            (signatures
               [
                 "fun send() uses Time, Trace : Unit";
                 "effect Trace =\n\
                 \  fun note(n : Int, ~when : Int) : Unit\n\
                 \  fun enabled?() : Bool\n\
                  end";
                 "effect Time =\n  fun now() : Int\nend";
                 "saved : (Int, Int) uses Trace -> Unit";
                 "main : Int";
               ]
               ("fun send() = 1 |> note(~when = now())\n"
              ^ "effect Trace = fun note(n : Int, ~when : Int) : Unit fun \
                 enabled?() : Bool end\n" ^ clock ^ "saved = note\nmain = 0"));
          test_case "the operation is a function value, not an invocation"
            `Quick
            (has_type "now" "() uses Time -> Int" (clock ^ "main = Some(now)"));
          test_case "an operation that gives another function" `Quick
            (has_signature "get" "fun get() uses Source : () uses Time -> Int"
               (clock
              ^ "effect Source = fun next() : () uses Time -> Int end\n\
                 fun get() = next()\n\
                 main = 0"));
          test_case "the callee and its result are both invoked" `Quick
            (has_signature "get" "fun get() uses Source, Time : Int"
               (clock
              ^ "effect Source = fun next() : () uses Time -> Int end\n\
                 fun get() = next()()\n\
                 main = 0"));
          test_case "a predicate with inferred requirements" `Quick
            (has_signature "late?" "fun late?(n : Int) uses Time : Bool"
               (clock ^ "fun late?(n : Int) = now() > n\nmain = 0"));
          test_case "a promise can exceed the body, even absent a result" `Quick
            (has_signature "use" "fun use() uses Time : a where a : Numeric"
               (clock
              ^ "fun allowed() uses Time = 0\nfun use() = allowed()\nmain = 0"));
          test_case "a pure callback is within a clock allowance" `Quick
            (has_signature "use" "fun use() uses Time : Int"
               (clock
              ^ "fun run(f : () uses Time -> Int) uses Time : Int = f()\n\
                 fun use() = run(fn () -> 1)\n\
                 main = 0"));
          test_case "each use of an explicit bound is fresh" `Quick
            (has_signature "stage" "fun stage() uses Time : () uses Dice -> Int"
               (clock_and_dice
              ^ "fun run(f : () uses e -> a) uses e : a = f()\n\
                 fun stage() = let n = run(now) in fn () -> n + run(roll)\n\
                 main = 0"));
          test_case "an enclosing effect variable stays in scope" `Quick
            (has_signature "go" "fun go() uses Time : Int"
               (clock
              ^ "fun run(f : () uses e -> Int) uses e : Int = let g : () uses \
                 e -> Int = f fun inner() uses e : Int = g() in inner()\n\
                 fun go() = run(now)\n\
                 main = 0"));
          test_case "a local parameter does not escape on a capture" `Quick
            (has_signature "wrap" "fun wrap(x : () -> Int) : Int"
               "fun wrap(x) = let fun go(run : () uses e -> Int) uses e : Int \
                = run() + x() in x()\n\
                main = 0");
          test_case "the finite cap is not a mandatory effect" `Quick
            (accepts "Int"
               (clock
              ^ "fun allow(f : () uses Time -> Int) = Unit\n\
                 fun run(f) = let Unit = allow(f) in f()\n\
                 main = run(fn () -> 1)"));
          test_case "a finite cap does not erase a real requirement" `Quick
            (has_signature "go" "fun go() uses Time : Int"
               (clock
              ^ "fun allow(f : () uses Time -> Int) = Unit\n\
                 fun run(f) = let Unit = allow(f) in f()\n\
                 fun go() = run(now)\n\
                 main = 0"));
          test_case "a fixed group alongside an open allowance" `Quick
            (has_signature "go" "fun go() uses Dice : Int"
               (clock_and_dice
              ^ "fun allow(f : () uses Time, e -> Int) uses e : Int = 0\n\
                 fun go() = allow(now) + allow(roll)\n\
                 main = 0"));
          test_case "a group stops on one path, but reaches a returned function"
            `Quick
            (has_signature "go"
               "fun go() uses Dice : Pair<Int, () uses Dice, Time -> Int>"
               (clock_and_dice
              ^ {|fun ignore(step : () uses Time, e -> Int) uses e : Int = 0
fun split(step) = Pair(ignore(step), step)
fun go() = split(fn () -> now() + roll())
main = 0|}
               ));
          test_case "an invariant argument can require a particular allowance"
            `Quick
            (has_signature "test"
               "fun test(c : Consumer<() uses Time, e -> Int>) : Int"
               (clock
              ^ {|type Consumer<a> = Consumer((a) -> Int)
fun test(c) = let Consumer(k) = c in k(now)
main = 0|}
               ));
          test_case "a stored result can widen even if a sibling is consumed"
            `Quick
            (accepts "Int"
               (clock
              ^ {|type Reader<a,b> = Reader((a) -> b)
x : Reader<Int, () -> Int> = Reader(fn (n) -> fn () -> n)
y : Reader<Int, () uses Time -> Int> = x
main = 1|}
               ));
          test_case "a stored result accepts an output union" `Quick
            (accepts "Int"
               {|type Thunk<a> = Thunk(() -> a)
fun pack(x : () uses e -> Int, y : () uses h -> Int) : Thunk<() uses e, h -> Int> =
  Thunk(fn () -> if True then x else y)
main = 1|});
          test_case "two arrow reversals preserve the original direction" `Quick
            (accepts "Int"
               (clock
              ^ {|type Relay<a> = Relay(((a) -> Int) -> Int)
x : Relay<() -> Int> = Relay(fn (_) -> 1)
y : Relay<() uses Time -> Int> = x
main = 1|}
               ));
          test_case "propagate invariance through a mutually recursive swap"
            `Quick
            (files_have_reference
               (Some
                  [
                    "type Turn<a, b, c>\n# invariant: a, b";
                    "type Back<x, y, z>\n# invariant: x, y";
                  ])
               [
                 ( "Turns.nite",
                   {|module Turns exposing (Turn, Back)
type Turn<a,b,c> = Stop((b) -> c) | More(Back<b,a,c>)
type Back<x,y,z> = Back(List<Turn<x,y,z>>)|}
                 );
               ]);
          test_case "a comparison doesn't pass one operand to the other" `Quick
            (has_signature "alike?"
               "fun alike?(x : Marked<() uses e -> Int, Int>, y : Marked<() \
                uses h -> Int, Int>) : Bool"
               (marked
              ^ {|fun alike?(x : Marked<() uses e -> Int, Int>, y : Marked<() uses h -> Int, Int>) = x == y
main = 0|}
               ));
          test_case "ordering two jobs doesn't invoke either callback" `Quick
            (has_signature "select"
               "fun select(x : Job<() uses e -> Int>, y : Job<() uses h -> \
                Int>) uses e : Int"
               {|import Order
type Job<a> = Job(id : Int, run : a)
implement Eq for Job<a> = same_id?
fun same_id?(x, y) = x.id == y.id
implement Comparable for Job<a> = by_id
fun by_id(x, y) = Order.compare(x.id, y.id)
fun select(x : Job<() uses e -> Int>, y : Job<() uses h -> Int>) =
  if x < y then x.run() else 0
main = 0|});
          test_case
            "explicit equality doesn't make an invariant argument covariant"
            `Quick
            (rejects "7:8: this needs `Time`"
               (clock
              ^ {|type Consumer<a> = Consumer((a) -> Int)
implement Eq for Consumer<a> = same?
fun same?(_, _) = True
pure : Consumer<() -> Int> = Consumer(fn (_) -> 1)
timed : Consumer<() uses Time -> Int> = Consumer(fn (_) -> 2)
main = timed == pure|}
               ));
          test_case "a pattern, a delayed field and a record update" `Quick
            (has_signature "go" "fun go() uses Dice, Time : Int"
               (clock_and_dice
              ^ "type Box<a> = Box(step : a, tag : Int)\n\
                 fun read(box) = let fun get() = box.step() in get()\n\
                 fun go() = let b = Box(step = now, tag = 0) Box(step, _) = b \
                 in step() + read(Box(..b, step = roll))\n\
                 main = 0"));
          test_case "the right sides of local bindings belong to the call"
            `Quick
            (has_signature "go"
               "fun go() uses Dice, Time, Trace : Option<() uses Time -> Int>"
               (clock_and_dice
              ^ "effect Trace = fun log(n : Int) : Unit end\n\
                 fun go() = let n = now() Unit = log(n) Some(x) <- \
                 Some(roll()) in Some(fn () -> x + now())\n\
                 main = 0"));
          test_case "a fallible step passes on a latent error requirement"
            `Quick
            (has_signature "go"
               "fun go() : Result<a, () uses Dice, Time -> Int> where a : \
                Numeric"
               (clock_and_dice
              ^ "fun go() = let Ok(_) <- Err(now) in if True then Ok(1) else \
                 Err(roll)\n\
                 main = 0"));
          test_case "the two kinds of variable and an ordinary constraint"
            `Quick
            (has_signature "larger?"
               "fun larger?(f : () uses e -> a, x : a) uses e : Bool where a : \
                Comparable"
               "fun larger?(f, x) = f() > x\nmain = larger?(fn () -> 3, 2)");
          test_case "a recursive call can choose a fresh bound" `Quick
            (has_signature "go" "fun go() uses Dice, Time : Int"
               (clock_and_dice
              ^ "fun loop(n : Int, f : () uses e -> Int) uses Time, e : Int = \
                 if n == 0 then f() else loop(n - 1, now)\n\
                 fun go() = loop(3, roll)\n\
                 main = 0"));
          test_case "a group and its operations keep their own docs" `Quick
            (files_have_docs
               [
                 ( "Example",
                   None,
                   [ ("Time", "When."); ("now", "The reading.") ] );
               ]
               [
                 ( "Example.nite",
                   "module Example exposing (zero)\n\
                    ## When.\n\
                    effect Time =\n\
                   \  ## The reading.\n\
                   \  fun now() : Int\n\
                    end\n\
                    zero = 0" );
               ]);
        ] );
      ( "stateless handlers",
        [
          test_case "the target, not the answer, determines the result" `Quick
            (accepts "Pair<Int, Bool>"
               (clock ^ "main = handle Pair(now(), True) with | now() -> 42 end"));
          test_case "all members, in any order, can use different result types"
            `Quick
            (accepts "Int"
               (files_effect
              ^ {|main =
  handle let Unit = put(1, ~contents = all()) in read(2) with
  | put(_, _) -> Unit
  | all() -> ""
  | read(n) -> n
  end|}
               ));
          test_case "the requirement of the callback less the group" `Quick
            (has_signature "fixed"
               "fun fixed(job : () uses Time, e -> a) uses e : a"
               (clock
              ^ "fun fixed(job) = handle job() with | now() -> 42 end\n\
                 main = Pair(fixed(now), fixed(fn () -> True))"));
          test_case "a fixed promise allows the group as well" `Quick
            (has_signature "fixed" "fun fixed(job : () uses Time -> Int) : Int"
               (clock
              ^ "fun fixed(job) : Int = handle job() with | now() -> 42 end\n\
                 main = fixed(now)"));
          test_case
            "the callback returned from the target keeps its requirements"
            `Quick
            (has_signature "split"
               "fun split(job : () uses e -> a) uses rest : Pair<a, () uses e \
                -> a> where e fits (Time, rest)"
               (clock
              ^ "fun split(job) = handle Pair(job(), job) with | now() -> 0 end\n\
                 main = split(now)"));
          test_case "a separate call outside is not masked" `Quick
            (has_signature "sample"
               "fun sample(job : () uses e -> a) uses e : Pair<a, a>"
               (clock
              ^ "fun sample(job) = Pair(handle job() with | now() -> 1 end, \
                 job())\n\
                 main = 0"));
          test_case "several groups can share a handler" `Quick
            (has_signature "both"
               "fun both(job : () uses Dice, Time, e -> a) uses e : a"
               (clock_and_dice
              ^ "fun both(job) = handle job() with | now() -> 1 | roll() -> 2 \
                 end\n\
                 main = both(fn () -> now() + roll())"));
          test_case "an answer runs outside every group of the handler" `Quick
            (has_signature "read" "fun read() uses Dice : Int"
               (clock_and_dice
              ^ "fun read() = handle now() with | now() -> roll() | roll() -> \
                 1 end\n\
                 main = 0"));
          test_case "nested handling can cover a forwarded operation" `Quick
            (accepts "Int"
               (clock
              ^ "main = handle handle now() with | now() -> now() + 1 end with \
                 | now() -> 2 end"));
          test_case "an unused group's answer still contributes" `Quick
            (has_signature "unused" "fun unused() uses Time : Bool"
               (clock
              ^ "fun unused() = handle True with | now() -> now() end\nmain = 0"
               ));
          test_case
            "a fixed callback parameter of an operation can be handled in its \
             answer"
            `Quick
            (accepts "Int"
               (clock
              ^ {|effect Reader = fun read(job : () uses Time -> Int) : Int end
main = handle read(now) with | read(step) -> handle step() with | now() -> 2 end end|}
               ));
          test_case
            "an operation keeps its result contract even with a pure answer"
            `Quick
            (accepts "List<() uses Time -> Int>"
               (clock
              ^ "effect Source = fun next() : () uses Time -> Int end\n\
                 main = [handle next() with | next() -> fn () -> 1 end]"));
          test_case "a callback in a delayed field read through a local helper"
            `Quick
            (has_signature "use"
               "fun use(box : Box<() uses e -> a>) uses rest : Pair<a, () uses \
                e -> a> where e fits (Time, rest)"
               (clock
              ^ {|type Box<a> = Box(job : a)
fun use(box) =
  let fun go() = handle box.job() with | now() -> 0 end in
  Pair(go(), box.job)
main = use(Box(job = now))|}
               ));
          test_case "a handler in a recursive definition" `Quick
            (has_signature "go"
               "fun go(n : a, job : () uses Time, e -> b) uses e : b where a : \
                Numeric, a : Eq"
               (clock
              ^ "fun go(n, job) = handle if n == 0 then job() else go(n - 1, \
                 job) with | now() -> 0 end\n\
                 main = go(2, now)"));
          test_case "a bound covers exactly what is not handled" `Quick
            (accepts "Int"
               (clock
              ^ "fun fixed(job : () uses e -> Int) uses rest : Int where e \
                 fits (Time, rest) = handle job() with | now() -> 1 end\n\
                 main = fixed(now)"));
          test_case "a private group can be handled inside a public definition"
            `Quick
            (files_have_reference (Some [ "fun fixed() : Int" ])
               [
                 ( "Watch.nite",
                   "module Watch exposing (fixed)\n" ^ clock
                   ^ "fun fixed() = handle now() with | now() -> 1 end" );
               ]);
          test_case "a qualified and a listed operation select one group" `Quick
            (files_have_signatures [ "main : Bool" ]
               (using_clock
                  {|import Device.Clock as C exposing (now)
main = handle C.after?(now(), ~limit = 0) with
  | C.now() -> 2
  | C.after?(n, other) -> n > other
  end|}));
          test_case "the same nominal group through an intermediate module"
            `Quick
            (files_have_signatures
               [ "main : Pair<Int, () uses Wall.Time -> Int>" ]
               (using_timer
                  {|import Device.Clock as Wall
import Timer
main = handle Timer.stamp() with | Wall.now() -> 1 | Wall.after?(_, _) -> False end|}));
        ] );
      ( "stateful handlers",
        [
          test_case "the target result and the final state" `Quick
            (accepts "Pair<List<Int>, Int>"
               (clock
              ^ "main = handle [now(), now()] with n = 0 | now() -> Pair(n, n \
                 + 1) end"));
          test_case "a branch need not build its pair directly" `Quick
            (accepts "Pair<Bool, String>"
               (clock
              ^ {|fun step(text) = Pair(String.length(text), text <> ".")
main = handle now() == 0 with s = "" | now() -> step(s) end|}
               ));
          test_case "the initial value can be defined later" `Quick
            (accepts "Pair<Int, List<Int>>"
               (clock
              ^ "main = handle now() with ns = start | now() -> Pair(1, 2 :: \
                 ns) end\n\
                 start : List<Int> = []"));
          test_case "the initial and next states can have an open type" `Quick
            (has_signature "save" "fun save(x : a) : Pair<Int, List<a>>"
               (clock
              ^ "fun save(x) = handle now() with xs = [] | now() -> Pair(0, x \
                 :: xs) end\n\
                 main = save(True)"));
          test_case "initialize and answer outside both selected groups" `Quick
            (has_signature "outside"
               "fun outside() uses Dice, Time : Pair<Pair<Int, Int>, Int>"
               (clock_and_dice
              ^ {|fun outside() =
  handle Pair(now(), roll()) with n = roll()
  | now() -> Pair(n, now())
  | roll() -> Pair(n, n + 1)
  end
main = 0|}
               ));
          test_case "a later state need not be as pure as the initializer"
            `Quick
            (has_signature "later"
               "fun later() : Pair<Int, () uses Time -> Int>"
               (clock
              ^ {|fun zero() : Int = 0
fun later() = handle now() with next = zero | now() -> Pair(1, now) end
main = later()|}
               ));
          test_case "a function in state feeds back into the answer" `Quick
            (has_signature "cycle"
               "fun cycle(x : () uses e -> Int) uses Dice, e : Pair<Int, () \
                uses Dice, e -> Int>"
               (clock_and_dice
              ^ {|fun cycle(x) =
  handle now() with call = x
  | now() -> Pair(call(), fn () -> call() + roll())
  end
main = 0|}
               ));
          test_case "a local function can close over the current state" `Quick
            (has_signature "store"
               "fun store(job : () uses e -> a) : Pair<Int, () uses e -> a> \
                where a : Numeric"
               (clock
              ^ {|fun store(job) =
  handle now() with current = job
  | now() -> let fun next() = current() + 1 in Pair(0, next)
  end
main = store(now)|}
               ));
          test_case "a stateful handler can return a callback it called" `Quick
            (has_signature "run"
               "fun run(job : () uses e -> a) uses rest : Pair<Pair<a, () uses \
                e -> a>, Int> where e fits (Time, rest)"
               (clock
              ^ {|fun run(job) =
  handle Pair(job(), job) with n = 0
  | now() -> Pair(n, n + 1)
  end
main = run(now)|}
               ));
          test_case "a public result need not mention a private group" `Quick
            (files_have_signatures
               [
                 "fun read() : Pair<Int, Int>";
                 "effect Time =\n  fun now() : Int\nend";
               ]
               [
                 ( "Local.nite",
                   "module Local exposing (read)\n"
                   ^ "fun read() = handle now() with n = 1 | now() -> Pair(n, \
                      n) end\n" ^ clock );
               ]);
        ] );
      ( "state errors",
        [
          test_case "a stateful answer has two parts" `Quick
            (rejects
               "2:43: the branch for `now` must give a Pair<Int, Int>, but \
                this is a number"
               (clock ^ "main = handle now() with n = 0 | now() -> n end"));
          test_case "suggest the required pair" `Quick
            (hints
               "a stateful branch gives `Pair(answer, next_state)`; the caller \
                gets just the answer"
               (clock ^ "main = handle now() with n = 0 | now() -> n end"));
          test_case "point to the first part of a wrong answer" `Quick
            (rejects
               "2:48: `now` must be answered with an Int, but this is a Bool"
               (clock
              ^ "main = handle now() with n = 0 | now() -> Pair(True, n) end"));
          test_case "point to the next state" `Quick
            (rejects
               "2:51: the next state of `n` must be a number, but this is a \
                Bool"
               (clock
              ^ "main = handle now() with n = 0 | now() -> Pair(1, True) end"));
          test_case "check the next state of a computed pair" `Quick
            (rejects
               "3:43: the next state of `n` must be an Int, but this is a \
                String"
               (clock
              ^ {|fun step(n) = Pair(n, "next")
main = handle now() with n = 1 | now() -> step(n) end|}
               ));
          test_case "branches of different groups agree on the state" `Quick
            (rejects
               "3:80: the next state of `v` must be a List<Bool>, but this is \
                a List<Int>"
               (clock_and_dice
              ^ "main = handle now() with v = [] | now() -> Pair(1, [True]) | \
                 roll() -> Pair(0, [1]) end"));
          test_case "the state cannot contain itself" `Quick
            (rejects
               "2:48: this would need a type that contains itself: `a` would \
                have to be `List<a>`"
               (clock
              ^ "main = handle 1 with n = [] | now() -> Pair(1, [n]) end"));
          test_case "a seed declaration still has to settle its own type" `Quick
            (rejects "3:1: the empty list `start` needs an element type"
               (clock
              ^ "main = handle now() with ns = start | now() -> Pair(1, 2 :: \
                 ns) end\n\
                 start = []"));
          test_case "the state is not in scope in the target" `Quick
            (rejects "2:15: there is no value named `n` in scope"
               (clock ^ "main = handle n with n = 1 | now() -> Pair(n, n) end"));
          test_case "the state is not in scope in its initializer" `Quick
            (rejects "2:30: there is no value named `n` in scope"
               (clock
              ^ "main = handle now() with n = n | now() -> Pair(n, n) end"));
          test_case "the initializer counts for dependencies" `Quick
            (rejects "2:1: the value `main` is defined in terms of itself"
               (clock
              ^ "main = handle 1 with n = main | now() -> Pair(0, n) end"));
          test_case "state cannot shadow an operation" `Quick
            (rejects "2:22: `now` is already defined"
               (clock ^ "main = handle 1 with now = 0 | now() -> Pair(0, 1) end"));
          test_case "a branch parameter cannot shadow state" `Quick
            (rejects "3:34: `n` is already defined"
               (clock
              ^ "effect Step = fun add(i : Int) : Int end\n\
                 main = handle 1 with n = 0 | add(n) -> Pair(n, 1) end"));
          test_case "the initializer is not covered by its handler" `Quick
            (rejects
               "2:30: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock
              ^ "main = handle now() with n = now() | now() -> Pair(n, n) end"));
          test_case "the next state is not covered by its handler" `Quick
            (rejects
               "2:47: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock
              ^ "main = handle 1 with n = 0 | now() -> Pair(n, now()) end"));
          test_case "the final state has to fit the signature" `Quick
            (rejects "3:79: this needs `Time`"
               (clock
              ^ {|fun zero() = 0
fun fail() : Pair<Int, () -> Int> = handle 1 with n = zero | now() -> Pair(1, now) end
main = 0|}
               ));
          test_case "the next state can make a branch impure" `Quick
            (rejects
               "3:56: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock
              ^ {|fun zero() = 0
main = handle now() with f = zero | now() -> Pair(f(), now) end|}
               ));
          test_case "a state passed as an answer has to fit the operation"
            `Quick
            (rejects "3:31: this needs `Time`"
               (clock
              ^ {|effect Action = fun read() : () -> Int end
main = handle read() with f = now | read() -> Pair(f, f) end|}
               ));
          test_case "a local Pair is not the standard one" `Quick
            (files_reject ~library:[]
               "test.nite:3:22: a handler with state needs the `Pair` of the \
                standard library"
               [
                 ( "test.nite",
                   clock
                   ^ {|type Pair<a, b> = Pair(a, b)
main = handle 1 with n = 0 | now() -> Pair(n, n) end|}
                 );
               ]);
        ] );
      ( "handler errors",
        [
          test_case "every missing operation in declaration order" `Quick
            (rejects
               "2:8: this `handle` does not answer `put` and `all` of `Files`"
               (files_effect ^ "main = handle 2 with | read(n) -> n end"));
          test_case "the whole group even if the operation is not called" `Quick
            (hints
               "answer every operation of the group once; to pass one on, call \
                it in its own branch"
               (files_effect ^ "main = handle 2 with | read(n) -> n end"));
          test_case "the same operation twice" `Quick
            (rejects "2:41: `now` is answered twice in this `handle`"
               (clock ^ "main = handle now() with | now() -> 1 | now() -> 2 end"));
          test_case "duplicates under different names" `Quick
            (files_reject
               "test.nite:2:43: `now` is answered twice in this `handle`"
               (using_clock
                  "import Device.Clock as C exposing (now)\n\
                   main = handle now() with | C.now() -> 1 | now() -> 2 end"));
          test_case "where the duplicate was first answered" `Quick
            (files_related
               [ ("test.nite:2:28", "now", "first answered here") ]
               (using_clock
                  "import Device.Clock as C exposing (now)\n\
                   main = handle now() with | now() -> 1 | C.now() -> 2 end"));
          test_case "a missing operation by its qualified name" `Quick
            (files_reject
               "test.nite:2:8: this `handle` does not answer `C.after?` of \
                `C.Time`"
               (using_clock
                  "import Device.Clock as C exposing (now)\n\
                   main = handle now() with | now() -> 1 end"));
          test_case "a missing operation that the import lists" `Quick
            (files_reject
               "test.nite:2:8: this `handle` does not answer `after?` of `Time`"
               (using_clock
                  "import Device.Clock as C exposing (Time, after?)\n\
                   main = handle C.now() with | C.now() -> 1 end"));
          test_case "handling a local group does not cover its namesake" `Quick
            (files_reject
               "test.nite:3:15: this needs `C.Time`, but computing the \
                top-level value `main` must be pure"
               (using_clock
                  ("import Device.Clock as C\n" ^ clock
                 ^ "main = handle C.now() with | now() -> 1 end")));
          test_case "an alias instead of a declaration" `Quick
            (rejects "3:30: `saved` is not an operation"
               (clock
              ^ "saved = now\nmain = handle saved() with | saved() -> 2 end"));
          test_case "a function with the same type is not an operation" `Quick
            (rejects "3:29: `read` is not an operation"
               (clock
              ^ "fun read() uses Time : Int = now()\n\
                 main = handle read() with | read() -> 2 end"));
          test_case "a parameter is not an operation" `Quick
            (rejects "2:46: `now_job` is not an operation"
               (clock
              ^ "fun fixed(now_job) = handle now_job() with | now_job() -> 2 end\n\
                 main = 0"));
          test_case "an unknown operation" `Quick
            (rejects "2:28: there is no operation named `tick` in scope"
               (clock ^ "main = handle now() with | tick() -> 2 end"));
          test_case "an operation not listed in the import" `Quick
            (files_hint
               "`Device.Clock` exposes `now`: write `C.now`, or list it in the \
                import, as in `import Device.Clock as C exposing (now)`"
               (using_clock
                  "import Device.Clock as C\n\
                   main = handle C.now() with | now() -> 1 end"));
          test_case "a branch still has to use the alias" `Quick
            (files_reject
               "test.nite:2:30: `Device.Clock` is called `C` in this file"
               (using_clock
                  "import Device.Clock as C\n\
                   main = handle C.now() with | Device.Clock.now() -> 1 end"));
          test_case "a named argument still needs a binding" `Quick
            (rejects
               "2:24: `put` takes 2 arguments, but this branch has 1 parameter"
               (files_effect ^ "main = handle 2 with | put(n) -> Unit end"));
          test_case "too many parameters" `Quick
            (rejects
               "2:24: `now` takes 0 arguments, but this branch has 1 parameter"
               (clock ^ "main = handle 2 with | now(x) -> x end"));
          test_case "a forwarding call needs the tilde" `Quick
            (files_reject
               "test.nite:2:64: the argument `limit` of `C.after?` is passed \
                by name"
               (using_clock
                  "import Device.Clock as C\n\
                   main = handle C.now() with | C.after?(n, limit) -> \
                   C.after?(n, limit) | C.now() -> 1 end"));
          test_case "a parameter cannot be bound twice" `Quick
            (rejects "2:31: `n` is already defined"
               (files_effect ^ "main = handle 2 with | put(n, n) -> Unit end"));
          test_case "a parameter cannot shadow a declaration" `Quick
            (rejects "2:29: `put` is already defined"
               (files_effect ^ "main = handle 2 with | read(put) -> 2 end"));
          test_case "no binding in the target" `Quick
            (rejects "2:15: there is no value named `n` in scope"
               (files_effect
              ^ "main = handle n with | read(n) -> n | put(_,_) -> Unit | \
                 all() -> \"\" end"));
          test_case "no binding in a sibling branch" `Quick
            (rejects "2:67: there is no value named `n` in scope"
               (files_effect
              ^ "main = handle 1 with | read(n) -> n | put(_,_) -> Unit | \
                 all() -> n end"));
          test_case "the type of an unused answer" `Quick
            (rejects
               "3:51: `roll` must be answered with an Int, but this is a Bool"
               (clock_and_dice
              ^ "main = handle now() with | now() -> 2 | roll() -> True end"));
          test_case "an operation cannot delegate to itself at top level" `Quick
            (rejects
               "2:37: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock ^ "main = handle now() with | now() -> now() end"));
          test_case "an unselected group passes through" `Quick
            (rejects
               "3:23: this needs `Dice`, but computing the top-level value \
                `main` must be pure"
               (clock_and_dice
              ^ "main = handle now() + roll() with | now() -> 2 end"));
          test_case "a returned function called after end still needs its group"
            `Quick
            (rejects
               "2:8: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock ^ "main = handle now with | now() -> 0 end()"));
          test_case "the promise on a returned function" `Quick
            (rejects "2:27: this needs `Time`"
               (clock
              ^ "fun later() : () -> Int = handle now with | now() -> 0 end\n\
                 main = 0"));
          test_case "a function in an answer must fit the operation's promise"
            `Quick
            (rejects "3:40: this needs `Time`"
               (clock
              ^ "effect Source = fun next() : () -> Int end\n\
                 main = [handle next() with | next() -> now | now() -> 0 end]"));
          test_case "a mask cannot discharge a whole parameter" `Quick
            (rejects "2:48: this call needs whatever `e` includes"
               (clock
              ^ "fun run(job : () uses e -> Int) : Int = handle job() with | \
                 now() -> 0 end\n\
                 main = 0"));
          test_case
            "a mask does not relax the callback type of another function" `Quick
            (rejects "4:20: this needs `Time`"
               (clock_and_dice
              ^ "fun pure(f : () -> Int) : Int = f()\n\
                 main = handle pure(now) with | now() -> 0 end"));
          test_case "a mask on a public callback exposes the private group"
            `Quick
            (files_reject
               "Local.nite:1:24: `fixed` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Local.nite",
                   "module Local exposing (fixed)\n" ^ clock
                   ^ "fun fixed(f) = handle f() with | now() -> 1 end" );
               ]);
          test_case "a reference in an answer counts for initialization" `Quick
            (rejects "2:1: the value `main` is defined in terms of itself"
               (clock ^ "main = handle now() with | now() -> main end"));
        ] );
      ( "public effect groups",
        [
          test_case "qualified group and operations, including a named pipe"
            `Quick
            (files_have_signatures
               [
                 "fun test() uses Device.Clock.Time : Bool";
                 "main : List<() uses Device.Clock.Time -> Int>";
               ]
               (using_clock
                  {|import Device.Clock
fun test() uses Device.Clock.Time : Bool =
  Device.Clock.now() |> Device.Clock.after?(~limit = 4)
main = [Device.Clock.now]|}));
          test_case "an alias and just the group" `Quick
            (files_have_signatures
               [ "fun test() uses Time : Int"; "main : Int" ]
               (using_clock
                  "import Device.Clock as C exposing (Time)\n\
                   fun test() uses C.Time : Int = C.now()\n\
                   main = 0"));
          test_case "an operation alone, even in a higher-order call" `Quick
            (files_have_signatures
               [ "fun test() uses C.Time : List<Int>"; "main : Int" ]
               (using_clock
                  "import Device.Clock as C exposing (now)\n\
                   fun test() = List.map([1], fn (_) -> now())\n\
                   main = 0"));
          test_case "a group and one operation" `Quick
            (files_have_signatures
               [ "fun test() uses Time : Bool"; "main : Int" ]
               (using_clock
                  "import Device.Clock as C exposing (Time, after?)\n\
                   fun test() = after?(C.now(), ~limit = 0)\n\
                   main = 0"));
          test_case "all operations, still available by qualified name" `Quick
            (files_have_signatures
               [
                 "fun test() uses Time : Bool";
                 "main : List<() uses Time -> Int>";
               ]
               (using_clock
                  "import Device.Clock as C exposing (Time(..))\n\
                   fun test() = after?(now(), ~limit = C.now())\n\
                   main = [now, C.now]"));
          test_case "the checked import and header include the operation names"
            `Quick (fun () ->
              let program =
                checked_files
                  (using_clock
                     "import Device.Clock as C exposing (Time(..))\nmain = 0")
              in
              let clock =
                List.find
                  (fun (file : Type_checker.checked) ->
                    file.name = Some "Device.Clock")
                  program.modules
              in
              check
                (option (list string))
                "header order"
                (Some [ "now"; "after?" ])
                clock.exposed;
              let imported =
                List.find
                  (fun (i : Type_checker.import) -> i.called = "C")
                  (entry program).imports
              in
              check (list string) "imported functions" [ "after?"; "now" ]
                imported.values;
              check (list string) "not constructors" [] imported.constructors);
          test_case "no direct import, in an inferred type and a field" `Quick
            (files_have_signatures
               [
                 "fun test() uses Device.Clock.Time : Pair<Int, () uses \
                  Device.Clock.Time -> Int>";
                 "fun get(t : Timer.Timer) : () uses Device.Clock.Time -> Int";
                 "main : Int";
               ]
               (using_timer
                  "import Timer\n\
                   fun test() = Timer.stamp()\n\
                   fun get(t : Timer.Timer) = t.step\n\
                   main = 0"));
          test_case
            "rename an operation, a declared contract, a field and an inferred \
             path together"
            `Quick
            (files_have_signatures
               [
                 "fun test() uses Wall.Time : Pair<Int, () uses Wall.Time -> \
                  Int>";
                 "fun get() uses Wall.Time : Int";
                 "fun cap() uses Wall.Time : Int";
                 "main : Int";
               ]
               (using_timer
                  {|import Timer exposing (Timer(..))
import Device.Clock as Wall
fun test() = Timer.stamp()
fun get() = let t = Timer(step = Wall.now) in Timer.run(t.step)
fun cap() = Timer.cap(Wall.now)
main = Timer.cap(fn () -> 42)|}));
          test_case
            "an imported mask affects only the right Time on the right path"
            `Quick
            (files_have_signatures
               [
                 "effect Time =\n  fun now() : Int\nend";
                 "fun test() uses Time : Pair<Int, () uses Time, Wall.Time -> \
                  Int>";
                 "main : Pair<Int, () uses Wall.Time -> Int>";
               ]
               (using_timer
                  ("import Timer\nimport Device.Clock as Wall\n" ^ clock
                 ^ "fun test() = Timer.split(fn () -> now() + Wall.now())\n\
                    main = Timer.split(Wall.now)")));
          test_case "the same spelling and operations in different modules"
            `Quick
            (files_have_signatures
               [ "fun test() uses Other.Time, Time : Int"; "main : Int" ]
               [
                 device_clock;
                 ("Other.nite", "module Other exposing (Time(..))\n" ^ clock);
                 ( "test.nite",
                   "import Device.Clock exposing (Time(..))\n\
                    import Other\n\
                    fun test() = Other.now() + now()\n\
                    main = 0" );
               ]);
          test_case "a group can refer to another group in a nested arrow"
            `Quick
            (files_have_signatures
               [
                 "fun test() uses S.Source : () uses C.Time -> Int";
                 "main : Int";
               ]
               [
                 device_clock;
                 ( "Signals.nite",
                   "module Signals exposing (Source(..))\n\
                    import Device.Clock exposing (Time)\n\
                    effect Source = fun get() : () uses Time -> Int end" );
                 ( "test.nite",
                   "import Signals as S\n\
                    import Device.Clock as C\n\
                    fun test() = S.get()\n\
                    main = 0" );
               ]);
          test_case "a cap from another module does not accept the local Time"
            `Quick
            (files_reject "test.nite:3:24: this needs `Time`"
               (using_timer
                  ("import Timer\n" ^ clock
                 ^ "fun test() = Timer.cap(now)\nmain = 0")));
          test_case "a promise in another module keeps its source spelling"
            `Quick
            (files_related
               [
                 ( "Timer.nite:5:21",
                   "Time",
                   "this `uses` list does not allow it" );
               ]
               (using_timer
                  ("import Timer\n" ^ clock
                 ^ "fun test() = Timer.run(now)\nmain = 0")));
          test_case
            "a group and an operation are not interchangeable in an import"
            `Quick
            (files_hint
               "`Device.Clock` exposes `now`: write `C.now`, or list it in the \
                import, as in `import Device.Clock as C exposing (now)`"
               (using_clock
                  "import Device.Clock as C exposing (Time)\nmain = [now]"));
          test_case "an imported operation cannot run during initialization"
            `Quick
            (files_reject
               "test.nite:2:8: this needs `C.Time`, but computing the \
                top-level value `main` must be pure"
               (using_clock
                  "import Device.Clock as C exposing (now)\nmain = now()"));
          test_case "importing one operation does not import the group" `Quick
            (files_hint
               "`Device.Clock` exposes the effect group `Time`: write \
                `C.Time`, or list it in the import, as in `import Device.Clock \
                as C exposing (Time)`"
               (using_clock
                  "import Device.Clock as C exposing (now)\n\
                   fun test() uses Time = now()\n\
                   main = 0"));
          test_case "an alias is the only name of a module in uses" `Quick
            (files_reject
               "test.nite:2:17: `Device.Clock` is called `C` in this file"
               (using_clock
                  "import Device.Clock as C\n\
                   fun test() uses Device.Clock.Time = C.now()\n\
                   main = 0"));
          test_case "duplicate qualified and bare requirements" `Quick
            (files_reject
               "test.nite:2:23: `Time` is listed twice in this `uses`"
               (using_clock
                  "import Device.Clock as C exposing (Time)\n\
                   fun test() uses Time, C.Time = C.now()\n\
                   main = 0"));
          test_case "no group by this name" `Quick
            (files_reject
               "test.nite:2:19: the module `Device.Clock` has no effect group \
                named `Tick`"
               (using_clock
                  "import Device.Clock as C\n\
                   fun test() uses C.Tick = C.now()\n\
                   main = 0"));
          test_case "imported groups cannot be shadowed" `Quick
            (files_reject
               "test.nite:2:8: the effect group `Time` is already defined"
               (using_clock
                  ("import Device.Clock exposing (Time)\n" ^ clock ^ "main = 0")));
          test_case "a type cannot shadow an imported group" `Quick
            (files_reject
               "test.nite:2:6: `Time` is already the name of an effect group"
               (using_clock
                  "import Device.Clock exposing (Time)\n\
                   type Time = Tick\n\
                   main = 0"));
          test_case "a group cannot shadow an imported type" `Quick
            (files_reject "test.nite:2:8: `Time` is already the name of a type"
               [
                 ("Times.nite", "module Times exposing (Time)\ntype Time = Tick");
                 ( "test.nite",
                   "import Times exposing (Time)\n" ^ clock ^ "main = 0" );
               ]);
          test_case "an imported type and group cannot have one bare name"
            `Quick
            (files_reject "test.nite:2:24: `Time` is already imported"
               [
                 device_clock;
                 ("Times.nite", "module Times exposing (Time)\ntype Time = Tick");
                 ( "test.nite",
                   "import Device.Clock exposing (Time)\n\
                    import Times exposing (Time)\n\
                    main = 0" );
               ]);
          test_case "an adapter may allow more than the job needs now" `Quick
            (files_have_signatures
               [
                 "fun timestamp(job : () uses C.Time -> Int) : () uses C.Time \
                  -> Int";
                 "timed : Adapter<() uses C.Time -> Int>";
                 "fun test() uses C.Time : Pair<Int, () uses C.Time -> Int>";
                 "main : Pair<Int, () uses C.Time -> Int>";
               ]
               (using_adapter
                  "fun test() = Layer.preview(timed, C.now)\n\
                   main = Layer.preview(timed, fn () -> 0)"));
          test_case "a job has to fit the adapter, even across modules" `Quick
            (files_reject "test.nite:7:35: this needs `Time`"
               (using_adapter
                  (clock ^ "fun test() = Layer.preview(timed, now)\nmain = 0")));
          test_case "a group can stop between inputs but reach the call" `Quick
            (files_have_signatures
               [
                 "fun timestamp(job : () uses C.Time -> Int) : () uses C.Time \
                  -> Int";
                 "timed : Adapter<() uses C.Time -> Int>";
                 "fun keep(step : () -> Int) : () -> Int";
                 "pure : Adapter<() -> Int>";
                 "fun test() uses C.Time : Pair<Int, () -> Int>";
                 "main : Int";
               ]
               (using_adapter
                  {|fun keep(step : () -> Int) : () -> Int = step
pure : Adapter<() -> Int> = Adapter(wrap = keep)
fun test() = Layer.cached(pure, C.now)
main = 0|}));
          test_case
            "nested requirements have one spelling in the group and its \
             operations"
            `Quick
            (files_have_reference
               (Some
                  [
                    "effect Source =\n\
                    \  fun echo(f : () uses Time -> Int) : () uses Time -> Int\n\
                     end";
                    "fun echo(f : () uses Time -> Int) uses Source : () uses \
                     Time -> Int";
                  ])
               [
                 device_clock;
                 ( "Signals.nite",
                   {|module Signals exposing (Source(..))
import Device.Clock as C exposing (Time)
effect Source =
  fun echo(f : () uses C.Time -> Int) : () uses Time -> Int
end|}
                 );
               ]);
          test_case "a group is not a qualified type" `Quick
            (files_reject
               "test.nite:2:10: `Time` is an effect group of `Device.Clock`, \
                not a type"
               (using_clock "import Device.Clock as C\nmain : C.Time = 0"));
          test_case "no operation twice through the same import" `Quick
            (files_reject "test.nite:1:41: `now` is listed twice"
               (using_clock
                  "import Device.Clock exposing (Time(..), now)\nmain = 0"));
          test_case "the group brings in the first occurrence of the operation"
            `Quick
            (files_related
               [
                 ( "test.nite:1:31",
                   "Time(..)",
                   "imports `now` from `Device.Clock`" );
               ]
               (using_clock
                  "import Device.Clock exposing (Time(..), now)\nmain = 0"));
          test_case "an operation clashes with a value imported first" `Quick
            (files_reject "test.nite:2:31: `now` is already imported"
               [
                 device_clock;
                 ("Other.nite", "module Other exposing (now)\nnow = 0");
                 ( "test.nite",
                   "import Other exposing (now)\n\
                    import Device.Clock exposing (Time(..))\n\
                    main = 0" );
               ]);
          test_case "an imported group cannot be re-exported" `Quick
            (files_reject
               "Other.nite:1:24: the effect group `Time` is not declared in \
                this file"
               [
                 device_clock;
                 ( "Other.nite",
                   "module Other exposing (Time(..))\n\
                    import Device.Clock exposing (Time)" );
               ]);
          test_case "a group is not exposed without its operations" `Quick
            (files_reject
               "Watch.nite:1:24: the effect group `Time` cannot be exposed \
                without its operations"
               [ ("Watch.nite", "module Watch exposing (Time)\n" ^ clock) ]);
          test_case "an operation is not exposed on its own" `Quick
            (files_reject
               "Watch.nite:1:24: `now` is an operation of `Time`, and an \
                operation is not exposed on its own"
               [ ("Watch.nite", "module Watch exposing (now)\n" ^ clock) ]);
          test_case "the header cannot expose an operation twice" `Quick
            (files_related
               [ ("Watch.nite:1:24", "Time(..)", "already exposes `now`") ]
               [
                 ( "Watch.nite",
                   "module Watch exposing (Time(..), now)\n" ^ clock );
               ]);
          test_case "a private operation stays private" `Quick
            (files_hint
               "the effect group `Time` is private to `Watch`; to expose it \
                and its operations, add `Time(..)` to the list in `module \
                Watch exposing (…)`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (one)\n" ^ clock ^ "one = 1" );
                 ("test.nite", "import Watch\nmain = [Watch.now]");
               ]);
          test_case "a private group stays private" `Quick
            (files_reject "test.nite:2:23: `Watch` does not expose `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (one)\n" ^ clock ^ "one = 1" );
                 ( "test.nite",
                   "import Watch\nfun test() uses Watch.Time = 1\nmain = 0" );
               ]);
          test_case "a public operation cannot mention a private type" `Quick
            (files_reject
               "Watch.nite:1:24: `now` is exposed, but its type mentions \
                `Tick`, which is private"
               [
                 ( "Watch.nite",
                   "module Watch exposing (Time(..))\n\
                    effect Time = fun now() : Tick end\n\
                    type Tick = Tick(Int)" );
               ]);
          test_case "a public operation cannot mention a private group" `Quick
            (files_reject
               "Watch.nite:1:24: `get` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (Source(..))\n" ^ clock
                   ^ "effect Source = fun get() : () uses Time -> Int end" );
               ]);
          test_case "a public constructor cannot mention a private group" `Quick
            (files_reject
               "Watch.nite:1:24: `Box` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (Box(..))\n" ^ clock
                   ^ "type Box = Box(List<() uses Time -> Int>)" );
               ]);
          test_case "an opaque type can keep a group private" `Quick
            (files_have_reference
               (Some [ "type Box"; "box : Box" ])
               [
                 ( "Watch.nite",
                   "module Watch exposing (Box, box)\n" ^ clock
                   ^ "type Box = Box(() uses Time -> Int)\nbox = Box(now)" );
               ]);
          test_case "a group private only in a cap" `Quick
            (files_reject
               "Watch.nite:1:24: `cap` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (cap)\n" ^ clock
                   ^ "fun allow(f : () uses Time -> Int) = Unit\n\
                      fun cap(f) = let Unit = allow(f) in f()" );
               ]);
          test_case "a pure callback cannot need the private group" `Quick
            (files_have_reference (Some [ "fun run(f : () -> Int) : Int" ])
               [
                 ( "Watch.nite",
                   "module Watch exposing (run)\n" ^ clock
                   ^ "fun pure(f : () -> Int) : Unit = Unit\n\
                      fun skip(f : () uses Time, e -> Int) uses e : Int = 0\n\
                      fun run(f) = let Unit = pure(f) in skip(f)" );
               ]);
          test_case "a group private only on a masked path" `Quick
            (files_reject
               "Watch.nite:1:24: `split` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (split)\n" ^ clock
                   ^ "fun skip(f : () uses Time, e -> Int) uses e : Int = 0\n\
                      fun split(f) = Pair(skip(f), f)" );
               ]);
        ] );
      ( "invocation bounds",
        [
          test_case "a finite upper bound, not a fixed requirement" `Quick
            (has_signature "cap"
               "fun cap(step : () uses e -> Int) uses e : Int where e fits \
                (Time)"
               (clock
              ^ "fun accept(f : () uses Time -> Int) : Unit = Unit\n\
                 fun cap(step) = let Unit = accept(step) in step()\n\
                 main = cap(fn () -> 0)"));
          test_case "a type constraint and a bound inferred together" `Quick
            (has_signature "same?"
               "fun same?(f : () uses e -> a, x : a) uses e : Bool where a : \
                Eq, e fits (Time)"
               (clock
              ^ "fun limit(f : () uses Time -> a) : Unit = Unit\n\
                 fun same?(f,x) = let Unit = limit(f) in f() == x\n\
                 main = 0"));
          test_case
            "ordinary constraints come first, independent of source order"
            `Quick
            (has_signature "less?"
               "fun less?(f : () uses e -> t, x : t) uses e : Bool where t : \
                Comparable, e fits (Time)"
               (clock
              ^ "fun less?(f : () uses e -> t, x : t) uses e where e fits \
                 (Time), t : Comparable = f() < x\n\
                 main = less?(fn () -> 1, 2)"));
          test_case "a stated bound on an inferred invocation" `Quick
            (has_signature "test"
               "fun test(f : () uses e -> Int) uses e : Int where e fits (Time)"
               (clock
              ^ "fun accept(f : () uses Time -> Int) : Unit = Unit\n\
                 fun test(f : () uses e -> Int) where e fits (Time) = let Unit \
                 = accept(f) in f()\n\
                 main = 0"));
          test_case "a bound can leave nothing to pass on" `Quick
            (has_signature "test"
               "fun test(f : () uses e -> Int) : Int where e fits (Time)"
               (clock
              ^ "fun skip(f : () uses Time, e -> Int) uses e : Int = 0\n\
                 fun test(f : () uses e -> Int) where e fits (Time) = skip(f)\n\
                 main = test(now)"));
          test_case "different allowances now and later" `Quick
            (has_signature "swap"
               "fun swap(x : () uses e -> Int, y : () uses h -> Int) uses rest \
                : Pair<Int, () uses rest1 -> Int> where e fits (Time, rest), h \
                fits (Dice, rest), e fits (Dice, rest1), h fits (Time, rest1)"
               (clock_and_dice
              ^ {|fun first(f : () uses Time, e -> Int) uses e : Int = 0
fun second(f : () uses Dice, e -> Int) uses e : Int = 0
fun swap(x, y) = Pair(first(x) + second(y), fn () -> second(x) + first(y))
main = swap(now, roll)|}
               ));
          test_case "the adapter's allowance need not be spent now" `Quick
            (has_signature "preview"
               "fun preview(adapter : Adapter<() uses e -> a>, job : () uses h \
                -> a) uses h : Pair<a, () uses e -> a> where h fits (e)"
               "type Adapter<a> = Adapter(wrap : (a) -> a)\n\
                fun preview(adapter, job) = Pair(job(), adapter.wrap(job))\n\
                main = 0");
          test_case "the caller can select an invariant result" `Quick
            (has_signature "make"
               "fun make() : Runner<() uses e -> Int> where e fits (Time)"
               (clock
              ^ {|type Runner<a> = Runner((a) uses Time -> Int)
fun make() = Runner(fn (run) -> run())
pure : Runner<() -> Int> = make()
timed : Runner<() uses Time -> Int> = make()
main = 0|}
               ));
          test_case "bounds can imply another bound through a cycle" `Quick
            (has_signature "call" "fun call() uses Time : Int"
               (clock
              ^ {|fun accept(f : () uses Time -> Int) : Unit = Unit
fun go(f : () uses e -> Int) uses h : Int where e fits (h), h fits (e), h fits (Time) =
  let Unit = accept(f) in f()
fun call() = go(now)
main = go(fn () -> 1)|}
               ));
          test_case "two bounds can leave only the empty choice" `Quick
            (accepts "Int"
               (clock_and_dice
              ^ "fun go(f : () uses e -> Int) : Int where e fits (Time), e \
                 fits (Dice) = f()\n\
                 main = go(fn () -> 0)"));
          test_case "an empty allowance promises purity" `Quick
            (accepts "Int"
               "fun go(f : () uses e -> Int) : Int where e fits () = f()\n\
                main = go(fn () -> 0)");
          test_case "the bound applies afresh at each call" `Quick
            (has_signature "stage" "fun stage() uses Time : () uses Dice -> Int"
               (clock_and_dice
              ^ {|fun go(f : () uses e -> Int) uses e : Int where e fits (Time, Dice) = f()
fun stage() = let n = now |> go() in fn () -> n + go(roll)
main = go(fn () -> 0)|}
               ));
          test_case "a recursive call can make another legal choice" `Quick
            (has_signature "go" "fun go() uses Dice, Time : Int"
               (clock_and_dice
              ^ {|fun loop(n : Int, f : () uses e -> Int) uses Time, e : Int where e fits (Time, Dice) =
  if n == 0 then f() else loop(n-1, now)
fun go() = loop(1, roll)
main = 0|}
               ));
          test_case "a local name is not captured when the signature is copied"
            `Quick
            (has_signature "test"
               "fun test(f : () uses h -> Int) uses rest1 : Pair<Int, () uses \
                h -> Int> where h fits (Time, rest1)"
               (clock
              ^ {|fun ignore(f : () uses Time, e -> Int) uses e : Int = 0
fun test(f) = let fun go(j : () uses e -> Int) uses rest : Int where e fits (Time, rest) = ignore(j) in Pair(go(f), f)
main = 0|}
               ));
          test_case "a local type constraint stays local on copying" `Quick
            (has_signature "test"
               "fun test(step : () uses h -> b) uses h : Bool where b : Eq"
               {|fun test(step) =
  let
    fun same?(f : () uses e -> a) uses e : Bool where a : Eq = f() == f()
  in
  step() == step() and same?(fn () -> 1)
main = test(fn () -> True)|});
          test_case "a name from a recursive neighbour cannot capture a local"
            `Quick
            (has_signature "test" "fun test(x : b) : b"
               {|fun other(y : a) = test(y)
fun test(x) =
  let fun same?(u : a, v : a) where a : Eq = u == v in
  if same?(1, 2) then x else other(x)
main = 0|});
          test_case "a type variable cannot spell a type in lowercase" `Quick
            (has_signature "test" "fun test(f : () uses e -> b) uses e : b"
               "type A = A\nfun test(f) = f()\nmain = 0");
          test_case "a local helper can name the fixed enclosing allowance"
            `Quick
            (has_signature "test" "fun test() uses Dice, Time : Int"
               (clock_and_dice
              ^ {|fun outer(x : () uses e -> Int, y : () uses h -> Int) uses e, h : Int =
  let fun send(step : () uses e, h -> Int) uses e, h : Int = step() in
  send(x) + send(y)
fun test() = outer(now, roll)
main = 0|}
               ));
          test_case "a capture can cover a local variable's finite maximum"
            `Quick
            (has_signature "test"
               "fun test(k : (() uses Time -> Int) uses h -> a) uses h : a"
               (clock
              ^ "fun test(k) = let fun go(step : () uses e -> Int) where e \
                 fits (Time) = k(step) in go(now)\n\
                 main = 0"));
          test_case "a local variable bounded by an enclosing one" `Quick
            (has_signature "test"
               "fun test(k : (() uses Time, e -> Int) uses e1 -> a, tag : () \
                uses e -> Int) uses e1 : a"
               (clock
              ^ "fun test(k, tag : () uses e -> Int) = let fun go(f : () uses \
                 h -> Int) where h fits (Time,e) = k(f) in go(tag)\n\
                 main = 0"));
        ] );
      ( "invocation bound errors",
        [
          test_case "the left side must occur in a uses" `Quick
            (rejects
               "1:51: there is no effect variable named `other` in the \
                signature of `test`"
               "fun test(f : () uses e -> Int) uses h : Int where other fits \
                (e) = f()\n\
                main = 0");
          test_case "the right side cannot introduce a variable either" `Quick
            (rejects
               "1:59: there is no effect variable named `other` in the \
                signature of `test`"
               "fun test(f : () uses e -> Int) uses h : Int where e fits \
                (other) = f()\n\
                main = 0");
          test_case "a type variable does not have a fits bound" `Quick
            (hints
               "`a` is a type variable; use `fits` with an effect variable \
                from `uses`"
               "fun test(value : a) : a where a fits () = value\nmain = 0");
          test_case "no choice between two unknown allowances" `Quick
            (rejects
               "1:65: the right side of `fits` can't include both `h` and `k`"
               "fun test(f : () uses e -> Int) uses h, k : Int where e fits \
                (h, k) = f()\n\
                main = 0");
          test_case "the suggested bound keeps the group and its alias" `Quick
            (files_hint
               "use at most one effect variable here, as in `work fits \
                (C.Time, read)`"
               (using_clock
                  {|import Device.Clock as C
fun run(job : () uses work -> Int) uses C.Time, read, write : Int
    where work fits (C.Time, read, write) = job()
main = 0|}));
          test_case "a group cannot occur twice in a bound" `Quick
            (rejects "2:45: `Time` is listed twice in this `fits`"
               (clock
              ^ "fun test() uses e : Int where e fits (Time, Time) = 0\n\
                 main = 0"));
          test_case "the same allowance in another order is still a duplicate"
            `Quick
            (rejects "2:52: this bound on `e` is stated twice"
               (clock
              ^ "fun test() uses e, h : Int where e fits (Time, h), e fits (h, \
                 Time) = 0\n\
                 main = 0"));
          test_case "a local function cannot restrict an outer choice" `Quick
            (rejects
               "2:51: the effect variable `e` belongs to `outer`, not `inner`"
               (clock
              ^ "fun outer() uses e = let fun inner() uses e where e fits \
                 (Time) = 0 in inner()\n\
                 main = 0"));
          test_case "the empty choice must work too" `Quick
            (rejects "2:47: this call needs `Time`"
               (clock
              ^ "fun test() uses e : Int where e fits (Time) = now()\nmain = 0"
               ));
          test_case "a mixed allowance does not put the group in the variable"
            `Quick
            (rejects "2:70: this call needs whatever `e` includes"
               (clock
              ^ "fun test(f : () uses e -> Int) uses h : Int where e fits \
                 (Time, h) = f()\n\
                 main = 0"));
          test_case "the direction of a bound matters" `Quick
            (rejects "1:64: this call needs whatever `e` includes"
               "fun test(f : () uses e -> Int) uses h : Int where h fits (e) = \
                f()\n\
                main = 0");
          test_case "the body has to cover the whole allowance" `Quick
            (rejects "3:76: this call needs whatever `e` includes"
               (clock_and_dice
              ^ "fun test(f : () uses e -> Int) uses Time : Int where e fits \
                 (Time, Dice) = f()\n\
                 main = 0"));
          test_case "a call exceeding a written cap points to the argument"
            `Quick
            (rejects "4:18: this needs `Dice`"
               (clock_and_dice
              ^ "fun cap(f : () uses e -> Int) uses e : Int where e fits \
                 (Time) = f()\n\
                 fun test() = cap(roll)\n\
                 main = 0"));
          test_case "the promise is the bound at its definition" `Quick
            (related "3:50" "e fits (Time)"
               "this `fits` bound does not allow it"
               (clock_and_dice
              ^ "fun cap(f : () uses e -> Int) uses e : Int where e fits \
                 (Time) = f()\n\
                 fun test() = cap(roll)\n\
                 main = 0"));
          test_case "recursive calls have to meet the same cap" `Quick
            (rejects "3:116: this needs `Dice`"
               (clock_and_dice
              ^ "fun loop(n : Int, f : () uses e -> Int) uses Time, e : Int \
                 where e fits (Time) = if n == 0 then f() else loop(n-1, roll)\n\
                 main = 0"));
          test_case "an invariant result needs a choice for a value" `Quick
            (rejects
               "4:1: Midnite can't tell which effects to allow for the \
                callback in `stored`"
               (clock
              ^ "type Runner<a> = Runner((a) uses Time -> Int)\n\
                 fun make() = Runner(fn (run) -> run())\n\
                 stored = make()\n\
                 main = 0"));
          test_case "a private group in a written bound" `Quick
            (files_reject
               "Watch.nite:1:24: `watch` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (watch)\n" ^ clock
                   ^ "fun watch(f : () uses e -> Int) uses e : Int where e \
                      fits (Time) = f()" );
               ]);
        ] );
      ( "invocation errors",
        [
          test_case "no immediate operation in main" `Quick
            (rejects
               "2:8: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock ^ "main = now()"));
          test_case "an unused value in an imported file is still computed"
            `Quick
            (files_reject
               "Source.nite:4:10: this needs `Time`, but computing the \
                top-level value `unused` must be pure"
               [
                 ( "Source.nite",
                   "module Source exposing (one)\n" ^ clock
                   ^ "one = 1\nunused = now()" );
                 ("test.nite", "import Source\nmain = Source.one");
               ]);
          test_case "not even indirectly through a callback" `Quick
            (rejects
               "3:12: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock ^ "fun run(f) = f()\nmain = run(now)"));
          test_case "a second helper cannot hide an invocation of a capture"
            `Quick
            (rejects
               "3:14: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               (clock
              ^ "fun outer(f) = let fun get() = f fun use() = get()() in use()\n\
                 main = outer(now)"));
          test_case "a pure result annotation" `Quick
            (rejects "2:20: this call needs `Time`"
               (clock ^ "fun test() : Int = now()\nmain = 0"));
          test_case "point to the promise as well" `Quick
            (related "2:14" "Int" "this signature promises a pure call"
               (clock ^ "fun test() : Int = now()\nmain = 0"));
          test_case "the wrong group" `Quick
            (rejects "3:30: this call needs `Time`"
               (clock_and_dice ^ "fun test() uses Dice : Int = now()\nmain = 0"));
          test_case "no smuggling through a returned closure" `Quick
            (rejects "2:35: this call needs `Time`"
               (clock ^ "fun test() : () -> Int = fn () -> now()\nmain = 0"));
          test_case "a pure callback promise applies even if unused" `Quick
            (rejects "3:21: this needs `Time`"
               (clock
              ^ "fun ignore(f : () -> Int) = 1\n\
                 fun test() = ignore(now)\n\
                 main = 0"));
          test_case
            "a callback promise is on the arrow, not the enclosing function"
            `Quick
            (related "2:16" "() -> Int"
               "this function type promises a pure call"
               (clock
              ^ "fun ignore(f : () -> Int) = 1\n\
                 fun test() = ignore(now)\n\
                 main = 0"));
          test_case "a callback's arguments are contravariant" `Quick
            (rejects "4:20: this needs `Time`"
               (clock
              ^ "fun demand(f : () -> Int) = f()\n\
                 fun takes(k : (() uses Time -> Int) -> Int) = k(now)\n\
                 fun test() = takes(demand)\n\
                 main = 0"));
          test_case "a callback's arguments inside a declared type" `Quick
            (rejects "5:8: this needs `Time`"
               (clock
              ^ {|type Consumer<a> = Consumer((a) -> Int)
fun test(c) = let Consumer(k) = c in k(now)
fun pure(k : () -> Int) = k()
main = test(Consumer(pure))|}
               ));
          test_case
            "a hidden consumer still prevents widening through another type"
            `Quick
            (files_reject
               "main.nite:6:36: this needs `Time`, which the signature does \
                not allow"
               [
                 ( "Sinks.nite",
                   {|module Sinks exposing (Sink, store, send)
type Sink<a> = Sink(run : (a) -> Int)
fun store(run) = Sink(run)
fun send(s, x) = s.run(x)|}
                 );
                 ( "main.nite",
                   "import Sinks as S\n" ^ clock
                   ^ {|type Box<a> = Box(sink : S.Sink<a>)
fun demand(f : () -> Int) = f()
pure = Box(sink = S.store(demand))
timed : Box<() uses Time -> Int> = pure
main = S.send(timed.sink, now)|}
                 );
               ]);
          test_case "a variable is not permission to use a concrete group"
            `Quick
            (rejects "2:27: this call needs `Time`"
               (clock ^ "fun test() uses e : Int = now()\nmain = 0"));
          test_case "one universal variable is not another" `Quick
            (rejects "1:47: this call needs whatever `e` includes"
               "fun test(f : () uses e -> Int) uses h : Int = f()\nmain = 0");
          test_case "the whole allowance limits a rigid variable" `Quick
            (related "2:37" "Time, h" "this `uses` list does not allow it"
               (clock
              ^ "fun test(f : () uses e -> Int) uses Time, h : Int = f()\n\
                 main = 0"));
          test_case "a variable cannot be introduced on a value" `Quick
            (rejects "2:17: there is no effect variable named `e` in scope"
               (clock ^ "saved : () uses e -> Int = now\nmain = 0"));
          test_case "a missing group" `Quick
            (rejects "1:17: there is no effect group named `Missing`"
               "fun test() uses Missing : Int = 0\nmain = 0");
          test_case "a repeated allowance" `Quick
            (rejects "2:23: `Time` is listed twice in this `uses`"
               (clock ^ "fun test() uses Time, Time : Int = now()\nmain = 0"));
          test_case "an unknown union cannot be a callback allowance" `Quick
            (rejects
               "1:23: Midnite can't tell whether this callback's requirements \
                belong to `e` or `h`"
               "fun test(f: () uses e,h -> Int) uses e, h : Int = f()\nmain = 0");
          test_case "the same when the allowance is inferred" `Quick
            (rejects
               "1:9: Midnite can't tell which effect variable to use for `f`"
               "fun amb(f) uses e, h : Int = f()\nmain = 0");
          test_case "the inferred choices go on the callback, not the result"
            `Quick
            (hints
               "choose `read` or `write`, for example `job : () uses read -> \
                Int`"
               "fun run(job) uses read, write : Int = job()\nmain = 0");
          test_case "keep the type variable from the function's signature"
            `Quick
            (hints
               "choose `read` or `write`, for example `job : (a) uses read -> \
                Bool`"
               "fun run(n : a, job) uses read, write : Bool = job(n)\nmain = 0");
          test_case "don't print an undecided inner function as pure" `Quick
            (hints
               "give the callback a type with `uses read` or `uses write` \
                before `->`"
               "fun run(job) uses read, write : Int = job()(1)\nmain = 0");
          test_case "a parameter holding a callback isn't itself a callback"
            `Quick
            (rejects
               "1:5: Midnite can't tell which effect variable to use for a \
                callback of `run`"
               "fun run(box) uses read, write : Int = Pair.first(box)()\n\
                main = 0");
          test_case "a callback cannot mix outer and new choices" `Quick
            (rejects
               "2:34: Midnite can't tell whether this callback's requirements \
                belong to `e` or `h`"
               {|fun outer(x : () uses e -> Int) =
  let fun send(step : () uses e, h -> Int) = step() in
  send(x)
main = 0|});
          test_case "an enclosing union does not permit a concrete group" `Quick
            (rejects "4:8: this needs `Time`"
               (clock
              ^ {|fun outer(k : (() uses e, h -> Int) -> Int) : Int =
  let fun send(step) = k(step) in
  send(now)
main = 0|}
               ));
          test_case "a local helper cannot split an outer input either" `Quick
            (rejects
               "1:45: Midnite can't tell which effect variable to use for `f`"
               {|fun outer(k : (() uses e, h -> Int) -> Int, f) : Int =
  let fun send(step) = k(step) in
  send(f)
main = 0|});
          test_case "a local parameter cannot escape into a capture" `Quick
            (rejects
               "1:54: `e` can change on each call to `use`, but a value from \
                outside the function needs one fixed type"
               "fun outer(x) = let fun use(f : () uses e -> Int) = x(f) in 0\n\
                main = 0");
          test_case "an open but capped callback does not specialize itself"
            `Quick
            (rejects
               "4:1: Midnite can't tell which effects to allow for the \
                callback in `stored`"
               (clock
              ^ "fun grant(step : () uses Time -> Int) : Unit = Unit\n\
                 fun cap(step) = let Unit = grant(step) in step()\n\
                 stored = cap\n\
                 main = stored(now)"));
          test_case "a group cannot be repeated" `Quick
            (rejects "2:8: the effect group `Time` is already defined"
               (clock ^ "effect Time = fun later() : Int end\nmain = 0"));
          test_case "the first effect declaration" `Quick
            (related "1:8" "Time" "defined here"
               (clock ^ "effect Time = fun later() : Int end\nmain = 0"));
          test_case "an operation is a top-level name" `Quick
            (rejects "2:5: `now` is already defined"
               (clock ^ "fun now() = 1\nmain = 0"));
          test_case "a fixed operation signature" `Quick
            (rejects "1:28: the operation `int` can't use the type variable `a`"
               "effect Thing = fun int(x : a) : a end\nmain = 0");
          test_case "an operation needs a particular type" `Quick
            (hints "replace `a` with a specific type, such as `Int`"
               "effect Thing = fun int(x : a) : a end\nmain = 0");
          test_case "an operation's callback needs particular effects" `Quick
            (hints
               "list effect groups after `uses`, or leave out `uses` for a \
                pure function"
               "effect Batch = fun run(task : () uses work -> Int) : Int end\n\
                main = 0");
          test_case "a predicate operation" `Quick
            (rejects
               "1:37: `test?` ends in `?`, so it returns a Bool, but it is \
                declared to return an Int"
               "effect Thing = fun test?(x : Int) : Int end\nmain = 0");
          test_case "the names of an operation's parameters" `Quick
            (rejects "1:34: `x` is already defined"
               "effect Thing = fun test(x : Int, x : Int) : Int end\nmain = 0");
          test_case "a module cannot leak a private group" `Quick
            (files_reject
               "Watch.nite:1:24: `watch` is exposed, but its type mentions the \
                private effect group `Time`"
               [
                 ( "Watch.nite",
                   "module Watch exposing (watch)\n" ^ clock
                   ^ "fun watch() = fn () -> now()" );
               ]);
        ] );
      ( "inferred invocation requirements",
        [
          test_case "independent calls now and later" `Quick
            (has_signature "stage"
               "fun stage(flag : Bool, x : () uses e -> a, y : () uses h -> a) \
                uses e : Pair<a, () uses e, h -> a>"
               "fun stage(flag, x, y) = let chosen = if flag then x else y in \
                Pair(x(), fn () -> chosen())\n\
                main = 0");
          test_case "the same when an arrow is known before the join" `Quick
            (has_signature "stage"
               "fun stage(flag : Bool, x : () uses e -> a, y : () uses h -> a) \
                uses e : Pair<a, () uses e, h -> a>"
               "fun stage(flag, x, y) = let now = x() chosen = if flag then y \
                else x in Pair(now, fn () -> chosen())\n\
                main = 0");
          test_case "a local function is generic in its own callback" `Quick
            (has_signature "stage"
               "fun stage(f : (a) uses e -> b, g : (c) uses h -> d) uses e : \
                Pair<b, () uses h -> d> where a : Numeric, c : Numeric"
               "fun stage(f, g) = let fun apply(step) = step(1) in \
                Pair(apply(f), fn () -> apply(g))\n\
                main = 0");
          test_case "a capture is not freshened with the local callback" `Quick
            (has_signature "stage"
               "fun stage(f : (a) uses e -> b, g : () uses h -> c) uses e, h : \
                Pair<Pair<b, c>, () uses h -> c> where a : Numeric"
               "fun stage(f, g) = let fun apply(step) = Pair(step(1), g()) in \
                Pair(apply(f), fn () -> g())\n\
                main = 0");
          test_case "a sibling discovers the callback in a capture" `Quick
            (has_signature "outer" "fun outer(f : () uses e -> a) uses e : a"
               "fun outer(f) = let fun get() = f fun use() = get()() in use()\n\
                main = 0");
          test_case "returning a captured callback is not calling it" `Quick
            (pure_locals [ "get" ]
               {|fun outer(f) =
  let
    fun get() = f
    fun use() = get()()
  in
  use
main = 0|});
          test_case "every capture reaching the call must be pure" `Quick
            (pure_locals [ "first" ]
               (clock
              ^ {|fun outer(f, g) : Int =
  let
    fun first() = f()
    fun both() = f() + g()
    fun fixed() = now() + 1
  in
  first() + (handle both() + fixed() with | now() -> 5 end)
main = outer(fn () -> 0, now)|}
               ));
          test_case "one pure use does not specialize a local function" `Quick
            (pure_locals []
               {|fun outer() : Int =
  let fun apply(f) = f(1) + 1 in apply(fn (x) -> x)
main = outer()|});
          test_case "a capture first called after a local join" `Quick
            (has_signature "outer"
               "fun outer(f : () uses e -> Int) uses e : Pair<() uses Time, e \
                -> Int, () uses Dice, e -> Int>"
               (clock_and_dice
              ^ "fun outer(f) = let fun pick(x) = if True then f else x n = \
                 f() in Pair(pick(now), pick(roll))\n\
                 main = 0"));
          test_case "a capture first called before a local join" `Quick
            (has_signature "outer"
               "fun outer(f : () uses e -> Int) uses e : Pair<() uses Time, e \
                -> Int, () uses Dice, e -> Int>"
               (clock_and_dice
              ^ "fun outer(f) = let n = f() fun pick(x) = if True then f else \
                 x in Pair(pick(now), pick(roll))\n\
                 main = 0"));
          test_case "a field read can start waiting before its owner is known"
            `Quick
            (has_signature "outer"
               "fun outer(f : Box<() uses e -> a>) uses e : a where a : Numeric"
               "type Box<a> = Box(step : a)\n\
                fun outer(f) = let fun get(box) = let n = box.step() t = if \
                True then box else f in n + 1 in get(f)\n\
                main = 0");
          test_case "a delayed read keeps each use of a local parameter apart"
            `Quick
            (has_signature "outer"
               "fun outer(f : Box<() uses e -> Int>) uses Dice, e : Pair<Int, \
                () uses Time, e -> Int>"
               (clock_and_dice
              ^ {|type Box<a> = Box(step : a)
fun outer(f) =
  let
    fun use(box) = let chosen = if True then box else f in chosen.step()
  in
  Pair(use(Box(step = roll)), fn () -> use(Box(step = now)))
main = 0|}
               ));
          test_case "a later call through a field does not run in main" `Quick
            (accepts "Pair<Int, () uses Time -> Int>"
               (clock
              ^ {|type Box<a> = Box(step : a)
fun outer(f) =
  let
    fun use(box) = let n = box.step() joined = if True then box else f in n
    fun later() = use(Box(step = now))
  in
  Pair(use(f), later)
main = outer(Box(step = fn () -> 1))|}
               ));
          test_case "a delayed field read in a local function" `Quick
            (has_signature "later"
               "fun later(box : Box<() uses e -> a>) : () uses e -> a"
               "type Box<a> = Box(step : a)\n\
                fun later(box) = let fun go() = box.step() in go\n\
                main = 0");
          test_case "a whole recursive group before either is generalized"
            `Quick
            (has_signature "go"
               "fun go(f : () uses e -> a, n : b) uses e : a where b : \
                Numeric, b : Eq"
               "fun go(f,n) = step(f,n)\n\
                fun step(f,n) = if n == 0 then f() else go(f,n-1)\n\
                main = 0");
          test_case "a recursive call passes only the unhandled groups" `Quick
            (signatures
               [
                 "effect Time =\n  fun now() : Int\nend";
                 "effect Dice =\n  fun roll() : Int\nend";
                 "fun walk(n : a) uses Dice, Time : Int where a : Numeric, a : \
                  Eq";
                 "fun visit(n : a) uses Dice : Int where a : Numeric, a : Eq";
                 "main : Int";
               ]
               (clock_and_dice
              ^ {|fun walk(n) = if n == 0 then now() else visit(n - 1)
fun visit(n) = if n == 0 then roll() else handle walk(n - 1) with | now() -> 0 end
main = 0|}
               ));
          test_case "a purity promise still checks the whole cycle" `Quick
            (rejects
               ~related:("2:15", "Int", "this signature promises a pure call")
               "3:31: this call needs `Time`"
               (clock
              ^ {|fun walk(n) : Int = if n == 0 then 0 else visit(n - 1)
fun visit(n) = if n == 0 then now() else walk(n - 1)
main = 0|}
               ));
          test_case "the predicate's name is not a purity annotation" `Quick
            (has_signature "test?"
               "fun test?(f : (a) uses e -> Bool) uses e : Bool where a : \
                Numeric"
               "fun test?(f) = f(1)\nmain = 0");
          test_case "a written result constrains an inferred callback" `Quick
            (has_signature "test?"
               "fun test?(f : (a) -> Bool) : Bool where a : Numeric"
               "fun test?(f) : Bool = f(1)\nmain = 0");
          test_case "an open allowance alone leaves a value ambiguous" `Quick
            (rejects
               "2:1: Midnite can't tell which effects to allow for the \
                callback in `go`"
               "fun invoke(step) = step(1) + 1\n\
                go = invoke\n\
                main = go(fn (n) -> n)");
          test_case
            "the example fixes the callback without dropping a required group"
            `Quick
            (hints
               "try `saved : (() -> Int) uses Time -> Int = run`, or use `fun` \
                if the effects should vary from call to call"
               (clock ^ "fun run(f) = f() + now()\nsaved = run\nmain = 0"));
          test_case "the suggested type works" `Quick
            (accepts "Int"
               (clock
              ^ "fun run(f) = f() + now()\n\
                 saved : (() -> Int) uses Time -> Int = run\n\
                 main = 0"));
          test_case "choosing an ordinary type also keeps the effects" `Quick
            (hints
               "try `stored : (Int) uses Time -> Pair<Int, Int> = perform`, or \
                use `fun` to allow different types at each call"
               (clock
              ^ "fun perform(x) = Pair(x, now())\nstored = perform\nmain = 0"));
          test_case "no example when the effects conflict" `Quick
            (hints "add a type annotation to this definition"
               (clock ^ "values = Pair([], now())\nmain = 0"));
          test_case "one specialization is a value" `Quick
            (accepts "Int"
               "fun invoke(step) = step(1) + 1\n\
                go : ((Int) -> Int) -> Int = invoke\n\
                main = go(fn (n) -> n)");
        ] );
      ( "signatures",
        [
          test_case "are written the way annotations are" `Quick
            (signatures
               [
                 "fun identity(x : a) : a";
                 "fun compose(f : (a) uses e -> b, g : (c) uses e -> a) : (c) \
                  uses e -> b";
                 "fun twice(f : (a) uses e -> a, x : a) uses e : a";
                 "fun apply(f : (a) -> b, x : a) : b";
                 "main : Int";
               ]
               example);
          test_case "come in source order, values included" `Quick
            (signatures
               [
                 "main : Float";
                 "fun half(x : a) : Float where a : Numeric";
                 "limit : Float";
               ]
               "main = half(limit)\nfun half(x) = x /. 2.0\nlimit : Float = 3.0");
          test_case "keep the names of type variables" `Quick
            (signatures
               [ "fun first(x : left, y : a) : left"; "main : Int" ]
               "fun first(x : left, y) = x\nmain = first(1, True)");
          test_case "a function without parameters" `Quick
            (signatures
               [ "fun one() : a where a : Numeric"; "main : Int" ]
               "fun one() = 1\nmain = one()");
          test_case "types are printed as they are declared" `Quick
            (signatures
               [
                 "type Slot<a> =\n\
                 \  | Full(a)\n\
                 \  | Empty\n\
                  # derives Eq where a : Eq";
                 "type Handler = Handler((Int) -> Int, Bool)";
                 "main : Slot<Int>";
               ]
               "type Slot<a>\n\
               \  = Full(a)\n\
               \  | Empty\n\
                type Handler = Handler((Int) -> Int, Bool)\n\
                main = Full(1)");
          test_case "types come in source order with everything else" `Quick
            (signatures
               [
                 "main : Colour";
                 "type Colour =\n  | Red\n  | Green\n# derives Eq";
                 "fun pick() : Colour";
                 "type Marker = Marker\n# derives Eq";
               ]
               "main = pick()\n\
                type Colour = Red | Green\n\
                fun pick() = Red\n\
                type Marker = Marker");
          test_case "a declared type in a signature" `Quick
            (signatures
               [
                 "type Both<a, b> = Both(a, b)\n\
                  # derives Eq where a : Eq, b : Eq";
                 "fun swap(p : Both<a, b>) : Both<b, a>";
                 "main : Both<Rational, Int>";
               ]
               (pair_type
              ^ "fun swap(p) = match p with | Both(x, y) -> Both(y, x) end\n\
                 main = swap(Both(1, 2.5))"));
          test_case "a value that holds a function" `Quick
            (signatures
               [
                 "fun inc(n : a) : a where a : Numeric";
                 "next : (Int) -> Int";
                 "main : Int";
               ]
               "fun inc(n) = n + 1\nnext = inc\nmain = next(1)");
          test_case "can be checked as they are printed" `Quick
            (signatures
               [
                 "fun compose(f : (a) -> b, g : (c) -> a) : (c) -> b";
                 "main : Int";
               ]
               "fun compose(f : (a) -> b, g : (c) -> a) : (c) -> b =\n\
               \  fn (x) -> f(g(x))\n\
                main : Int = 1");
        ] );
      ( "comparing functions",
        [
          test_case "equality" `Quick
            (rejects
               "2:8: this has type `(Int) -> Int`, and `==` can't compare \
                functions"
               (square ^ "main = square == square"));
          test_case "inequality, with the function on the right" `Quick
            (rejects
               "2:13: this has type `(Int) -> Int`, and `/=` can't compare \
                functions"
               (square ^ "main = 1 /= square"));
          test_case "equality of anonymous functions" `Quick
            (rejects
               "1:8: this has type `(Int) -> Int`, and `==` can't compare \
                functions"
               "main = (fn (x : Int) -> x) == (fn (x : Int) -> x)");
          test_case "says to compare what they return" `Quick
            (hints "call the function first if you want to compare its result"
               (square ^ "main = square == square"));
          test_case "ordering" `Quick
            (rejects
               "2:8: `<` needs a type that implements `Comparable`, but this \
                is a function of type `(Int) -> Int`"
               (square ^ "main = square < square"));
          test_case "what functions return can be compared" `Quick
            (accepts "Bool" (square ^ "main = square(2) == square(-2)"));
        ] );
      ( "names and types",
        [
          test_case "annotation that matches" `Quick
            (accepts "Bool" "main : Bool = 1 == 1");
          test_case "annotation that does not match" `Quick
            (rejects
               "1:15: `main` is annotated as a Bool, but its definition is a \
                number"
               "main : Bool = 1");
          test_case "unknown value" `Quick
            (rejects "1:8: there is no value named `x` in scope" "main = x");
          test_case "unknown type" `Quick
            (rejects "1:11: there is no type named `Foo`"
               "fun f(x : Foo) : Int = 1\nmain = 1");
          test_case "unknown constructor" `Quick
            (rejects "1:8: there is no constructor named `Foo`" "main = Foo");
        ] );
      ( "let",
        [
          test_case "bindings see the ones above them" `Quick
            (accepts "Int" "main = let a = 1 b = a + 1 in a + b");
          test_case "binding with an annotation" `Quick
            (accepts "Float" "main = let half : Float = 1.0 /. 2.0 in half");
          test_case "local function can recurse and use its surroundings" `Quick
            (accepts "Int"
               "fun f(base : Int) : Int =\n\
               \  let\n\
               \    fun count(n : Int) : Int = if n == 0 then base else \
                count(n - 1)\n\
               \  in\n\
               \  count(3)\n\
                main = f(1)");
          test_case "sibling blocks can reuse a name" `Quick
            (accepts "Int" "main = (let x = 1 in x) + (let x = 2 in x)");
          test_case "binding used before it is defined" `Quick
            (rejects "1:16: there is no value named `b` in scope"
               "main = let a = b b = 1 in a");
          test_case "binding is not visible outside its block" `Quick
            (rejects "1:27: there is no value named `x` in scope"
               "main = (let x = 1 in x) + x");
        ] );
      ( "no shadowing",
        [
          test_case "two top-level definitions" `Quick
            (rejects "2:1: `a` is already defined" "a = 1\na = 2\nmain = a");
          test_case "function and value with one name" `Quick
            (rejects "2:5: `a` is already defined"
               "a = 1\nfun a() : Int = 2\nmain = 1");
          test_case "repeated parameter" `Quick
            (rejects "1:16: `a` is already defined"
               "fun f(a : Int, a : Int) : Int = a\nmain = 1");
          test_case "parameter named like a top-level value" `Quick
            (rejects "2:7: `x` is already defined"
               "x = 1\nfun f(x : Int) : Int = x\nmain = f(x)");
          test_case "binding named like a parameter" `Quick
            (rejects "1:28: `x` is already defined"
               "fun f(x : Int) : Int = let x = 1 in x\nmain = f(1)");
          test_case "binding named like an outer binding" `Quick
            (rejects "1:25: `x` is already defined"
               "main = let x = 1 in let x = 2 in x");
          test_case "fn parameter named like an enclosing parameter" `Quick
            (rejects "1:29: `x` is already defined"
               "fun f(x : Int) : Int = (fn (x : Int) -> x)(x)\nmain = f(1)");
          test_case "fn parameter named like a top-level value" `Quick
            (rejects "3:18: `y` is already defined"
               (twice ^ "y = 1\nmain = twice(fn (y) -> y, 2)"));
          test_case "unannotated parameter named like a top-level value" `Quick
            (rejects "2:7: `x` is already defined"
               "x = 1\nfun f(x) = x\nmain = f(x)");
          test_case "repeated fn parameter" `Quick
            (rejects "1:22: `a` is already defined"
               "main = (fn (a : Int, a : Int) -> a)(1, 2)");
          test_case "fn parameter named like an enclosing fn parameter" `Quick
            (rejects "2:17: `b` is already defined"
               "fun f(a : Int) : (Int) -> (Int) -> Int =\n\
               \  fn (b) -> fn (b) -> a + b\n\
                main = 1");
          test_case "fn parameter named like a function of the library" `Quick
            (accepts "Int" (twice ^ "main = twice(fn (round) -> round, 2)"));
          test_case "fn parameter named like a function that is imported" `Quick
            (rejects "3:18: `round` is already defined"
               ("import Float exposing (round)\n" ^ twice
              ^ "main = twice(fn (round) -> round, 2)"));
          test_case "sibling fns can reuse a name" `Quick
            (accepts "Int"
               (twice
              ^ "main = twice(fn (x) -> x + 1, 1) + twice(fn (x) -> x * 2, 5)"));
          test_case "says where the other definition is" `Quick
            (related "1:1" "a" "defined here" "a = 1\na = 2\nmain = a");
          test_case "a top-level name can be in scope before its definition"
            `Quick
            (related "2:1" "count" "defined here"
               "fun process(count) = count + 1\ncount = 0\nmain = 0");
          test_case "a related pattern still includes its parentheses" `Quick
            (related "1:34" "(n)" "defined here"
               "main = match Some(1) with | Some((n)) -> let n = 1 in n | _ -> \
                0 end");
          test_case "the parameter hidden by a local definition" `Quick
            (related "1:20" "count" "defined here"
               "fun process(items, count) =\n\
               \  let count = List.length(items) in count\n\
                main = 0");
        ] );
      ( "top-level values",
        [
          test_case "are ordered by what they need" `Quick
            test_initialization_order;
          test_case "functions may be mutually recursive" `Quick
            (accepts "Int" "fun f() : Int = g()\nfun g() : Int = f()\nmain = 1");
          test_case "value defined with itself" `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = a + 1\nmain = a");
          test_case "value defined with itself through a function" `Quick
            (rejects "1:1: the value `a` is defined in terms of itself"
               "a = f()\nfun f() : Int = a\nmain = a");
          test_case "values defined with each other" `Quick
            (rejects
               "1:1: these values are defined in terms of each other: `a`, `b`"
               "a = b\nb = a\nmain = a");
          test_case "a value used inside an fn comes first" `Quick
            (orders
               [ "flag"; "base"; "step"; "main" ]
               "main = step(1)\n\
                step = if flag then fn (x : Int) -> x + base else fn (x : Int) \
                -> x\n\
                flag = True\n\
                base = 7");
          test_case "a value used by a function that is only passed comes first"
            `Quick
            (orders
               [ "base"; "total"; "main" ]
               "total = force(get)\n\
                fun force(f : () -> Int) : Int = f()\n\
                fun get() : Int = base\n\
                main = total\n\
                base = 7");
          test_case "a value used by a returned fn comes first" `Quick
            (orders
               [ "late"; "add_one"; "main" ]
               "add_one = make(1)\n\
                fun make(n : Int) : (Int) -> Int = fn (x) -> x + n + late\n\
                main = add_one(1)\n\
                late = 100");
          test_case "value that uses itself inside an fn" `Quick
            (rejects "2:1: the value `count` is defined in terms of itself"
               "fun keep(f : (Int) -> Int) : (Int) -> Int = f\n\
                count = keep(fn (n : Int) -> if n <= 0 then 0 else count(n - 1))\n\
                main = count(3)");
          test_case "value that uses itself inside an fn is pointed to fun"
            `Quick
            (hints
               "`count` is used inside an `fn`, and that counts as using it \
                straight away; a function that calls itself is declared with \
                `fun`"
               "fun keep(f : (Int) -> Int) : (Int) -> Int = f\n\
                count = keep(fn (n : Int) -> if n <= 0 then 0 else count(n - 1))\n\
                main = count(3)");
          test_case "value that uses itself through a function keeps its hint"
            `Quick
            (hints
               "computing `a` would need `a` itself, either directly or \
                through a function it uses"
               "a = f()\nfun f() : Int = a\nmain = a");
          test_case "values that use each other inside an fn" `Quick
            (rejects
               "1:1: these values are defined in terms of each other: `a`, `b`"
               "a = b(1)\n\
                b = if True then fn (n : Int) -> a + n else fn (n : Int) -> n\n\
                main = a");
        ] );
      ( "type declarations",
        [
          test_case "a type and its constructors" `Quick
            (accepts "Shape" (shape_type ^ "main = Circle(1.0)"));
          test_case "a constructor can have the name of its type" `Quick
            (accepts "Meters" "type Meters = Meters(Float)\nmain = Meters(1.5)");
          test_case "a constructor without data named after its type" `Quick
            (accepts "Marker" "type Marker = Marker\nmain = Marker");
          test_case "a type can be used before it is declared" `Quick
            (accepts "Later" "main : Later = Now\ntype Later = Now");
          test_case "a type that refers to itself" `Quick
            (accepts "Tree<Int>" (tree_type ^ "main = Node(Leaf, 1, Leaf)"));
          test_case "types that refer to each other" `Quick
            (accepts "Expr"
               "type Expr = Number(Int) | Block(Statement)\n\
                type Statement = Print(Expr)\n\
                main = Block(Print(Number(1)))");
          test_case "a type that carries a function" `Quick
            (accepts "Handler"
               (handler_type ^ "main = Handler(fn (x) -> x + 1)"));
          test_case "a parameter used only inside a function type" `Quick
            (accepts "Parser<Int>"
               "type Parser<a> = Parser((Int) -> a)\nmain = Parser(fn (x) -> x)");
          test_case "what the rest of the compiler sees" `Quick
            test_type_declarations;
          test_case "a built-in type cannot be declared" `Quick
            (rejects "1:6: the type `Int` is already defined"
               "type Int = A\nmain = 1");
          test_case "a built-in type is called one" `Quick
            (hints "`Int` is a built-in type" "type Int = A\nmain = 1");
          test_case "Bool cannot be declared" `Quick
            (rejects "1:6: the type `Bool` is already defined"
               "type Bool = Yes | No\nmain = 1");
          test_case "Bool is called built in" `Quick
            (hints "`Bool` is a built-in type" "type Bool = Yes | No\nmain = 1");
          test_case "a type declared twice" `Quick
            (rejects "2:6: the type `A` is already defined"
               "type A = A1\ntype A = A2\nmain = 1");
          test_case "a type declared twice is told where" `Quick
            (related "1:6" "A" "defined here"
               "type A = A1\ntype A = A2\nmain = 1");
          test_case "a parameter that spells a type" `Quick
            (rejects "1:11: the parameter `int` spells a type in lowercase"
               "type Slot<int> = Full(int) | Empty\nmain = 1");
          test_case "a parameter that spells a type gets another name" `Quick
            (hints
               "a parameter of a type is a type variable, and `int` is too \
                easily taken for `Int`; give it another name, such as `a`"
               "type Slot<int> = Full(int) | Empty\nmain = 1");
          test_case "a parameter that spells a declared type" `Quick
            (rejects "1:11: the parameter `shape` spells a type in lowercase"
               ("type Slot<shape> = Full(shape) | Empty\n" ^ shape_type
              ^ "main = 1"));
          test_case "a parameter listed twice" `Quick
            (rejects "1:14: `Both` already has a parameter named `a`"
               "type Both<a, a> = Both(a, a)\nmain = 1");
          test_case "a type variable that is not a parameter" `Quick
            (rejects "1:18: there is no type variable named `a` in scope"
               "type Slot = Full(a) | Empty\nmain = 1");
          test_case "a type variable that is not a parameter gets one" `Quick
            (hints
               "the type variables of a `type` are its parameters; to add this \
                one, write `type Slot<a> = …`"
               "type Slot = Full(a) | Empty\nmain = 1");
          test_case "a second type variable is added to the first" `Quick
            (hints
               "the type variables of a `type` are its parameters; to add this \
                one, write `type Both<a, b> = …`"
               "type Both<a> = Both(a, b)\nmain = 1");
          test_case "a type variable inside a function type" `Quick
            (rejects "1:25: there is no type variable named `a` in scope"
               "type Wrapper = Wrapper((a) -> Int)\nmain = 1");
          test_case "a parameter that no constructor uses" `Quick
            (rejects
               "1:14: `a` is a parameter of `Phantom`, but no constructor uses \
                it"
               "type Phantom<a> = Phantom(Int)\nmain = 1");
          test_case "a parameter that no constructor uses can go" `Quick
            (hints
               "every parameter of a type has to appear in the data of one of \
                its constructors; remove this one or use it"
               "type Phantom<a> = Phantom(Int)\nmain = 1");
          test_case "a constructor listed twice" `Quick
            (rejects "1:14: the constructor `X` is already defined"
               "type A = X | X\nmain = 1");
          test_case "a constructor listed twice is told so" `Quick
            (related "1:10" "X" "already a constructor of `A`"
               "type A = X | X\nmain = 1");
          test_case "a constructor of two types" `Quick
            (rejects "2:10: the constructor `X` is already defined"
               "type A = X\ntype B = X\nmain = 1");
          test_case "a constructor of two types is told where" `Quick
            (related "1:10" "X" "already a constructor of `A`"
               "type A = X\ntype B = X\nmain = 1");
          test_case "a constructor named True" `Quick
            (rejects "1:10: the constructor `True` is already defined"
               "type A = True\nmain = 1");
          test_case "a constructor named False is told it is built in" `Quick
            (hints "`False` is a constructor of the built-in type `Bool`"
               "type Answer = Unknown | False\nmain = 1");
          test_case "a type on the right of `=`" `Quick
            (rejects
               "1:15: `Float` is a type, so a constructor without data cannot \
                have its name"
               "type Meters = Float\nmain = 1");
          test_case "a type on the right of `=` is not an alias" `Quick
            (hints
               "there are no type aliases; to give `Float` a type of its own, \
                wrap it in a constructor: `type Meters = Meters(Float)`"
               "type Meters = Float\nmain = 1");
          test_case "a declared type on the right of `=`" `Quick
            (rejects
               "2:14: `Shape` is a type, so a constructor without data cannot \
                have its name"
               (shape_type ^ "type Thing = Shape | Other\nmain = 1"));
          test_case "a constructor with data can be named after a type" `Quick
            (accepts "Thing"
               (shape_type
              ^ "type Thing = Shape(Shape)\nmain = Shape(Circle(1.0))"));
          test_case "a list on the right of `=`" `Quick
            (rejects
               "1:14: `List` is a type, so a constructor cannot be written \
                `List(String)`"
               "type Names = List(String)\nmain = 1");
          test_case "a list on the right of `=` is not an alias" `Quick
            (hints
               "it is too easily taken for the type `List<String>`, and there \
                are no type aliases; to give `List<String>` a type of its own, \
                wrap it in a constructor: `type Names = Names(List<String>)`"
               "type Names = List(String)\nmain = 1");
          test_case "a declared type with its arguments on the right of `=`"
            `Quick
            (rejects
               "2:14: `Slot` is a type, so a constructor cannot be written \
                `Slot(Int)`"
               "type Slot<a> = Full(a) | Empty\n\
                type Maybe = Slot(Int)\n\
                main = 1");
          test_case "a type that is declared further down" `Quick
            (rejects
               "1:14: `Slot` is a type, so a constructor cannot be written \
                `Slot(Int)`"
               "type Maybe = Slot(Int)\n\
                type Slot<a> = Full(a) | Empty\n\
                main = 1");
          test_case "a type of the standard library with its arguments" `Quick
            (rejects
               "1:14: `Option` is a type, so a constructor cannot be written \
                `Option(Int)`"
               "type Maybe = Option(Int)\nmain = 1");
          test_case "a type with its arguments among other constructors" `Quick
            (rejects
               "1:27: `List` is a type, so a constructor cannot be written \
                `List(a)`"
               "type Chain<a> = Nothing | List(a)\nmain = 1");
          test_case "the wrapper keeps the parameters of the type" `Quick
            (hints
               "it is too easily taken for the type `List<a>`, and there are \
                no type aliases; to give `List<a>` a type of its own, wrap it \
                in a constructor: `type Chain<a> = Chain(List<a>)`"
               "type Chain<a> = Nothing | List(a)\nmain = 1");
          test_case "a type with several arguments on the right of `=`" `Quick
            (rejects
               "2:14: `Both` is a type, so a constructor cannot be written \
                `Both(Int, Float)`"
               "type Both<a, b> = Two(a, b)\n\
                type Point = Both(Int, Float)\n\
                main = 1");
          test_case "a constructor that carries more than the type takes" `Quick
            (accepts "Pile" "type Pile = List(Int, Int)\nmain = List(1, 2)");
          test_case "a constructor with the name and the data of its own type"
            `Quick
            (accepts "Both<Int, Int>"
               "type Both<a, b> = Both(a, b)\nmain = Both(1, 2)");
          test_case "an unknown type in the data of a constructor" `Quick
            (rejects "1:24: there is no type named `Missing`"
               "type Wrapper = Wrapper(Missing)\nmain = 1");
          test_case "an unknown type is told how types come about" `Quick
            (hints
               "the built-in types are `Int`, `Rational`, `Float`, `Bool`, \
                `String`, `Char`, `Bytes` and `List`; any other type is \
                declared with `type`"
               "type Wrapper = Wrapper(Missing)\nmain = 1");
          test_case "a constructor where a type belongs" `Quick
            (rejects "2:24: there is no type named `Circle`"
               (shape_type ^ "type Wrapper = Wrapper(Circle)\nmain = 1"));
          test_case "a constructor where a type belongs is told its type" `Quick
            (hints
               "`Circle` is a constructor, not a type; the type it belongs to \
                is `Shape`"
               (shape_type ^ "fun f(x : Circle) = 1\nmain = 1"));
          test_case "a lowercase type in the data of a constructor" `Quick
            (rejects "1:27: expected a type, but found the name `int`"
               "type Wrapper<a> = Wrapper(int)\nmain = 1");
        ] );
      ( "type arguments",
        [
          test_case "in an annotation" `Quick
            (accepts "Option<Int>" "main : Option<Int> = None");
          test_case "with a type variable, in a signature" `Quick
            (has_type "size" "(Tree<a>) -> Int"
               (tree_type ^ "fun size(tree : Tree<a>) : Int = 0\nmain = 1"));
          test_case "nested" `Quick
            (accepts "Option<Option<Float>>"
               "main : Option<Option<Float>> = Some(None)");
          test_case "none where some are needed" `Quick
            (rejects
               "1:11: `Option` takes 1 type argument, but none is given here"
               "fun f(x : Option) = 1\nmain = 1");
          test_case "none where some are needed gets an example" `Quick
            (hints
               "say what it holds, as in `Option<Int>`; in the signature of a \
                `fun` a type variable will do, as in `Option<a>`"
               "fun f(x : Option) = 1\nmain = 1");
          test_case "none where some are needed, in a type declaration" `Quick
            (hints
               "say what it holds, as in `Option<Int>`; a parameter of the \
                type will do as well, as in `Option<a>`"
               "type Wrapper = Wrapper(Option)\nmain = 1");
          test_case "none where two are needed" `Quick
            (rejects
               "2:5: `Both` takes 2 type arguments, but none is given here"
               (pair_type ^ "x : Both = Both(1, 2)\nmain = 1"));
          test_case "none where two are needed gets an example" `Quick
            (hints
               "say what it holds, as in `Both<Int, Int>`; in the signature of \
                a `fun` a type variable will do, as in `Both<a, b>`"
               (pair_type ^ "x : Both = Both(1, 2)\nmain = 1"));
          test_case "too many" `Quick
            (rejects "1:11: `Option` takes 1 type argument, but this gives it 2"
               "fun f(x : Option<Int, Float>) = 1\nmain = 1");
          test_case "too few" `Quick
            (rejects "2:24: `Both` takes 2 type arguments, but this gives it 1"
               (pair_type ^ "type Wrapper = Wrapper(Both<Int>)\nmain = 1"));
          test_case "for a type that takes none" `Quick
            (rejects "1:11: `Int` takes no type arguments, but this gives it 1"
               "fun f(x : Int<Float>) = 1\nmain = 1");
          test_case "for a declared type that takes none" `Quick
            (rejects "2:5: `Shape` takes no type arguments, but this gives it 2"
               (shape_type ^ "x : Shape<Int, Int> = Circle(1.0)\nmain = 1"));
          test_case "for a type that takes none can go" `Quick
            (hints "write `Int` on its own"
               "fun f(x : Int<Float>) = 1\nmain = 1");
          test_case "an unknown type with arguments" `Quick
            (rejects "1:5: there is no type named `Maybe`"
               "x : Maybe<Int> = 1\nmain = 1");
          test_case "a wrong type argument" `Quick
            (rejects
               "1:19: `x` is annotated as an Option<Int>, but its definition \
                is an Option<Rational>"
               "x : Option<Int> = Some(1.5)\nmain = 1");
        ] );
      ( "constructors",
        [
          test_case "with data" `Quick
            (accepts "Shape" (shape_type ^ "main = Rectangle(2.0, 3.5)"));
          test_case "of a type with a parameter" `Quick
            (accepts "Option<Int>" "main = Some(1)");
          test_case "of a type with two parameters" `Quick
            (accepts "Both<Int, Rational>" (pair_type ^ "main = Both(1, 2.5)"));
          test_case "nested" `Quick
            (accepts "Option<Option<Shape>>"
               (shape_type ^ "main = Some(Some(Circle(1.0)))"));
          test_case "without data, with its type stated" `Quick
            (accepts "Option<Int>" "main : Option<Int> = None");
          test_case "without data, settled by another constructor" `Quick
            (accepts "Tree<Int>" (tree_type ^ "main = Node(Leaf, 1, Leaf)"));
          test_case "make a function generic" `Quick
            (has_type "wrap" "(a) -> Option<a>"
               "fun wrap(x) = Some(x)\nmain = 1");
          test_case "are used at more than one type" `Quick
            (accepts "Both<Option<Int>, Option<Rational>>"
               (pair_type ^ "main = Both(Some(1), Some(1.5))"));
          test_case "without data are used at more than one type" `Quick
            (accepts "Both<Option<Int>, Option<Float>>"
               (pair_type
              ^ "main : Both<Option<Int>, Option<Float>> = Both(None, None)"));
          test_case "are functions" `Quick
            (accepts "Option<Int>" (apply ^ "main = apply(Some, 1)"));
          test_case "are functions of every argument" `Quick
            (has_type "make" "(Float, Float) -> Shape"
               (shape_type
              ^ "make : (Float, Float) -> Shape = Rectangle\nmain = 1"));
          test_case "a value that is a constructor without data is not generic"
            `Quick
            (rejects "1:1: `empty` needs a type for `a` in `Option<a>`"
               "empty = None\nmain = 1");
          test_case "a value that is a constructor without data is annotated"
            `Quick
            (hints "try `empty : Option<Int> = None`" "empty = None\nmain = 1");
          test_case "several types that nothing settles" `Quick
            (rejects
               "2:1: `both` needs types for `a` and `b` in `Both<Option<a>, \
                Option<b>>`"
               (pair_type ^ "both = Both(None, None)\nmain = 1"));
          test_case "main that nothing settles" `Quick
            (rejects "1:1: `main` needs a type for `a` in `Option<a>`"
               "main = None");
          test_case "main cannot be a constructor that takes data" `Quick
            (rejects "1:1: `main` must be a value, not a function" "main = Some");
          test_case "a wrong argument" `Quick
            (rejects
               "2:15: argument 1 of `Circle` must be a Float, but this is an \
                Int"
               (shape_type ^ "main = Circle(n)\nn = 1"));
          test_case "the field type selects the literal type" `Quick
            (accepts "Shape" (shape_type ^ "main = Circle(1)"));
          test_case "arguments that disagree" `Quick
            (rejects
               "2:22: argument 3 of `Node` must be a Tree<Int>, but this is a \
                Tree<Float>"
               (tree_type
              ^ "main = Node(Leaf, i, Node(Leaf, f, Leaf))\n\
                 i = 1\n\
                 f : Float = 2.0"));
          test_case "too many arguments" `Quick
            (rejects "2:8: `Circle` takes 1 argument, but this call passes 2"
               (shape_type ^ "main = Circle(1.0, 2.0)"));
          test_case "too few arguments" `Quick
            (rejects
               "2:8: `Rectangle` takes 2 arguments, but this call passes 1"
               (shape_type ^ "main = Rectangle(1.0)"));
          test_case "arguments for a constructor without data" `Quick
            (rejects
               "1:8: `None` is a constructor without data, so it takes no \
                arguments"
               "main = None(1)");
          test_case "arguments for a constructor without data can go" `Quick
            (hints "write `None`" "main = None(1)");
          test_case "arguments for True" `Quick
            (rejects
               "1:8: `True` is a constructor without data, so it takes no \
                arguments"
               "main = True(1)");
          test_case "a constructor that was not given its arguments" `Quick
            (rejects
               "2:8: `+` needs a number, but this is a function of type \
                `(Float) -> Shape`"
               (shape_type ^ "main = Circle + 1"));
          test_case "a constructor that was not given its arguments is told so"
            `Quick
            (hints
               "`Circle` is a constructor that takes 1 argument, so on its own \
                it is a function; write `Circle(…)` to build a value"
               (shape_type ^ "main = Circle + 1"));
          test_case "a constructor of two arguments that was given none" `Quick
            (hints
               "`Rectangle` is a constructor that takes 2 arguments, so on its \
                own it is a function; write `Rectangle(…)` to build a value"
               (shape_type ^ "x : Shape = Rectangle\nmain = 1"));
          test_case
            "a constructor passed as the wrong function gets no such hint"
            `Quick
            (has_no_hint
               (shape_type
              ^ "fun apply(f : (Float) -> Shape, x : Float) : Shape = f(x)\n\
                 main = apply(Rectangle, 1.0)"));
          test_case "a declared type where another is expected" `Quick
            (rejects
               "3:10: argument 1 of `f` must be a Shape, but this is an \
                Option<Int>"
               (shape_type ^ "fun f(x : Shape) : Int = 1\nmain = f(Some(1))"));
          test_case "a declared type where a Bool is expected" `Quick
            (rejects
               "1:11: the condition of an `if` must be a Bool, but this is an \
                Option<a>"
               "main = if None then 1 else 2");
          test_case "an unknown constructor" `Quick
            (rejects "1:8: there is no constructor named `Triangle`"
               "main = Triangle(1.0)");
          test_case "an unknown constructor without arguments" `Quick
            (rejects "1:8: there is no constructor named `Triangle`"
               "main = Triangle");
          test_case "an unknown constructor is told where they come from" `Quick
            (hints
               "a constructor is declared by a `type`, as in `type Shape = \
                Circle(Float)`; `True` and `False` are built in"
               "main = Triangle(1.0)");
          test_case "an unknown constructor where a type is expected" `Quick
            (hints "the constructors of `Shape` are `Circle` and `Rectangle`"
               (shape_type ^ "x : Shape = Triangle(1.0)\nmain = 1"));
          test_case "an unknown constructor as an argument" `Quick
            (hints "the constructors of `Shape` are `Circle` and `Rectangle`"
               (shape_type
              ^ "fun area(s : Shape) : Int = 1\nmain = area(Triangle)"));
          test_case "an unknown constructor of a type with one" `Quick
            (hints "the constructor of `Meters` is `Meters`"
               "type Meters = Meters(Float)\nx : Meters = Metres(1.0)\nmain = 1");
          test_case "an unknown constructor of a type with three" `Quick
            (hints "the constructors of `Colour` are `Red`, `Green` and `Blue`"
               "type Colour = Red | Green | Blue\nx : Colour = Yellow\nmain = 1");
          test_case "a type used as a constructor" `Quick
            (rejects "2:8: there is no constructor named `Shape`"
               (shape_type ^ "main = Shape(1.0)"));
          test_case "a type used as a constructor is told its constructors"
            `Quick
            (hints
               "`Shape` is a type, not a constructor; the constructors of \
                `Shape` are `Circle` and `Rectangle`"
               (shape_type ^ "main = Shape(1.0)"));
          test_case "a built-in type used as a constructor" `Quick
            (hints "`Int` is a type, not a constructor" "main = Int");
        ] );
      ( "named data",
        [
          test_case "a value by name" `Quick
            (accepts "Point" (point_type ^ "main = Point(x = 0.0, y = 1.5)"));
          test_case "one constructor of several" `Quick
            (accepts "Shape"
               (named_shape_type ^ "main = Rectangle(width = 2.0, height = 3.5)"));
          test_case "a name on its own is the field of that name" `Quick
            (has_type "at" "(Float, Float) -> Point"
               (point_type ^ "fun at(x, y) = Point(x, y)\nmain = 1"));
          test_case "a name on its own beside a name with a value" `Quick
            (has_type "along" "(Float) -> Point"
               (point_type ^ "fun along(x) = Point(x, y = 0.0)\nmain = 1"));
          test_case "a field of a type with a parameter" `Quick
            (accepts "Box<Int>"
               ("type Box<a> = Box(value : a, count : Int)\n"
              ^ "main = Box(value = 1, count = 2)"));
          test_case "a field settles the type of a parameter" `Quick
            (has_type "wrap" "(a) -> Box<a>"
               ("type Box<a> = Box(value : a)\n"
              ^ "fun wrap(it) = Box(value = it)\nmain = 1"));
          test_case "named data in one constructor and not in the other" `Quick
            (accepts "List<Shape>"
               ("type Shape = Circle(radius : Float) | Square(Float)\n"
              ^ "main = [Circle(radius = 1.0), Square(2.0)]"));
          test_case "two constructors can use the same name" `Quick
            (accepts "List<Shape>"
               ("type Shape = Circle(size : Float) | Square(size : Float)\n"
              ^ "main = [Circle(size = 1.0), Square(size = 2.0)]"));
          test_case "two types can use the same name" `Quick
            (accepts "Company"
               ("type User = User(name : String)\n"
              ^ "type Company = Company(name : String)\n"
              ^ "main = Company(name = \"Acme\")"));
          test_case "a field takes no name from the file" `Quick
            (accepts "Point"
               (point_type ^ "x : Float = 1.0\nmain = Point(x, y = x)"));
          test_case "passed as a value, the constructor goes by position" `Quick
            (accepts "Point"
               (point_type ^ apply
              ^ "main = apply(fn (make) -> make(1.0, 2.0), Point)"));
          test_case "the constructor is a function of its data" `Quick
            (has_type "make" "(Float, Float) -> Point"
               (point_type ^ "make : (Float, Float) -> Point = Point\nmain = 1"));
          test_case "is compared like any value of a declared type" `Quick
            (accepts "Bool"
               (point_type
              ^ "main = Point(x = 0.0, y = 0.0) == Point(x = 0.0, y = 0.0)"));
          test_case "is printed with its names" `Quick
            (signatures
               [
                 "type Point = Point(x : Float, y : Float)\n# derives Eq";
                 "type Shape =\n\
                 \  | Circle(radius : Float)\n\
                 \  | Square(Float)\n\
                 \  | Dot\n\
                  # derives Eq";
                 "type Box<a> = Box(value : a, show : (a) -> String)\n\
                  # invariant: a";
                 "main : Int";
               ]
               (point_type
              ^ "type Shape = Circle(radius : Float) | Square(Float) | Dot\n"
              ^ "type Box<a> = Box(value : a, show : (a) -> String)\n"
              ^ "main = 1"));
          test_case "a pattern by name" `Quick
            (has_type "area" "(Shape) -> Float"
               (named_shape_type
              ^ "fun area(shape) = match shape with\n\
                \  | Circle(radius = r) -> 3.0 * r * r\n\
                \  | Rectangle(width = w, height = h) -> w * h\n\
                \  end\n\
                 main = 1"));
          test_case "a field on its own gives its value that name" `Quick
            (has_type "area" "(Shape) -> Float"
               (named_shape_type
              ^ "fun area(shape) = match shape with\n\
                \  | Circle(radius) -> 3.0 * radius * radius\n\
                \  | Rectangle(width, height) -> width * height\n\
                \  end\n\
                 main = 1"));
          test_case "a field that is not used" `Quick
            (has_type "width_of" "(Shape) -> Float"
               (named_shape_type
              ^ "fun width_of(shape) = match shape with\n\
                \  | Circle(_) -> 0.0\n\
                \  | Rectangle(width, _) -> width\n\
                \  end\n\
                 main = 1"));
          test_case "a pattern inside a field" `Quick
            (has_type "first_x" "(Line) -> Float"
               (point_type ^ "type Line = Line(from : Point, to : Point)\n"
              ^ "fun first_x(line) = match line with\n\
                \  | Line(from = Point(x, _), to = _) -> x\n\
                \  end\n\
                 main = 1"));
          test_case "a literal in a field" `Quick
            (has_type "admin?" "(User) -> Bool"
               ("type User = User(name : String, level : Int)\n"
              ^ "fun admin?(user) = match user with\n\
                \  | User(name = \"root\", _) -> True\n\
                \  | User(_, level = 0) -> True\n\
                \  | _ -> False\n\
                \  end\n\
                 main = 1"));
          test_case "a `match` on named data covers every case" `Quick
            (rejects
               "2:19: this `match` does not cover every case: nothing matches \
                `Rectangle(_, _)`"
               (named_shape_type
              ^ "fun area(shape) = match shape with | Circle(radius) -> radius \
                 end\n\
                 main = 1"));
          test_case "a branch that a field makes unreachable" `Quick
            (rejects "2:54: this branch can never be chosen"
               (point_type
              ^ "fun f(point) = match point with | Point(x, _) -> x | Point(x \
                 = a, y = b) -> a end\n\
                 main = 1"));
          test_case "data without its names" `Quick
            (rejects "2:14: the data of `Point` is given by name"
               (point_type ^ "main = Point(0.0, 0.0)"));
          test_case "data without its names is told what to write" `Quick
            (hints "write `Point(x = …, y = …)`"
               (point_type ^ "main = Point(0.0, 0.0)"));
          test_case "a name on its own that is not a field" `Quick
            (rejects "2:22: the data of `Point` is given by name"
               (point_type ^ "fun at(a, b) = Point(a, b)\nmain = 1"));
          test_case "names out of order" `Quick
            (rejects
               "2:23: the fields of `Point` are written in the order that the \
                type declares them"
               (point_type ^ "main = Point(y = 0.0, x = 1.0)"));
          test_case "names out of order are told the order" `Quick
            (hints "write `Point(x = …, y = …)`"
               (point_type ^ "main = Point(y = 0.0, x = 1.0)"));
          test_case "two names on their own do not change places" `Quick
            (rejects
               "2:25: the fields of `Point` are written in the order that the \
                type declares them"
               (point_type ^ "fun at(x, y) = Point(y, x)\nmain = 1"));
          test_case "a field that is left out" `Quick
            (rejects "2:8: this leaves out the field `y` of `Point`"
               (point_type ^ "main = Point(x = 0.0)"));
          test_case "the first field left out" `Quick
            (rejects "2:8: this leaves out the field `x` of `Point`"
               (point_type ^ "main = Point(y = 0.0)"));
          test_case "every field left out" `Quick
            (rejects "2:8: this leaves out the fields `x` and `y` of `Point`"
               (point_type ^ "main = Point()"));
          test_case "a field that is left out is told that all are needed"
            `Quick
            (hints
               "a value is built with every field: write `Point(x = …, y = …)`"
               (point_type ^ "main = Point(x = 0.0)"));
          test_case "a field that the constructor does not have" `Quick
            (rejects "2:32: `Point` has no field named `z`"
               (point_type ^ "main = Point(x = 0.0, y = 1.0, z = 2.0)"));
          test_case "a field that the constructor does not have gets the list"
            `Quick
            (hints "its fields are `x` and `y`"
               (point_type ^ "main = Point(x = 0.0, y = 1.0, z = 2.0)"));
          test_case "a field of another constructor of the type" `Quick
            (rejects "2:15: `Circle` has no field named `width`"
               (named_shape_type ^ "main = Circle(width = 1.0)"));
          test_case "a constructor with one field names it" `Quick
            (hints "its only field is `radius`"
               (named_shape_type ^ "main = Circle(width = 1.0)"));
          test_case "a field given twice" `Quick
            (rejects "2:23: `x` is given twice"
               (point_type ^ "main = Point(x = 0.0, x = 1.0)"));
          test_case "a field given twice has no hint" `Quick
            (has_no_hint (point_type ^ "main = Point(x = 0.0, x = 1.0)"));
          test_case "one value too many" `Quick
            (rejects "2:8: `Point` has 2 fields, but this gives 3"
               (point_type ^ "main = Point(x = 0.0, y = 1.0, 2.0)"));
          test_case "a field of the wrong type" `Quick
            (rejects
               "2:27: the field `y` of `Point` must be a Float, but this is an \
                Int"
               (point_type ^ "main = Point(x = 0.0, y = n)\nn = 1"));
          test_case "a field of the wrong type keeps the usual hint" `Quick
            (hints int_to_float_hint
               (point_type ^ "main = Point(x = 0.0, y = n)\nn = 1"));
          test_case "a name on its own of the wrong type" `Quick
            (rejects
               "3:14: the field `x` of `Point` must be a Float, but this is an \
                Int"
               (point_type ^ "x = 1\nmain = Point(x, y = 1.0)"));
          test_case "a name for data that has none" `Quick
            (rejects "1:13: the data of `Some` has no names"
               "main = Some(value = 1)");
          test_case "a name for data that has none is told to drop it" `Quick
            (hints "write the value on its own" "main = Some(value = 1)");
          test_case "a name for the argument of a function" `Quick
            (rejects
               "2:15: the parameter `n` of `double` has no `~`, so its \
                argument is not given by name"
               ("fun double(n) = n * 2\n" ^ "main = double(n = 1)"));
          test_case "a name for the argument of a parameter that is called"
            `Quick
            (rejects "1:16: an argument of a function is not given as `n = …`"
               "fun use(f) = f(n = 1)\nmain = 1");
          test_case "a name for a constructor without data" `Quick
            (rejects
               "1:8: `None` is a constructor without data, so it takes no \
                arguments"
               "main = None(value = 1)");
          test_case "a field twice in a declaration" `Quick
            (rejects "1:31: `Point` already has a field named `x`"
               "type Point = Point(x : Float, x : Float)\nmain = 1");
          test_case "a field twice in a declaration points at the first" `Quick
            (related "1:20" "x" "defined here"
               "type Point = Point(x : Float, x : Float)\nmain = 1");
          test_case "a field of a type that does not exist" `Quick
            (rejects "1:24: there is no type named `Flaot`"
               "type Point = Point(x : Flaot)\nmain = 1");
          test_case "a pattern without the name of its field" `Quick
            (rejects "2:42: the data of `Circle` is matched by name"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Circle(r) -> r | _ -> 0.0 end\n\
                 main = 1"));
          test_case "a pattern without the name of its field gets both ways"
            `Quick
            (hints "write `radius = r`, or `radius` alone to call it that"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Circle(r) -> r | _ -> 0.0 end\n\
                 main = 1"));
          test_case "a literal without the name of its field" `Quick
            (hints {|write `name = "root"`|}
               ("type User = User(name : String, level : Int)\n"
              ^ "fun f(user) = match user with | User(\"root\", _) -> 1 | _ -> \
                 0 end\n\
                 main = 1"));
          test_case "a pattern that leaves a field out" `Quick
            (rejects
               "2:35: this pattern leaves out the field `width` of `Rectangle`"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle(height = h) -> h \
                 | _ -> 0.0 end\n\
                 main = 1"));
          test_case "a pattern that leaves a field out is shown the `_`" `Quick
            (hints
               "write `_` for a field that is not used: `Rectangle(_, height = \
                h)`"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle(height = h) -> h \
                 | _ -> 0.0 end\n\
                 main = 1"));
          test_case "a pattern that leaves the last field out" `Quick
            (hints
               "write `_` for a field that is not used: `Rectangle(width, _)`"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle(width) -> width | \
                 _ -> 0.0 end\n\
                 main = 1"));
          test_case "a pattern with its fields out of order" `Quick
            (rejects
               "2:57: the fields of `Rectangle` are written in the order that \
                the type declares them"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle(height = h, width \
                 = w) -> h | _ -> 0.0 end\n\
                 main = 1"));
          test_case "an underscore takes the place of the next field" `Quick
            (rejects
               "2:48: the fields of `Rectangle` are written in the order that \
                the type declares them"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle(_, width) -> \
                 width | _ -> 0.0 end\n\
                 main = 1"));
          test_case "a pattern for a field that the constructor does not have"
            `Quick
            (rejects "2:42: `Circle` has no field named `size`"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Circle(size = r) -> r | _ \
                 -> 0.0 end\n\
                 main = 1"));
          test_case "a field matched twice" `Quick
            (rejects "2:44: `x` is matched twice"
               (point_type
              ^ "fun f(point) = match point with | Point(x, x = other) -> x end\n\
                 main = 1"));
          test_case "one pattern too many" `Quick
            (rejects "2:35: `Circle` has 1 field, but this pattern has 2"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Circle(_, _) -> 0.0 | _ -> \
                 1.0 end\n\
                 main = 1"));
          test_case "a constructor with named data and no pattern" `Quick
            (hints "write `Rectangle(_, _)` to match whatever it holds"
               (named_shape_type
              ^ "fun f(shape) = match shape with | Rectangle -> 0.0 | _ -> 1.0 \
                 end\n\
                 main = 1"));
          test_case "a name in a pattern for data that has none" `Quick
            (rejects "1:34: the data of `Some` has no names"
               "fun f(it) = match it with | Some(value = v) -> v | None -> 0 end\n\
                main = 1");
          test_case
            "a name in a pattern for data that has none is told to drop it"
            `Quick
            (hints "write the pattern on its own"
               "fun f(it) = match it with | Some(value = v) -> v | None -> 0 end\n\
                main = 1");
          test_case "a field on its own cannot take a name that is in scope"
            `Quick
            (rejects "3:41: `x` is already defined"
               (point_type
              ^ "x = 1.0\n\
                 fun f(point) = match point with | Point(x, y) -> y end\n\
                 main = 1"));
          test_case "a field on its own that is in scope can get another name"
            `Quick
            (hints "give the field's value another name, as in `x = other`"
               (point_type
              ^ "x = 1.0\n\
                 fun f(point) = match point with | Point(x, y) -> y end\n\
                 main = 1"));
          test_case "a field with another name does not clash" `Quick
            (has_type "f" "(Point) -> Float"
               (point_type
              ^ "x : Float = 1.0\n\
                 fun f(point) = match point with | Point(x = other, y) -> \
                 other + y + x end\n\
                 main = 1"));
          test_case "a numeric pattern inside a Float field" `Quick
            (accepts "Int"
               (point_type
              ^ "fun f(point) = match point with | Point(x = 0, _) -> 1 | _ -> \
                 2 end\n\
                 main = 1"));
        ] );
      ( "named data across modules",
        [
          test_case "a constructor that an import lists" `Quick
            (files_have_signatures [ "main : Point" ]
               [
                 geometry_points;
                 ( "main.nite",
                   "import Points exposing (Point(..))\n\
                    main = Point(x = 1.0, y = 2.0)" );
               ]);
          test_case "a constructor with its module in front" `Quick
            (files_have_signatures [ "main : Points.Point" ]
               [
                 geometry_points;
                 ( "main.nite",
                   "import Points\nmain = Points.Point(x = 1.0, y = 2.0)" );
               ]);
          test_case "a pattern with its module in front" `Quick
            (files_have_signatures
               [ "fun x_of(point : Points.Point) : Float"; "main : Float" ]
               [
                 geometry_points;
                 ( "main.nite",
                   "import Points\n\
                    fun x_of(point) = match point with | Points.Point(x, _) -> \
                    x end\n\
                    main = x_of(Points.origin)" );
               ]);
          test_case "a message names the constructor the way the file does"
            `Quick
            (files_reject
               "main.nite:2:8: this leaves out the field `y` of `Points.Point`"
               [
                 geometry_points;
                 ("main.nite", "import Points\nmain = Points.Point(x = 1.0)");
               ]);
          test_case "a hint writes the constructor the way the file does" `Quick
            (files_hint "write `Points.Point(x = …, y = …)`"
               [
                 geometry_points;
                 ("main.nite", "import Points\nmain = Points.Point(1.0, 2.0)");
               ]);
          test_case "a type without its constructor keeps its fields" `Quick
            (files_reject
               "main.nite:2:15: the constructor `Hidden` is private to `Points`"
               [
                 geometry_points;
                 ("main.nite", "import Points\nmain = Points.Hidden(value = 1)");
               ]);
          test_case "the fields are part of what the program prints" `Quick
            (fun () ->
              check (list string) "printed"
                [
                  "Points.Hidden = Hidden as Points.Hidden(value : Int)";
                  "Points.Point = Point as Points.Point(x : Float, y : Float)";
                ]
                (printed
                   [ geometry_points; ("main.nite", "import Points\nmain = 1") ]));
        ] );
      ( "reading a field",
        [
          test_case "of a parameter with an annotation" `Quick
            (has_signature "x_of" "fun x_of(point : Point) : Float"
               (point_type ^ "fun x_of(point : Point) = point.x\nmain = 1"));
          test_case "of a value" `Quick
            (accepts "Float"
               (point_type ^ "origin = Point(x = 0.0, y = 0.5)\nmain = origin.y"));
          test_case "of a value that was just built" `Quick
            (accepts "Float" (point_type ^ "main = Point(x = 1.0, y = 2.0).y"));
          test_case "of what a function returns" `Quick
            (accepts "Float"
               (point_type
              ^ "fun at(x, y) = Point(x, y)\nmain = at(1.0, 2.0).x + 1.0"));
          test_case "of a field" `Quick
            (has_signature "left" "fun left(line : Line) : Float"
               (point_type
              ^ "type Line = Line(start : Point, stop : Point)\n\
                 fun left(line : Line) = line.start.x\n\
                 main = 1"));
          test_case "a field of the type that a parameter stands for" `Quick
            (has_signature "value_of" "fun value_of(box : Box<a>) : a"
               (box_type ^ "fun value_of(box : Box<a>) = box.value\nmain = 1"));
          test_case "a field of a generic type has the type of its value" `Quick
            (accepts "Int"
               (box_type ^ "main = Box(value = 1, label = \"\").value"));
          test_case "a field that holds a function is called" `Quick
            (accepts "Int"
               "type Button = Button(on_click : (Int) -> Int)\n\
                main = Button(on_click = fn (n) -> n + 1).on_click(2)");
          test_case "the type says which of two fields is meant" `Quick
            (has_signature "counts"
               "fun counts(user : User, company : Company) : Int"
               (user_type ^ company_type
              ^ "fun counts(user : User, company : Company) = user.count + \
                 company.count\n\
                 main = 1"));
          test_case "a field takes no name from the file" `Quick
            (has_signature "f" "fun f(x : Point) : Float"
               (point_type
              ^ "y : Float = 1.0\nfun f(x : Point) = x.x + x.y + y\nmain = 1"));
          test_case "in an anonymous function whose parameter is known" `Quick
            (has_signature "names"
               "fun names(users : List<User>) : List<String>"
               (user_type ^ company_type
              ^ "fun names(users : List<User>) = List.map(users, fn (u) -> \
                 u.name)\n\
                 main = 1"));
          test_case "of a local value" `Quick
            (accepts "Float"
               (point_type
              ^ "main =\n\
                \  let\n\
                \    origin = Point(x = 0.0, y = 0.0)\n\
                \  in\n\
                \    origin.x"));
        ] );
      ( "a field that says what its value is",
        [
          test_case "the one type with a field of that name" `Quick
            (has_signature "x_of" "fun x_of(point : Point) : Float"
               (point_type ^ "fun x_of(point) = point.x\nmain = 1"));
          test_case "a name that two types share waits for one that they do not"
            `Quick
            (has_signature "label" "fun label(user : User) : String"
               (user_type ^ company_type
              ^ "fun label(user) = if user.active then user.name else \"\"\n\
                 main = 1"));
          test_case "the read that decides can come last" `Quick
            (has_signature "label" "fun label(user : User) : Bool"
               (user_type ^ company_type
              ^ "fun label(user) = if user.name == \"\" then False else \
                 user.active\n\
                 main = 1"));
          test_case "the type of the field is known from then on" `Quick
            (has_signature "total" "fun total(point : Point) : Float"
               (point_type ^ "fun total(point) = point.x + point.y\nmain = 1"));
          test_case "a generic type" `Quick
            (has_signature "value_of" "fun value_of(box : Box<a>) : a"
               (box_type ^ "fun value_of(box) = box.value\nmain = 1"));
          test_case "a field of a field" `Quick
            (has_signature "left" "fun left(line : Line) : Float"
               (point_type
              ^ "type Line = Line(start : Point, stop : Point)\n\
                 fun left(line) = line.start.x\n\
                 main = 1"));
          test_case "the parameter of an anonymous function" `Quick
            (has_signature "xs_of"
               "fun xs_of(points : List<Point>) : List<Float>"
               (point_type
              ^ "fun xs_of(points) = List.map(points, fn (point) -> point.x)\n\
                 main = 1"));
          test_case "in a value" `Quick
            (accepts "List<Float>"
               (point_type ^ "main = List.map([], fn (point) -> point.x)"));
          test_case "a comparison of two fields" `Quick
            (has_signature "same" "fun same(a : Point, b : Point) : Bool"
               (point_type ^ "fun same(a, b) = a.x == b.x\nmain = 1"));
          test_case "a comparison of a field of any type is a constraint" `Quick
            (has_signature "holds?"
               "fun holds?(box : Box<a>, value : a) : Bool where a : Eq"
               (box_type
              ^ "fun holds?(box, value) = box.value == value\nmain = 1"));
          test_case "an order of a field of any type is a constraint" `Quick
            (has_signature "bigger?"
               "fun bigger?(a : Box<a>, b : Box<a>) : Bool where a : Comparable"
               (box_type ^ "fun bigger?(a, b) = a.value > b.value\nmain = 1"));
          test_case "what the field is used as has to agree" `Quick
            (rejects
               "2:19: the field `x` of `Point` is a Float, but it is used here \
                as an Int"
               (point_type ^ "fun next(point) = point.x div 1\nmain = 1"));
          test_case "a value that turns out to be something else" `Quick
            (rejects "2:41: `it` is a number, not a record"
               (point_type
              ^ "fun f(it) = if it == 1 then 0.0 else it.x\nmain = 1"));
        ] );
      ( "a field whose value the declaration says",
        [
          test_case "a use after the dot" `Quick
            (has_signature "title" "fun title(company : Company) : String"
               (user_type ^ company_type
              ^ "fun describe(company : Company) = \"a company\"\n\
                 fun title(company) = company.name <> describe(company)\n\
                 main = 1"));
          test_case "a use before the dot" `Quick
            (has_signature "title" "fun title(company : Company) : String"
               (user_type ^ company_type
              ^ "fun describe(company : Company) = \"a company\"\n\
                 fun title(company) = describe(company) <> company.name\n\
                 main = 1"));
          test_case "a pattern" `Quick
            (has_signature "name_of" "fun name_of(it : Company) : String"
               (user_type ^ company_type
              ^ "fun name_of(it) = match it with | Company(_, _) -> it.name end\n\
                 main = 1"));
          test_case "an update" `Quick
            (has_signature "shout" "fun shout(it : Company) : Company"
               (user_type ^ company_type
              ^ "fun shout(it) = Company(..it, name = it.name <> \"!\")\n\
                 main = 1"));
          test_case "the other branch of an if" `Quick
            (has_signature "named" "fun named(it : Company) : Company"
               (user_type ^ company_type
              ^ "fun named(it) = if it.name == \"\" then Company(name = \"?\", \
                 count = 0) else it\n\
                 main = 1"));
          test_case "a comparison with a value that is known" `Quick
            (has_signature "f" "fun f(a : User, b : User) : Bool"
               (user_type ^ company_type
              ^ "fun f(a, b) = if b.active then a == b and a.name == \"\" else \
                 False\n\
                 main = 1"));
          test_case "the argument of an anonymous function that is called"
            `Quick
            (accepts "String"
               (user_type ^ company_type
              ^ "main = (fn (it) -> it.name)(Company(name = \"Acme\", count = \
                 1))"));
          test_case "a function of the same group" `Quick
            (has_signature "first"
               "fun first(it : Company, n : a) : String where a : Numeric, a : \
                Eq"
               (user_type ^ company_type
              ^ "fun first(it, n) = if n == 0 then it.name else second(it, n - \
                 1)\n\
                 fun second(it : Company, n) = first(it, n)\n\
                 main = 1"));
        ] );
      ( "a field whose value nothing says",
        [
          test_case "a name that two types share" `Quick
            (rejects
               "3:19: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type ^ "fun name_of(it) = it.name\nmain = 1"));
          test_case "a name that two types share gets the annotation" `Quick
            (hints "give `it` a type in `name_of`, for example `it : Company`"
               (user_type ^ company_type ^ "fun name_of(it) = it.name\nmain = 1"));
          test_case "an annotation settles it" `Quick
            (has_signature "name_of" "fun name_of(it : User) : String"
               (user_type ^ company_type
              ^ "fun name_of(it : User) = it.name\nmain = 1"));
          test_case "how the function is called does not count" `Quick
            (rejects
               "3:19: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type
              ^ "fun name_of(it) = it.name\n\
                 main = name_of(Company(name = \"Acme\", count = 1))"));
          test_case "what the field is used as does not count" `Quick
            (rejects
               "3:17: the `count` field could belong to `Company` or `User`"
               (user_type ^ company_type
              ^ "fun even?(it) = it.count mod 2 == 0\nmain = 1"));
          test_case "each field decides alone" `Quick
            (rejects "4:13: the `x` field could belong to `A` or `C`"
               "type A = A(x : Int, y : Int)\n\
                type B = B(y : Int, z : Int)\n\
                type C = C(x : Int, z : Int)\n\
                fun f(it) = it.x + it.y\n\
                main = 1");
          test_case "a new type can leave an old function without an answer"
            `Quick
            (rejects "4:22: the `active` field could belong to `Flag` or `User`"
               (user_type ^ company_type
              ^ "type Flag = Flag(active : Bool)\n\
                 fun label(user) = if user.active then user.name else \"\"\n\
                 main = 1"));
          test_case "a generic type gets its parameters in the annotation"
            `Quick
            (hints "give `it` a type in `f`, for example `it : Box<Int>`"
               (box_type
              ^ "type Crate = Crate(value : Int)\n\
                 fun f(it) = it.value\n\
                 main = 1"));
          test_case "a name that no type has" `Quick
            (rejects "2:13: no record in scope has a field named `nmae`"
               (user_type ^ "fun f(it) = it.nmae\nmain = 1"));
          test_case "a name that no type has gets a hint" `Quick
            (hints "check the spelling or import the record type with `(..)`"
               (user_type ^ "fun f(it) = it.nmae\nmain = 1"));
          test_case "a type with several constructors has no say" `Quick
            (rejects "2:13: no record in scope has a field named `radius`"
               (named_shape_type ^ "fun f(it) = it.radius\nmain = 1"));
          test_case "a value that is not a name" `Quick
            (rejects
               "3:15: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type ^ "fun f(g, x) = g(x).name\nmain = 1"));
          test_case "a value that is not a name gets a hint" `Quick
            (hints
               "give this value a type in `f`, for example `let item : Company \
                = … in item.name`"
               (user_type ^ company_type ^ "fun f(g, x) = g(x).name\nmain = 1"));
          test_case "a local value" `Quick
            (rejects
               "3:25: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type
              ^ "fun f(a) = let b = a in b.name\nmain = 1"));
        ] );
      ( "a value without that field",
        [
          test_case "a field that the type does not have" `Quick
            (rejects "2:23: `User` has no field named `nmae`"
               (user_type ^ "fun f(it : User) = it.nmae\nmain = 1"));
          test_case "a field that the type does not have gets the ones it has"
            `Quick
            (hints "its fields are `name`, `active` and `count`"
               (user_type ^ "fun f(it : User) = it.nmae\nmain = 1"));
          test_case "a type with one field" `Quick
            (hints "its only field is `code`"
               "type Secret = Secret(code : Int)\n\
                fun f(it : Secret) = it.value\n\
                main = 1");
          test_case "a field that only the other type has" `Quick
            (rejects "3:47: `User` has no field named `owner`"
               (user_type
              ^ "type Company = Company(name : String, owner : User)\n\
                 fun f(it) = if it.active then it.name else it.owner\n\
                 main = 1"));
          test_case "a type with several constructors" `Quick
            (rejects "2:30: `shape` is a Shape, not a record"
               (named_shape_type
              ^ "fun f(shape : Shape) = shape.radius\nmain = 1"));
          test_case "a type with several constructors is sent to match" `Quick
            (hints "use `match` to handle `Circle` and `Rectangle` separately"
               (named_shape_type
              ^ "fun f(shape : Shape) = shape.radius\nmain = 1"));
          test_case "an Option" `Quick
            (hints "use `match` to handle `Some` and `None` separately"
               (point_type ^ "fun f(point : Option<Point>) = point.x\nmain = 1"));
          test_case "a type that does not name its data" `Quick
            (rejects "2:25: `Meters` has no named fields"
               "type Meters = Meters(Float)\n\
                fun f(it : Meters) = it.value\n\
                main = 1");
          test_case "a type that does not name its data gets a hint" `Quick
            (hints
               "use `match` to unpack the value, or name the field in the \
                declaration: `Meters(value : …)`"
               "type Meters = Meters(Float)\n\
                fun f(it : Meters) = it.value\n\
                main = 1");
          test_case "a list, as a language with methods finds its length" `Quick
            (rejects "1:28: `xs` is a List<Int>, not a record"
               "fun f(xs : List<Int>) = xs.length\nmain = 1");
          test_case "a list is told how a function is called" `Quick
            (hints "write `List.length(xs)` or `xs |> List.length()`"
               "fun f(xs : List<Int>) = xs.length\nmain = 1");
          test_case "a number is told how a function is called" `Quick
            (hints "write `Int.to_string(n)` or `n |> Int.to_string()`"
               "fun f(n : Int) = n.to_string\nmain = 1");
          test_case "a short list literal fits in the hint" `Quick
            (hints "write `List.length([1, 2])` or `[1, 2] |> List.length()`"
               "main = [1, 2].length");
          test_case "a longer expression is left out of the hint" `Quick
            (hints "write `List.length(…)` or `… |> List.length()`"
               "main = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10].length");
          test_case "a method that takes a function" `Quick
            (rejects "1:28: `xs` is a List<Int>, not a record"
               "fun f(xs : List<Int>) = xs.map(fn (x) -> x + 1)\nmain = 1");
          test_case "a method is told the arguments that the function takes"
            `Quick
            (hints "write `List.map(xs, …)` or `xs |> List.map(…)`"
               "fun f(xs : List<Int>) = xs.map(fn (x) -> x + 1)\nmain = 1");
          test_case "a method is told the arguments that have a name" `Quick
            (hints
               "write `List.take(xs, ~count = 2)` or `xs |> List.take(~count = \
                2)`"
               "fun f(xs : List<Int>) = xs.take(2)\nmain = 1");
          test_case "an argument passed through a pipe keeps its name" `Quick
            (hints
               "write `List.take(xs, ~count = n)` or `xs |> List.take(~count = \
                n)`"
               "fun f(xs : List<Int>, n : Int) = n |> xs.take()\nmain = 1");
          test_case "a delayed field read still has the arguments" `Quick
            (hints
               "write `List.take(xs, ~count = 2)` or `xs |> List.take(~count = \
                2)`"
               "fun f(xs) = let v = xs.take(2) in Pair(v, List.length(xs))\n\
                main = 1");
          test_case "don't repeat a literal with the wrong type" `Quick
            (hints
               "write `List.take(xs, ~count = …)` or `xs |> List.take(~count = \
                …)`"
               "fun f(xs : List<Int>) = xs.take(\"many\")\nmain = 1");
          test_case "don't copy an argument under a different label" `Quick
            (hints
               "write `List.take(xs, ~count = …)` or `xs |> List.take(~count = \
                …)`"
               "fun f(xs : List<Int>) = xs.take(~other = 2)\nmain = 1");
          test_case "a chain of methods is told the first" `Quick
            (hints "write `List.filter(xs, …)` or `xs |> List.filter(…)`"
               "fun f(xs : List<Int>) =\n\
               \  xs.filter(fn (x) -> x > 1).map(fn (x) -> x + 1)\n\
                main = 1");
          test_case "a method on a value that is not a name" `Quick
            (hints
               {|write `List.join(["a", "b"], ~separator = ", ")` or `["a", "b"] |> List.join(~separator = ", ")`|}
               "main = [\"a\", \"b\"].join(\", \")");
          test_case "List.range takes no positional argument" `Quick
            (has_no_hint "main = [1, 2].range(2)");
          test_case "List.to_string needs characters, not integers" `Quick
            (has_no_hint "main = [1, 2].to_string()");
          test_case "a suggestion can use an empty list" `Quick
            (hints "write `List.to_string([])` or `[] |> List.to_string()`"
               "main = [].to_string()");
          test_case "trying the suggestion doesn't change the reported type"
            `Quick
            (rejects "1:11: this is a List<a>, not a record"
               "main = [].to_string()");
          test_case "a name that is no function of the module" `Quick
            (has_no_hint "fun f(text : String) = text.size\nmain = 1");
          test_case "a String" `Quick
            (rejects "1:29: `text` is a String, not a record"
               "fun f(text : String) = text.size\nmain = 1");
          test_case "a Float, which is what a field of a field can be" `Quick
            (rejects "2:24: this is a Float, not a record"
               (point_type ^ "fun f(p : Point) = p.x.y\nmain = 1"));
          test_case "a function" `Quick
            (rejects
               "1:29: `g` is a function of type `(Int) -> Int`, not a record"
               "fun f(g : (Int) -> Int) = g.x\nmain = 1");
          test_case "a type variable" `Quick
            (rejects
               "1:20: `it` has type `a`, which might not have a `name` field"
               "fun f(it : a) = it.name\nmain = 1");
          test_case "a type variable gets a hint" `Quick
            (hints "replace `a` with a record type that has this field"
               "fun f(it : a) = it.name\nmain = 1");
          test_case "a field that is called like a function" `Quick
            (rejects
               "2:20: this is a Float, not a function, so it cannot be called"
               (point_type ^ "fun f(p : Point) = p.x()\nmain = 1"));
          test_case "a field that is called before its value is known" `Quick
            (rejects
               "2:12: the field `x` of `Point` is a Float, but it is used here \
                as a function of type `() -> a`"
               (point_type ^ "fun f(p) = p.x()\nmain = 1"));
        ] );
      ( "reading a field in a local function",
        [
          test_case "a field of its own parameter" `Quick
            (has_signature "xs_of"
               "fun xs_of(points : List<Point>) : List<Float>"
               (point_type
              ^ "fun xs_of(points) =\n\
                \  let\n\
                \    fun x_of(point) = point.x\n\
                \  in\n\
                \    List.map(points, x_of)\n\
                 main = 1"));
          test_case "its own parameter is settled where it ends" `Quick
            (rejects
               "5:21: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type
              ^ "fun outer(user : User) =\n\
                \  let\n\
                \    fun inner(it) = it.name\n\
                \  in\n\
                \    inner(user)\n\
                 main = 1"));
          test_case "a parameter of the function around it waits for that one"
            `Quick
            (has_signature "title" "fun title(company : Company) : String"
               (user_type ^ company_type
              ^ "fun describe(company : Company) = \"a company\"\n\
                 fun title(company) =\n\
                \  let\n\
                \    fun named(suffix) = company.name <> suffix\n\
                \  in\n\
                \    named(describe(company))\n\
                 main = 1"));
          test_case "a sibling settles an earlier read before its next use"
            `Quick
            (rejects
               "8:5: `+` needs two numbers of the same type, but the left side \
                is an Int and the right side is a Rational or Float"
               {|type Box = Box(value : Int)
fun read(b : Box) = b.value
fun f(box) =
    let
        number = box.value
        fun reveal() = read(box)
    in
    number + 0.5
main = 0|});
          test_case "a parameter of the function around it that nothing settles"
            `Quick
            (rejects
               "5:25: the `name` field could belong to `Company` or `User`"
               (user_type ^ company_type
              ^ "fun title(company) =\n\
                \  let\n\
                \    fun named(suffix) = company.name <> suffix\n\
                \  in\n\
                \    named(\"!\")\n\
                 main = 1"));
          test_case "the annotation belongs in the enclosing function" `Quick
            (hints
               "give `company` a type in `title`, for example `company : \
                Company`"
               (user_type ^ company_type
              ^ "fun title(company) = let fun named(suffix) = company.name <> \
                 suffix in named(\"!\")\n\
                 main = 1"));
          test_case "the local function is still generic in what is its own"
            `Quick
            (has_signature "both"
               "fun both(box : Box<a>) : Both<Both<String, b>, Both<String, \
                String>> where b : Numeric"
               (box_type ^ pair_type
              ^ "fun both(box) =\n\
                \  let\n\
                \    fun beside(other) = Both(box.label, other)\n\
                \  in\n\
                \    Both(beside(1), beside(\"one\"))\n\
                 main = 1"));
          test_case "it is not generic in the type of a field that waits" `Quick
            (rejects
               "7:21: `<>` needs a String on each side, but this is a number"
               (box_type ^ pair_type
              ^ "fun both(box) =\n\
                \  let\n\
                \    fun get() = box.value\n\
                \  in\n\
                \    Both(get() + 1, get() <> \"\")\n\
                 main = 1"));
          test_case "the type of a field that waits is one type" `Quick
            (has_signature "both"
               "fun both(box : Box<a>) : Both<Both<a, b>, Both<a, String>> \
                where b : Numeric"
               (box_type ^ pair_type
              ^ "fun both(box) =\n\
                \  let\n\
                \    fun beside(other) = Both(box.value, other)\n\
                \  in\n\
                \    Both(beside(1), beside(\"one\"))\n\
                 main = 1"));
          test_case "a function that it returns" `Quick
            (has_signature "same_as"
               "fun same_as(box : Box<a>) : (a) -> Bool where a : Eq"
               (box_type
              ^ "fun same_as(box) =\n\
                \  let\n\
                \    fun same(other) = box.value == other\n\
                \  in\n\
                \    same\n\
                 main = 1"));
        ] );
      ( "updating a value",
        [
          test_case "one field" `Quick
            (has_signature "moved"
               "fun moved(point : Point, dx : Float) : Point"
               (point_type
              ^ "fun moved(point, dx) = Point(..point, x = point.x + dx)\n\
                 main = 1"));
          test_case "a name on its own" `Quick
            (has_signature "at_x" "fun at_x(point : Point, x : Float) : Point"
               (point_type ^ "fun at_x(point, x) = Point(..point, x)\nmain = 1"));
          test_case "several fields" `Quick
            (has_signature "reset" "fun reset(user : User) : User"
               (user_type
              ^ "fun reset(user) = User(..user, active = False, count = 0)\n\
                 main = 1"));
          test_case "a value" `Quick
            (accepts "Point"
               (point_type
              ^ "origin = Point(x = 0.0, y = 0.0)\n\
                 main = Point(..origin, y = 1.0)"));
          test_case "the constructor says what the value is" `Quick
            (has_signature "renamed" "fun renamed(it : Company) : Company"
               (user_type ^ company_type
              ^ "fun renamed(it) = Company(..it, name = \"Acme\")\nmain = 1"));
          test_case "a generic type" `Quick
            (has_signature "relabel"
               "fun relabel(box : Box<a>, label : String) : Box<a>"
               (box_type
              ^ "fun relabel(box, label) = Box(..box, label)\nmain = 1"));
          test_case "a field of the type that the value is generic in" `Quick
            (has_signature "put" "fun put(box : Box<a>, value : a) : Box<a>"
               (box_type ^ "fun put(box, value) = Box(..box, value)\nmain = 1"));
          test_case "an update inside an update" `Quick
            (has_signature "flat" "fun flat(line : Line) : Line"
               (point_type
              ^ "type Line = Line(start : Point, stop : Point)\n\
                 fun flat(line) = Line(..line, stop = Point(..line.stop, y = \
                 line.start.y))\n\
                 main = 1"));
          test_case "a value of another type" `Quick
            (rejects
               "3:32: `Company` copies the fields of a Company, but this is a \
                User"
               (user_type ^ company_type
              ^ "fun f(user : User) = Company(..user, name = \"Acme\")\n\
                 main = 1"));
          test_case "a field that the type does not have" `Quick
            (rejects "2:31: `Point` has no field named `z`"
               (point_type ^ "fun f(point) = Point(..point, z = 1.0)\nmain = 1"));
          test_case "a field that the type does not have gets the ones it has"
            `Quick
            (hints "its fields are `x` and `y`"
               (point_type ^ "fun f(point) = Point(..point, z = 1.0)\nmain = 1"));
          test_case "a value of the wrong type for its field" `Quick
            (rejects
               "2:35: the field `x` of `Point` must be a Float, but this is an \
                Int"
               (point_type
              ^ "fun f(point) = Point(..point, x = n)\nn = 1\nmain = 1"));
          test_case "a value of the wrong type gets a hint" `Quick
            (hints int_to_float_hint
               (point_type
              ^ "fun f(point) = Point(..point, x = n)\nn = 1\nmain = 1"));
          test_case "a name on its own of the wrong type" `Quick
            (rejects
               "2:40: the field `x` of `Point` must be a Float, but this is an \
                Int"
               (point_type
              ^ "fun f(point, x : Int) = Point(..point, x)\nmain = 1"));
          test_case "a field without its name" `Quick
            (rejects "2:31: an update names each field that it changes"
               (point_type ^ "fun f(point) = Point(..point, 1.0)\nmain = 1"));
          test_case "a field without its name gets a hint" `Quick
            (hints "write the name of the field in front, as in `x = …`"
               (point_type ^ "fun f(point) = Point(..point, 1.0)\nmain = 1"));
          test_case "fields out of order" `Quick
            (rejects
               "2:40: the fields of `Point` are written in the order that the \
                type declares them"
               (point_type
              ^ "fun f(point) = Point(..point, y = 1.0, x = 2.0)\nmain = 1"));
          test_case "a field given twice" `Quick
            (rejects "2:40: `x` is given twice"
               (point_type
              ^ "fun f(point) = Point(..point, x = 1.0, x = 2.0)\nmain = 1"));
          test_case "every field" `Quick
            (rejects
               "2:16: this gives every field of `Point` a new value, so it \
                copies nothing"
               (point_type
              ^ "fun f(point) = Point(..point, x = 1.0, y = 2.0)\nmain = 1"));
          test_case "every field gets a hint" `Quick
            (hints "write `Point(x = …, y = …)`"
               (point_type
              ^ "fun f(point) = Point(..point, x = 1.0, y = 2.0)\nmain = 1"));
          test_case "a type with several constructors" `Quick
            (rejects "2:16: an update is for a type with one constructor"
               (named_shape_type
              ^ "fun f(shape) = Circle(..shape, radius = 1.0)\nmain = 1"));
          test_case "a type with several constructors is sent to match" `Quick
            (hints
               "`Shape` has 2 constructors, so the value could have been built \
                by another one; take it apart with `match` and build the new \
                one in the branch for `Circle`"
               (named_shape_type
              ^ "fun f(shape) = Circle(..shape, radius = 1.0)\nmain = 1"));
          test_case "a constructor that does not name its data" `Quick
            (rejects
               "2:13: `Meters` does not name its data, so it has no fields to \
                copy"
               "type Meters = Meters(Float)\n\
                fun f(it) = Meters(..it, value = 1.0)\n\
                main = 1");
          test_case "a constructor that does not name its data gets a hint"
            `Quick
            (hints
               "an update copies the fields of a value, each by its name; \
                build this one with every part, or give the data names where \
                the type is declared"
               "type Meters = Meters(Float)\n\
                fun f(it) = Meters(..it, value = 1.0)\n\
                main = 1");
          test_case "a constructor that is not declared" `Quick
            (rejects "1:13: there is no constructor named `Point`"
               "fun f(it) = Point(..it, x = 1.0)\nmain = 1");
          test_case "a field of another type than the value has" `Quick
            (rejects
               "2:47: the field `value` of `Box` must be a String, but this is \
                a number"
               (box_type
              ^ "fun f(box : Box<String>) = Box(..box, value = 1)\nmain = 1"));
          test_case "an update keeps the type of its value" `Quick
            (hints
               "an update keeps the type of the value it copies, and this one \
                is a Box<String>; to give `value` a value of another type, \
                build the new value with every field: `Box(value = …, label = \
                …)`"
               (box_type
              ^ "fun f(box : Box<String>) = Box(..box, value = 1)\nmain = 1"));
          test_case "a field that would hold its old value" `Quick
            (rejects
               "2:33: the field `value` of `Box` must be a value of type `a`, \
                but this is an Option<a>"
               (box_type
              ^ "fun f(box) = Box(..box, value = Some(box.value))\nmain = 1"));
          test_case "a field of one type for every value gets the usual hint"
            `Quick
            (hints "convert this Int with `Int.to_string(…)`"
               (box_type ^ "fun f(box) = Box(..box, label = 1)\nmain = 1"));
        ] );
      ( "fields across modules",
        [
          test_case "a file needs no import list to read a field" `Quick
            (files_have_signatures [ "main : Float" ]
               (with_points "import Points\nmain = Points.origin.x"));
          test_case "a type with its module in front" `Quick
            (files_have_signatures
               [ "fun x_of(point : Points.Point) : Float"; "main : Int" ]
               (with_points
                  "import Points\n\
                   fun x_of(point : Points.Point) = point.x\n\
                   main = 1"));
          test_case "the name of a field does not say a type that is not listed"
            `Quick
            (files_reject
               "main.nite:2:19: Midnite can't tell the type of `point` from \
                the field `x`"
               (with_points "import Points\nfun x_of(point) = point.x\nmain = 1"));
          test_case
            "an annotation can use a qualified record, including its alias"
            `Quick
            (files_hint
               "give `point` a type in `x_of`, for example `point : P.Point`"
               (with_points
                  "import Points as P\nfun x_of(point) = point.x\nmain = 1"));
          test_case "a type that is listed without its constructor has no say"
            `Quick
            (files_reject
               "main.nite:2:19: Midnite can't tell the type of `point` from \
                the field `x`"
               (with_points
                  "import Points exposing (Point)\n\
                   fun x_of(point) = point.x\n\
                   main = 1"));
          test_case "the name of a field says a type that is listed with (..)"
            `Quick
            (files_have_signatures
               [ "fun x_of(point : Point) : Float"; "main : Int" ]
               (with_points
                  "import Points exposing (Point(..))\n\
                   fun x_of(point) = point.x\n\
                   main = 1"));
          test_case "a listed type and one of the file that share a name" `Quick
            (files_reject
               "main.nite:3:19: the `x` field could belong to `Point` or \
                `Vector`"
               (with_points
                  "import Points exposing (Point(..))\n\
                   type Vector = Vector(x : Float, y : Float)\n\
                   fun x_of(point) = point.x\n\
                   main = 1"));
          test_case "a type of the file beside one that is not listed" `Quick
            (files_have_signatures
               [
                 "type Vector = Vector(x : Float, y : Float)\n# derives Eq";
                 "fun x_of(point : Vector) : Float";
                 "main : Int";
               ]
               (with_points
                  "import Points\n\
                   type Vector = Vector(x : Float, y : Float)\n\
                   fun x_of(point) = point.x\n\
                   main = 1"));
          test_case "a message names the type the way the file does" `Quick
            (files_reject
               "main.nite:2:37: `Points.Point` has no field named `z`"
               (with_points
                  "import Points\n\
                   fun f(point : Points.Point) = point.z\n\
                   main = 1"));
          test_case "a message names the type by what the file calls its module"
            `Quick
            (files_reject "main.nite:2:32: `P.Point` has no field named `z`"
               (with_points
                  "import Points as P\n\
                   fun f(point : P.Point) = point.z\n\
                   main = 1"));
          test_case "a type without its constructor keeps its fields" `Quick
            (files_reject
               "main.nite:2:22: the fields of `Points.Hidden` are private to \
                `Points`"
               (with_points "import Points\nmain = Points.hidden.value"));
          test_case "a type without its constructor gets a hint" `Quick
            (files_hint
               "look for a public function in `Points` that returns the value \
                you need"
               (with_points "import Points\nmain = Points.hidden.value"));
          test_case "a type without its constructor that is listed" `Quick
            (files_reject
               "main.nite:2:25: the fields of `Hidden` are private to `Points`"
               (with_points
                  "import Points exposing (Hidden)\n\
                   fun f(it : Hidden) = it.value\n\
                   main = 1"));
          test_case "the fields of a type that is kept say nothing" `Quick
            (files_reject
               "main.nite:2:13: no record in scope has a field named `value`"
               (with_points
                  "import Points exposing (Hidden)\n\
                   fun f(it) = it.value\n\
                   main = 1"));
          test_case "the module of a type that is kept reads its fields" `Quick
            (files_have_signatures [ "main : Int" ]
               [
                 ( "Vault.nite",
                   "module Vault exposing (Vault, sealed, opened)\n\
                    type Vault = Vault(code : Int)\n\
                    sealed = Vault(code = 7)\n\
                    fun opened(vault) = vault.code" );
                 ("main.nite", "import Vault\nmain = Vault.opened(Vault.sealed)");
               ]);
          test_case "a value of a module that the file does not import" `Quick
            (files_have_signatures [ "main : Float" ]
               [
                 geometry_points;
                 ( "Drawing.nite",
                   "module Drawing exposing (start)\n\
                    import Points\n\
                    start = Points.origin" );
                 ("main.nite", "import Drawing\nmain = Drawing.start.y");
               ]);
          test_case "an update with the module in front" `Quick
            (files_have_signatures
               [
                 "fun moved(point : Points.Point) : Points.Point";
                 "main : Float";
               ]
               (with_points
                  "import Points\n\
                   fun moved(point) = Points.Point(..point, x = 1.0)\n\
                   main = moved(Points.origin).x"));
          test_case "an update of a type that an import lists" `Quick
            (files_have_signatures [ "main : Point" ]
               (with_points
                  "import Points exposing (Point(..))\n\
                   main = Point(..Points.origin, y = 2.0)"));
          test_case "an update of a type without its constructor" `Quick
            (files_reject
               "main.nite:2:15: the constructor `Hidden` is private to `Points`"
               (with_points
                  "import Points\n\
                   main = Points.Hidden(..Points.hidden, value = 2)"));
          test_case "an update names the constructor the way the file does"
            `Quick
            (files_hint "write `Points.Point(x = …, y = …)`"
               (with_points
                  "import Points\n\
                   main = Points.Point(..Points.origin, x = 1.0, y = 2.0)"));
        ] );
      ( "named arguments",
        [
          test_case "a call that gives them" `Quick
            (accepts "String"
               (pad_function ^ "main = pad(\"7\", ~width = 3, ~fill = \"0\")"));
          test_case "a signature is printed with its tildes" `Quick
            (has_signature "add" "fun add(a : a, ~to : a) : a where a : Numeric"
               "fun add(a, ~to) = a + to\nmain = 1");
          test_case "a name is no part of the type" `Quick
            (has_type "pad" "(String, Int, String) -> String"
               (pad_function ^ "main = 1"));
          test_case "a variable with the name of the parameter" `Quick
            (has_signature "padded"
               "fun padded(text : String, size : Int) : String"
               (pad_function
              ^ "fun padded(text, size) =\n\
                \  let\n\
                \    width = size\n\
                \    fill = \"0\"\n\
                \  in\n\
                \    pad(text, ~width, ~fill)\n\
                 main = 1"));
          test_case "a nested function passes a captured name on its own" `Quick
            (accepts "String"
               "fun take(~count) = fn (text) -> String.take(text, ~count)\n\
                main = take(~count = 2)(\"hello\")");
          test_case
            "a local function uses a named argument of its enclosing function"
            `Quick
            (accepts "Int"
               "fun more(~n) = let fun add(m) = n + m in add(1)\n\
                main = more(~n = 2)");
          test_case "every argument by name" `Quick
            (accepts "Int"
               "fun area(~width, ~height) = width * height\n\
                main = area(~width = 2, ~height = 3)");
          test_case "a function that calls itself" `Quick
            (has_signature "count"
               "fun count(n : a, ~up_to : a) : a where a : Numeric, a : \
                Comparable"
               "fun count(n, ~up_to) = if n >= up_to then n else count(n + 1, \
                ~up_to)\n\
                main = count(0, ~up_to = 3)");
          test_case "functions that call each other" `Quick
            (accepts "Bool"
               "fun even?(~n) = if n == 0 then True else odd?(~n = n - 1)\n\
                fun odd?(~n) = if n == 0 then False else even?(~n = n - 1)\n\
                main = even?(~n = 4)");
          test_case "a function that is declared further down" `Quick
            (accepts "Int" "main = add(1, ~to = 2)\nfun add(a, ~to) = a + to");
          test_case "a local function" `Quick
            (accepts "Int"
               "main =\n\
               \  let\n\
               \    fun add(a, ~to) = a + to\n\
               \  in\n\
               \    add(1, ~to = 2)");
          test_case "a generic function" `Quick
            (has_signature "twice"
               "fun twice(x : a, ~step : (a) uses e -> a) uses e : a"
               "fun twice(x, ~step) = step(step(x))\n\
                main = twice(1, ~step = fn (n) -> n * 2)");
          test_case "passed as a value, it is called by position" `Quick
            (accepts "String"
               (pad_function
              ^ "fun apply(f) = f(\"7\", 3, \"0\")\nmain = apply(pad)"));
          test_case "held in a value, it is called by position" `Quick
            (accepts "String"
               (pad_function ^ "held = pad\nmain = held(\"7\", 3, \"0\")"));
          test_case "an argument of the wrong type" `Quick
            (rejects
               "2:26: the argument `width` of `pad` must be an Int, but this \
                is a String"
               (pad_function
              ^ "main = pad(\"7\", ~width = \"3\", ~fill = \"0\")"));
          test_case "an argument without a name of the wrong type" `Quick
            (rejects
               "2:12: argument 1 of `pad` must be a String, but this is a \
                number"
               (pad_function ^ "main = pad(7, ~width = 3, ~fill = \"0\")"));
          test_case "a variable of the wrong type" `Quick
            (rejects
               "2:41: the argument `width` of `pad` must be an Int, but this \
                is a Float"
               (pad_function
              ^ "fun f(text, width : Float) = pad(text, ~width, ~fill = \"0\")\n\
                 main = 1"));
        ] );
      ( "named argument errors",
        [
          test_case "an unused named parameter" `Quick
            (rejects
               "1:19: `prefix` requires a named argument `~count` but never \
                uses it"
               "fun prefix(text, ~count : Int) = text\n\
                main = prefix(\"hello\", ~count = 2)");
          test_case "an unused named parameter cannot be replaced with `_`"
            `Quick
            (hints
               "use `count` in the body, or remove `~count` from `prefix` and \
                its calls"
               "fun prefix(text, ~count) = text\nmain = 0");
          test_case
            "a label at a call does not read the local function's parameter"
            `Quick
            (rejects
               "2:13: `prefix` requires a named argument `~count` but never \
                uses it"
               "main = let\n\
                fun prefix(~count) = String.take(\"hello\", ~count = 2)\n\
                in prefix(~count = 1)");
          test_case "a field name does not use a parameter" `Quick
            (rejects
               "2:11: `f` requires a named argument `~value` but never uses it"
               (box_type ^ "fun f(b, ~value) = b.value\nmain = 0"));
          test_case "a value on its own where a name belongs" `Quick
            (rejects "2:17: the argument `width` of `pad` is passed by name"
               (pad_function ^ "main = pad(\"7\", 3, \"0\")"));
          test_case "several missing labels get a complete call" `Quick
            (hints {|write `pad("7", ~width = 3, ~fill = "0")`|}
               (pad_function ^ "main = pad(\"7\", 3, \"0\")"));
          test_case "a variable with the name of the parameter gets the tilde"
            `Quick
            (hints "write `~width`"
               (pad_function
              ^ "fun f(text, width) = pad(text, width, ~fill = \"0\")\nmain = 1"
               ));
          test_case
            "a whole-call fix uses shorthand and leaves complex values out"
            `Quick
            (hints "write `pad(…, ~width, ~fill = …)`"
               (pad_function
              ^ "fun f(text, width) = pad(text <> text, width, \
                 String.trim(text))\n\
                 main = 1"));
          test_case "a value on its own after the first name" `Quick
            (rejects "2:17: the argument `fill` of `pad` is passed by name"
               (pad_function ^ "main = pad(\"7\", \"0\", ~width = 3)"));
          test_case "an argument that is left out" `Quick
            (rejects "2:8: this call leaves out `~fill` of `pad`"
               (pad_function ^ "main = pad(\"7\", ~width = 3)"));
          test_case "an argument that is left out gets the whole call" `Quick
            (hints "write `pad(…, ~width = …, ~fill = …)`"
               (pad_function ^ "main = pad(\"7\", ~width = 3)"));
          test_case "every named argument left out" `Quick
            (rejects "2:8: this call leaves out `~width` and `~fill` of `pad`"
               (pad_function ^ "main = pad(\"7\")"));
          test_case "names out of order" `Quick
            (rejects
               "2:31: the arguments of `pad` that are passed by name are \
                written in the order that it declares them"
               (pad_function ^ "main = pad(\"7\", ~fill = \"0\", ~width = 3)"));
          test_case "names out of order get the whole call" `Quick
            (hints "write `pad(…, ~width = …, ~fill = …)`"
               (pad_function ^ "main = pad(\"7\", ~fill = \"0\", ~width = 3)"));
          test_case "a name twice" `Quick
            (rejects "2:30: `~width` is given twice"
               (pad_function ^ "main = pad(\"7\", ~width = 3, ~width = 4)"));
          test_case "a name that the function does not have" `Quick
            (rejects "2:30: `pad` has no parameter named `colour`"
               (pad_function
              ^ "main = pad(\"7\", ~width = 3, ~colour = \"red\")"));
          test_case "a name that the function does not have gets its names"
            `Quick
            (hints
               "the arguments that it takes by name are `~width` and `~fill`"
               (pad_function
              ^ "main = pad(\"7\", ~width = 3, ~colour = \"red\")"));
          test_case "a function with one name" `Quick
            (hints "the argument that it takes by name is `~to`"
               "fun add(a, ~to) = a + to\nmain = add(1, ~too = 2)");
          test_case "a function without names" `Quick
            (rejects "2:19: `add` has no parameter named `to`"
               "fun add(a, b) = a + b\nmain = add(1, 2, ~to = 3)");
          test_case "a function without names gets a hint" `Quick
            (hints
               "`add` takes its arguments in order, without names; write the \
                value on its own"
               "fun add(a, b) = a + b\nmain = add(1, 2, ~to = 3)");
          test_case "a name for a parameter that has no tilde" `Quick
            (rejects
               "2:13: the parameter `text` of `pad` has no `~`, so its \
                argument is not given by name"
               (pad_function
              ^ "main = pad(~text = \"7\", ~width = 3, ~fill = \"0\")"));
          test_case "a name for a parameter that has no tilde gets a hint"
            `Quick
            (hints "write the value on its own, in the place of that parameter"
               (pad_function
              ^ "main = pad(~text = \"7\", ~width = 3, ~fill = \"0\")"));
          test_case "a name without its tilde" `Quick
            (rejects "2:17: the argument `width` of `pad` is passed with a `~`"
               (pad_function ^ "main = pad(\"7\", width = 3, fill = \"0\")"));
          test_case "a name without its tilde gets it" `Quick
            (hints "write `~width = …`"
               (pad_function ^ "main = pad(\"7\", width = 3, fill = \"0\")"));
          test_case "a name without a tilde that the function does not have"
            `Quick
            (rejects "2:17: `pad` has no parameter named `colour`"
               (pad_function ^ "main = pad(\"7\", colour = 3)"));
          test_case "too few arguments without a name" `Quick
            (rejects "2:8: `pad` takes 3 arguments, but this call passes 2"
               (pad_function ^ "main = pad(~width = 3, ~fill = \"0\")"));
          test_case "too many arguments without a name" `Quick
            (rejects "2:8: `pad` takes 3 arguments, but this call passes 4"
               (pad_function ^ "main = pad(\"7\", 1, ~width = 3, ~fill = \"0\")"));
          test_case "a name on its own without a variable of that name" `Quick
            (rejects "2:18: there is no value named `width` in scope"
               (pad_function ^ "main = pad(\"7\", ~width, ~fill = \"0\")"));
          test_case "a name on its own without a variable gets a hint" `Quick
            (hints
               "`~width` on its own passes the value named `width`; to pass \
                another one, write `~width = …`"
               (pad_function ^ "main = pad(\"7\", ~width, ~fill = \"0\")"));
          test_case "a parameter that is called" `Quick
            (rejects
               "1:24: an argument is passed by name only where a `fun` is \
                called by its own name"
               "fun apply(f) = f(\"7\", ~width = 3)\nmain = 1");
          test_case "a parameter that is called gets a hint" `Quick
            (hints
               "the names of its parameters belong to the declaration of a \
                `fun`, not to the type of a function, and `f` is not called by \
                the name of one; write the value on its own"
               "fun apply(f) = f(\"7\", ~width = 3)\nmain = 1");
          test_case "a value that holds the function" `Quick
            (rejects
               "3:19: an argument is passed by name only where a `fun` is \
                called by its own name"
               (pad_function
              ^ "held = pad\nmain = held(\"7\", ~width = 3, ~fill = \"0\")"));
          test_case "an anonymous function that is called" `Quick
            (rejects
               "1:23: an argument is passed by name only where a `fun` is \
                called by its own name"
               "main = (fn (n) -> n)(~n = 1)");
          test_case "an anonymous function that is called gets a hint" `Quick
            (hints
               "the names of its parameters belong to the declaration of a \
                `fun`, not to the type of a function, and this function is not \
                called by the name of one; write the value on its own"
               "main = (fn (n) -> n)(~n = 1)");
          test_case "the function that a call returns" `Quick
            (rejects
               "2:18: an argument is passed by name only where a `fun` is \
                called by its own name"
               "fun adder(a) = fn (b) -> a + b\nmain = adder(1)(~b = 2)");
        ] );
      ( "named arguments across modules",
        [
          test_case "a function with its module in front" `Quick
            (files_have_signatures [ "main : String" ]
               (with_text
                  "import Text\n\
                   main = Text.pad(\"7\", ~width = 3, ~fill = \"0\")"));
          test_case "a function that an import lists" `Quick
            (files_have_signatures [ "main : String" ]
               (with_text
                  "import Text exposing (pad)\n\
                   main = pad(\"7\", ~width = 3, ~fill = \"0\")"));
          test_case "a message names the function the way the file does" `Quick
            (files_reject
               "main.nite:2:22: the argument `width` of `Text.pad` is passed \
                by name"
               (with_text "import Text\nmain = Text.pad(\"7\", 3, \"0\")"));
          test_case "a hint writes the call the way the file does" `Quick
            (files_hint "write `T.pad(…, ~width = …, ~fill = …)`"
               (with_text "import Text as T\nmain = T.pad(\"7\", ~width = 3)"));
          test_case "a function of a module that takes nothing by name" `Quick
            (files_reject
               "main.nite:2:20: the parameter `text` of `Text.shout` has no \
                `~`, so its argument is not given by name"
               (with_text "import Text\nmain = Text.shout(~text = \"7\")"));
          test_case "a function of the standard library" `Quick
            (rejects
               "1:23: the parameter `f` of `List.map` has no `~`, so its \
                argument is not given by name"
               "main = List.map([1], ~f = fn (n) -> n)");
          test_case "a foreign function takes an argument by name" `Quick
            (files_have_signatures
               ~library:
                 (with_bool
                    "module Bool exposing (pad)\n\
                     foreign fun pad(text : String, ~width : Int) : String")
               [ "main : String" ]
               [
                 ("main.nite", "import Bool\nmain = Bool.pad(\"7\", ~width = 3)");
               ]
               ~runs:false);
          test_case "a foreign function is checked like any other" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (pad)\n\
                     foreign fun pad(text : String, ~width : Int) : String")
               "main.nite:2:22: the argument `width` of `Bool.pad` is passed \
                by name"
               [ ("main.nite", "import Bool\nmain = Bool.pad(\"7\", 3)") ]
               ~runs:false);
        ] );
      ( "pipes",
        [
          test_case "a value and the call that takes it" `Quick
            (accepts "Int" "main = [1, 2, 3] |> List.length()");
          test_case "a pipeline" `Quick
            (accepts "String"
               "fun even?(n) = n mod 2 == 0\n\
                main =\n\
               \  List.range(~from = 1, ~through = 10)\n\
               \  |> List.filter(even?)\n\
               \  |> List.take(~count = 3)\n\
               \  |> List.map(Int.to_string)\n\
               \  |> List.join(~separator = \", \")");
          test_case "a function of the file" `Quick
            (accepts "Int"
               "fun double(n) = n * 2\nmain = 1 |> double() |> double()");
          test_case "a function that a parameter holds" `Quick
            (has_signature "twice"
               "fun twice(f : (a) uses e -> a, x : a) uses e : a"
               "fun twice(f, x) = x |> f() |> f()\nmain = 1");
          test_case "a local function" `Quick
            (accepts "Int" "main = let fun inc(n) = n + 1 in 1 |> inc()");
          test_case "the arguments that are given by name" `Quick
            (accepts "String"
               (pad_function ^ "main = \"7\" |> pad(~width = 3, ~fill = \"0\")"));
          test_case "a variable with the name of the parameter" `Quick
            (has_signature "column"
               "fun column(text : String, width : Int) : String"
               (pad_function
              ^ "fun column(text, width) = text |> pad(~width, ~fill = \".\")\n\
                 main = 1"));
          test_case "a constructor that carries data" `Quick
            (accepts "Option<Int>" "main = 1 |> Some()");
          test_case "a constructor that carries more" `Quick
            (accepts "Pair<Int, String>" "main = 1 |> Pair(\"one\")");
          test_case "the function that a call returns" `Quick
            (accepts "Int"
               "fun adder(n) = fn (x) -> x + n\nmain = 10 |> adder(3)()");
          test_case "a function that a field holds" `Quick
            (has_signature "press" "fun press(button : Button) : Int"
               "type Button = Button(on_click : (Int) -> Int)\n\
                fun press(button : Button) = 1 |> button.on_click()\n\
                main = 1");
          test_case "a foreign function" `Quick
            (accepts "Option<Float>" "main = 2 |> Int.to_float()");
          test_case "a function whose name ends in a question mark" `Quick
            (accepts "Bool" "main = [1] |> List.empty?()");
          test_case "a generic function picks its type at each pipe" `Quick
            (accepts "Pair<Int, String>"
               "fun identity(x) = x\n\
                main = Pair(1 |> identity(), \"a\" |> identity())");
          test_case "what a pipeline gives is compared" `Quick
            (accepts "Bool" "main = [1] ++ [2] |> List.length() == 2");
          test_case "the value says what the parameter of an fn is" `Quick
            (has_signature "names"
               "fun names(users : List<User>) : List<String>"
               "type User = User(name : String, age : Int)\n\
                type Pet = Pet(name : String)\n\
                fun names(users : List<User>) = users |> List.map(fn (user) -> \
                user.name)\n\
                main = 1");
          test_case "a pipe says what the value is, as a call does" `Quick
            (has_signature "label" "fun label(user : User) : String"
               "type User = User(name : String, age : Int)\n\
                type Pet = Pet(name : String)\n\
                fun shout(user : User) = user.name <> \"!\"\n\
                fun label(user) = user.name <> (user |> shout())\n\
                main = 1");
          test_case "a function that calls itself through a pipe" `Quick
            (has_signature "count"
               "fun count(list : List<a>, so_far : b) : b where b : Numeric"
               "fun count(list, so_far) =\n\
               \  match list with\n\
               \  | [] -> so_far\n\
               \  | _ :: rest -> rest |> count(so_far + 1)\n\
               \  end\n\
                main = 1");
          test_case "a value is defined before a pipeline that mentions it"
            `Quick
            (accepts "Int"
               "main = numbers |> List.length()\nnumbers = [1, 2, 3]");
        ] );
      ( "pipe errors",
        [
          test_case "a value on its own where a name belongs" `Quick
            (rejects
               "1:31: the argument `count` of `List.take` is passed by name"
               "main = [1, 2, 3] |> List.take(3)");
          test_case "a value on its own gets the name to write" `Quick
            (hints "write `~count = …`" "main = [1, 2, 3] |> List.take(3)");
          test_case "several missing labels preserve the pipe" `Quick
            (hints {|write `… |> pad(~width = 3, ~fill = "0")`|}
               (pad_function ^ "main = \"7\" |> pad(3, \"0\")"));
          test_case "an argument that is left out" `Quick
            (rejects "1:21: this call leaves out `~count` of `List.take`"
               "main = [1, 2, 3] |> List.take()");
          test_case "an argument that is left out gets the piped call" `Quick
            (hints "write `… |> List.take(~count = …)`"
               "main = [1, 2, 3] |> List.take()");
          test_case "the piped call has every name and no place for the value"
            `Quick
            (hints "write `… |> pad(~width = …, ~fill = …)`"
               (pad_function ^ "main = \"7\" |> pad(~width = 3)"));
          test_case "a value that follows the piped one keeps its place" `Quick
            (hints "write `… |> join(…, ~fill = …)`"
               "fun join(a : String, b : String, ~fill : String) = a <> fill \
                <> b\n\
                main = \"a\" |> join(\"b\")");
          test_case "names that are out of order" `Quick
            (rejects
               "2:33: the arguments of `pad` that are passed by name are \
                written in the order that it declares them"
               (pad_function ^ "main = \"7\" |> pad(~fill = \"0\", ~width = 3)"));
          test_case "names that are out of order get the piped call" `Quick
            (hints "write `… |> pad(~width = …, ~fill = …)`"
               (pad_function ^ "main = \"7\" |> pad(~fill = \"0\", ~width = 3)"));
          test_case "a name that the function does not have" `Quick
            (rejects "2:20: `pad` has no parameter named `size`"
               (pad_function ^ "main = \"7\" |> pad(~size = 3, ~fill = \"0\")"));
          test_case "the piped value given again, by name" `Quick
            (rejects
               "2:20: the parameter `text` of `pad` has no `~`, so its \
                argument is not given by name"
               (pad_function
              ^ "main = \"7\" |> pad(~text = \"8\", ~width = 3, ~fill = \"0\")"
               ));
          test_case "the piped value given again gets a hint" `Quick
            (hints "the value before the `|>` is the argument of that parameter"
               (pad_function
              ^ "main = \"7\" |> pad(~text = \"8\", ~width = 3, ~fill = \"0\")"
               ));
          test_case "a first parameter that takes its argument by name" `Quick
            (rejects
               "2:8: the argument `width` of `box` is passed by name, and the \
                value before a `|>` has no name"
               "fun box(~width, ~height) = width * height\n\
                main = 2 |> box(~height = 3)");
          test_case "a first parameter with a name gets the call written out"
            `Quick
            (hints "write the call out: `box(~width = …, ~height = …)`"
               "fun box(~width, ~height) = width * height\n\
                main = 2 |> box(~height = 3)");
          test_case "a constructor that names its data" `Quick
            (rejects
               "2:8: the data of `Point` is given by name, and the value \
                before a `|>` has no name"
               (point_type ^ "main = 0.0 |> Point(y = 1.0)"));
          test_case "a constructor that names its data gets the call" `Quick
            (hints "write the call out: `Point(x = …, y = …)`"
               (point_type ^ "main = 0.0 |> Point(y = 1.0)"));
          test_case "a name in a call of a function that is held" `Quick
            (rejects
               "1:27: an argument is passed by name only where a `fun` is \
                called by its own name"
               "fun apply(f, x) = x |> f(~times = 2)\nmain = 1");
          test_case "one argument too many" `Quick
            (rejects
               "1:21: `List.length` takes 1 argument, but this call passes 2: \
                the value before the `|>` and 1 between the parentheses"
               "main = [1, 2, 3] |> List.length(1)");
          test_case "one argument too many has no hint" `Quick
            (has_no_hint "main = [1, 2, 3] |> List.length(1)");
          test_case "an argument too few" `Quick
            (rejects
               "2:13: `add` takes 3 arguments, but this call passes 2: the \
                value before the `|>` and 1 between the parentheses"
               "fun add(a, b, c) = a + b + c\nmain = 1 |> add(2)");
          test_case "the piped value alone, where more are needed" `Quick
            (rejects
               "2:13: `add` takes 3 arguments, but this call passes 1: the \
                value before the `|>`"
               "fun add(a, b, c) = a + b + c\nmain = 1 |> add()");
          test_case "a function without parameters" `Quick
            (rejects
               "2:14: `one` takes 0 arguments, but this call passes 1: the \
                value before the `|>`"
               "fun one() = 1\nmain = 10 |> one()");
          test_case "a function without parameters gets a hint" `Quick
            (hints
               "a `|>` passes its value as the first argument, and `one` takes \
                none"
               "fun one() = 1\nmain = 10 |> one()");
          test_case "a call that returns the function to call" `Quick
            (rejects
               "2:14: `adder` takes 1 argument, but this call passes 2: the \
                value before the `|>` and 1 between the parentheses"
               "fun adder(n) = fn (x) -> x + n\nmain = 10 |> adder(3)");
          test_case "a call that returns the function gets a hint" `Quick
            (hints
               "a `|>` puts its value in front of the arguments that are \
                written; to call the function that `adder` returns with it, \
                add `()` after the call"
               "fun adder(n) = fn (x) -> x + n\nmain = 10 |> adder(3)");
          test_case "a function that returns none gets no such hint" `Quick
            (has_no_hint "fun double(n) = n * 2\nmain = 10 |> double(3)");
          test_case "a constructor given too much" `Quick
            (rejects
               "1:13: `Some` takes 1 argument, but this call passes 2: the \
                value before the `|>` and 1 between the parentheses"
               "main = 1 |> Some(2)");
          test_case "a constructor without data" `Quick
            (rejects
               "1:13: `None` is a constructor without data, so it takes no \
                arguments"
               "main = 1 |> None()");
          test_case "a value of the wrong type" `Quick
            (rejects
               "1:8: the value before a `|>` is the first argument of \
                `List.take`, which must be a List<a>, but this is a number"
               "main = 5 |> List.take(~count = 1)");
          test_case "a value of the wrong type for a function without a name"
            `Quick
            (rejects
               "2:8: the value before a `|>` is the first argument of this \
                function, which must be a number, but this is a String"
               "fun adder(n) = fn (x) -> x + n\nmain = \"a\" |> adder(3)()");
          test_case "a step that does not take what the one before it gives"
            `Quick
            (rejects
               "1:8: the value before a `|>` is the first argument of \
                `List.reverse`, which must be a List<a>, but this is an Int"
               "main = [1, 2] |> List.length() |> List.reverse()");
          test_case "the other kind of number gets the function for it" `Quick
            (hints
               "`Int.to_string` takes an Int; for a Float, use \
                `Float.to_string(…)`"
               "n : Float = 1.5\nmain = n |> Int.to_string()");
          test_case "an argument is counted as the function declares it" `Quick
            (rejects
               "2:19: argument 2 of `pad` must be an Int, but this is a String"
               "fun pad(text : String, width : Int) = text\n\
                main = \"a\" |> pad(\"b\")");
          test_case "a counted argument gets where the first one is" `Quick
            (hints "the value before the `|>` is argument 1 of `pad`"
               "fun pad(text : String, width : Int) = text\n\
                main = \"a\" |> pad(\"b\")");
          test_case "an argument with a name of the wrong type" `Quick
            (rejects
               "1:34: the argument `count` of `List.take` must be an Int, but \
                this is a String"
               "main = [1] |> List.take(~count = \"a\")");
          test_case "an argument with a name is not counted" `Quick
            (has_no_hint "main = [1] |> List.take(~count = \"a\")");
          test_case "something that is not a function" `Quick
            (rejects
               "1:13: this is a number, not a function, so it cannot be called"
               "main = 1 |> 2()");
          test_case "a function that is not there" `Quick
            (rejects "1:18: there is no function named `missing` in scope"
               "main = [1, 2] |> missing()");
          test_case "a function that the library calls something else" `Quick
            (hints "the function is `List.first`" "main = [1, 2] |> List.head()");
          test_case "a value piped into itself" `Quick
            (rejects
               "1:12: this would need a type that contains itself: `a` would \
                have to be `(a) -> b`"
               "fun f(x) = x |> x()\nmain = 1");
        ] );
      ( "pipes across modules",
        [
          test_case "a function with its module in front" `Quick
            (files_have_signatures [ "main : String" ]
               (with_text
                  "import Text\n\
                   main = \"7\" |> Text.pad(~width = 3, ~fill = \"0\")"));
          test_case "a function that an import lists" `Quick
            (files_have_signatures [ "main : String" ]
               (with_text
                  "import Text exposing (pad)\n\
                   main = \"7\" |> pad(~width = 3, ~fill = \"0\")"));
          test_case "a message names the function the way the file does" `Quick
            (files_reject
               "main.nite:2:24: the argument `width` of `Text.pad` is passed \
                by name"
               (with_text "import Text\nmain = \"7\" |> Text.pad(3, \"0\")"));
          test_case "a hint writes the piped call the way the file does" `Quick
            (files_hint "write `… |> T.pad(~width = …, ~fill = …)`"
               (with_text "import Text as T\nmain = \"7\" |> T.pad(~width = 3)"));
          test_case "a call that passes too much" `Quick
            (files_reject
               "main.nite:2:15: `Text.shout` takes 1 argument, but this call \
                passes 2: the value before the `|>` and 1 between the \
                parentheses"
               (with_text "import Text\nmain = \"7\" |> Text.shout(\"!\")"));
          test_case "a constructor of another module" `Quick
            (files_have_signatures [ "main : Float" ]
               (with_shape
                  "import Shape\nmain = 2.0 |> Shape.Circle() |> Shape.area()"));
        ] );
      ( "match",
        [
          test_case "takes a value apart" `Quick
            (has_type "area" "(Shape) -> Float"
               (shape_type
              ^ "fun area(shape) =\n\
                \  match shape with\n\
                \  | Circle(r) -> 3.0 * r * r\n\
                \  | Rectangle(w, h) -> w * h\n\
                \  end\n\
                 main = 1"));
          test_case "has the type of its branches" `Quick
            (accepts "Option<Int>"
               (shape_type
              ^ "main = match Circle(1.0) with | Circle(r) -> Float.to_int(r) \
                 | Rectangle(w, h) -> Float.to_int(w + h) end"));
          test_case "on any expression" `Quick
            (accepts "Int" "main = match 1 + 2 with | x -> x + 1 end");
          test_case "a pattern says what is matched" `Quick
            (has_signature "f" "fun f(o : Option<a>) : a where a : Numeric"
               "fun f(o) = match o with | Some(x) -> x | None -> 0 end\n\
                main = 1");
          test_case "the use of a name says what a constructor holds" `Quick
            (has_signature "f" "fun f(o : Option<a>) : a where a : Fractional"
               "fun f(o) = match o with | Some(x) -> x + 1.0 | None -> 0.0 end\n\
                main = 1");
          test_case "a function that matches is generic" `Quick
            (has_type "with_default" "(Option<a>, a) -> a"
               "fun with_default(option, fallback) =\n\
               \  match option with | Some(x) -> x | None -> fallback end\n\
                main = 1");
          test_case "a generic function that matches is used at two types"
            `Quick
            (accepts "Int"
               "fun with_default(option, fallback) =\n\
               \  match option with | Some(x) -> x | None -> fallback end\n\
                main = with_default(Some(1), 0) + \
                with_default(Float.to_int(with_default(Some(1.5), 0.0)), 0)");
          test_case "what a wildcard matches stays open" `Quick
            (has_signature "f" "fun f(o : Option<a>) : b where b : Numeric"
               "fun f(o) = match o with | Some(_) -> 1 | None -> 0 end\n\
                main = f(Some(1.5)) + f(Some(True))");
          test_case "a recursive function over a recursive type" `Quick
            (has_signature "size"
               "fun size(tree : Tree<a>) : b where b : Numeric"
               (tree_type
              ^ "fun size(tree) =\n\
                \  match tree with\n\
                \  | Leaf -> 0\n\
                \  | Node(left, _, right) -> size(left) + 1 + size(right)\n\
                \  end\n\
                 main = size(Node(Leaf, 1.5, Leaf))"));
          test_case "a match in a branch" `Quick
            (has_type "largest" "(Tree<Int>) -> Option<Int>"
               (tree_type
              ^ "fun largest(tree : Tree<Int>) : Option<Int> =\n\
                \  match tree with\n\
                \  | Leaf -> None\n\
                \  | Node(_, value, right) ->\n\
                \    match largest(right) with\n\
                \    | None -> Some(value)\n\
                \    | found -> found\n\
                \    end\n\
                \  end\n\
                 main = 1"));
          test_case "a function that a constructor holds can be called" `Quick
            (has_signature "f"
               "fun f(o : Option<(a) uses e -> b>) uses e : b where a : \
                Numeric, b : Numeric"
               "fun f(o) = match o with | None -> 1 | Some(g) -> g(1) end\n\
                main = 1");
          test_case "a function can be matched by a name" `Quick
            (accepts "Int"
               "fun f(g) = match g with | h -> h(1) end\n\
                main = f(fn (x) -> x + 1)");
          test_case "branches of different types" `Quick
            (rejects
               ~related:("1:38", "i", "this branch is an Int")
               "1:50: the branches of a `match` must have the same type, but \
                this one is a Float"
               "fun f(o) = match o with | Some(x) -> i | None -> d end\n\
                i = 1\n\
                d : Float = 1.5\n\
                main = 1");
          test_case "the second branch settled the first" `Quick
            (rejects
               ~related:("1:50", "1.5", "this branch is a Rational or Float")
               "1:67: the branches of a `match` must have the same type, but \
                this one is a Bool"
               "fun f(o) = match o with | Some(x) -> x | None -> 1.5 | Some(y) \
                -> True end\n\
                main = 1");
          test_case "None does not decide the type inside Some" `Quick
            (related "4:12" "Some(3)" "this branch is an Option<Int>"
               {|fun show(m) =
    match m with
    | 0 -> None
    | 1 -> Some(3)
    | _ -> Some("a")
    end
main = 0|});
          test_case "a branch that is the whole value where a part is meant"
            `Quick
            (rejects
               "1:50: this would need a type that contains itself: `a` would \
                have to be `Option<a>`"
               "fun f(o) = match o with | Some(x) -> x | None -> o end\n\
                main = 1");
          test_case "a type that contains itself without a function" `Quick
            (hints
               "no type contains itself; this usually comes from using a whole \
                value where a part of it is meant, or a part where the whole \
                is"
               (tree_type ^ "fun build(tree) = Node(tree, tree, Leaf)\nmain = 1"));
          test_case "a match on the wrong type as an argument" `Quick
            (rejects
               "1:21: argument 1 of `Float.to_int` must be a Float, but this \
                is an Int"
               "main = Float.to_int(match Some(n) with | Some(x) -> x | None \
                -> 0 end)\n\
                n = 1");
        ] );
      ( "patterns",
        [
          test_case "numeric patterns and results are independent" `Quick
            (has_signature "f"
               "fun f(n : a) : b where a : Numeric, a : Eq, b : Numeric"
               "fun f(n) = match n with | 0 -> 1 | -1 -> 2 | _ -> 3 end\n\
                main = f(1)");
          test_case "True and False" `Quick
            (has_signature "f" "fun f(b : Bool) : a where a : Numeric"
               "fun f(b) = match b with | True -> 1 | False -> 0 end\n\
                main = f(1 < 2)");
          test_case "nested constructors" `Quick
            (has_signature "f"
               "fun f(o : Option<Option<a>>) : a where a : Numeric"
               "fun f(o) = match o with | Some(Some(x)) -> x | Some(None) -> 0 \
                | None -> 1 end\n\
                main = 1");
          test_case "a number inside a constructor" `Quick
            (has_signature "f"
               "fun f(o : Option<a>) : Bool where a : Numeric, a : Eq"
               "fun f(o) = match o with | Some(0) -> True | _ -> False end\n\
                main = 1");
          test_case "a name is in scope in its branch" `Quick
            (accepts "Float"
               (pair_type
              ^ "main = match Both(1, 2.5) with | Both(n, x) -> \
                 Float.approximate(n) + x end"));
          test_case "a name is not in scope in the next branch" `Quick
            (rejects "1:50: there is no value named `x` in scope"
               "fun f(o) = match o with | Some(x) -> x | None -> x end\n\
                main = 1");
          test_case "a name is not in scope after the match" `Quick
            (rejects "1:60: there is no value named `x` in scope"
               "main = match Some(1) with | Some(x) -> x | None -> 0 end + x");
          test_case "an unknown constructor" `Quick
            (rejects "2:27: there is no constructor named `Triangle`"
               (shape_type
              ^ "fun f(s) = match s with | Triangle(x) -> 1 | _ -> 2 end\n\
                 main = 1"));
          test_case "an unknown constructor of a type that is not known yet"
            `Quick
            (hints
               "a constructor is declared by a `type`, as in `type Shape = \
                Circle(Float)`; `True` and `False` are built in"
               (shape_type
              ^ "fun f(s) = match s with | Triangle(x) -> 1 | _ -> 2 end\n\
                 main = 1"));
          test_case "an unknown constructor of a type that is stated" `Quick
            (hints "the constructors of `Shape` are `Circle` and `Rectangle`"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Triangle -> 1 | _ -> \
                 2 end\n\
                 main = 1"));
          test_case "an unknown constructor after a branch that says the type"
            `Quick
            (hints "the constructors of `Shape` are `Circle` and `Rectangle`"
               (shape_type
              ^ "fun f(s) = match s with | Circle(_) -> 1 | Triangle(x) -> 1 | \
                 _ -> 2 end\n\
                 main = 1"));
          test_case "a constructor of another type" `Quick
            (rejects
               "1:23: `None` is a constructor of `Option`, but the value \
                matched here is a number"
               "main = match 1 with | None -> 1 | _ -> 2 end");
          test_case "a constructor of another declared type" `Quick
            (rejects
               "2:41: `None` is a constructor of `Option`, but the value \
                matched here is a Shape"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | None -> 1 | _ -> 2 end\n\
                 main = 1"));
          test_case "constructors of two types" `Quick
            (rejects
               "2:44: `None` is a constructor of `Option`, but the value \
                matched here is a Shape"
               (shape_type
              ^ "fun f(s) = match s with | Circle(_) -> 1 | None -> 2 | _ -> 3 \
                 end\n\
                 main = 1"));
          test_case "a constructor for a value whose use settled its type"
            `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a number"
               "fun f(x) = let y = x + 1 in match x with | None -> y | _ -> 2 \
                end\n\
                main = 1");
          test_case "a constructor for a value of any type" `Quick
            (rejects
               "1:37: `None` is a constructor of `Option`, but the value \
                matched here is a value of type `a`"
               "fun f(x : a) : Int = match x with | None -> 1 | _ -> 2 end\n\
                main = 1");
          test_case "a constructor for a value of any type gets a hint" `Quick
            (hints
               "`a` is a type variable of `f`, so it can stand for any type, \
                and nothing can be assumed about it"
               "fun f(x : a) : Int = match x with | None -> 1 | _ -> 2 end\n\
                main = 1");
          test_case "an Int for a declared type" `Quick
            (rejects
               "2:41: this is a numeric pattern, but the value matched here is \
                a Shape"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | 0 -> 1 | _ -> 2 end\n\
                 main = 1"));
          test_case "an integer pattern on a Rational" `Quick
            (accepts "Int" "main = match 1.5 with | 0 -> 1 | _ -> 2 end");
          test_case "a decimal pattern is not an Int" `Quick
            (hints
               "a decimal point requires `Rational` or `Float`, even for a \
                whole number"
               "n = 1\nmain = match n with | 0.0 -> 1 | _ -> 2 end");
          test_case "an integer pattern on a Float inside a constructor" `Quick
            (accepts "Int"
               "fun f(o : Option<Float>) : Int = match o with | Some(0) -> 1 | \
                _ -> 2 end\n\
                main = 1");
          test_case "a numeric pattern requires both promises" `Quick
            (hints "use `a : Numeric, a : Eq` in the `where` clause of `f`"
               "fun f(o : Option<a>) : Int = match o with | Some(0) -> 1 | _ \
                -> 2 end\n\
                main = 1");
          test_case "no arguments for a constructor with data" `Quick
            (rejects
               "2:41: `Circle` takes 1 argument, but this pattern has none"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Circle -> 1 | _ -> 2 \
                 end\n\
                 main = 1"));
          test_case "no arguments for a constructor with data gets wildcards"
            `Quick
            (hints "write `Rectangle(_, _)` to match whatever it holds"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Rectangle -> 1 | _ -> \
                 2 end\n\
                 main = 1"));
          test_case "too few arguments" `Quick
            (rejects
               "2:41: `Rectangle` takes 2 arguments, but this pattern has 1"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Rectangle(w) -> 1 | _ \
                 -> 2 end\n\
                 main = 1"));
          test_case "too many arguments" `Quick
            (rejects "2:41: `Circle` takes 1 argument, but this pattern has 2"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Circle(a, b) -> 1 | _ \
                 -> 2 end\n\
                 main = 1"));
          test_case "arguments for a constructor without data" `Quick
            (rejects
               "1:47: `None` is a constructor without data, so it takes no \
                arguments"
               "fun f(o : Option<Int>) : Int = match o with | None(x) -> 1 | _ \
                -> 2 end\n\
                main = 1");
        ] );
      ( "no shadowing in patterns",
        [
          test_case "a parameter" `Quick
            (rejects "1:35: `x` is already defined"
               "fun f(x, o) = match o with | Some(x) -> x | None -> 0 end\n\
                main = 1");
          test_case "a parameter is not compared with" `Quick
            (hints
               "to test for equality with `x`, match another name and compare \
                the two in the branch"
               "fun f(x, o) = match o with | Some(x) -> x | None -> 0 end\n\
                main = 1");
          test_case "a top-level value" `Quick
            (rejects "2:27: `limit` is already defined"
               "limit = 3\nfun f(n) = match n with | limit -> 1 end\nmain = 1");
          test_case "a top-level value is told where" `Quick
            (related "1:1" "limit" "defined here"
               "limit = 3\nfun f(n) = match n with | limit -> 1 end\nmain = 1");
          test_case "the function itself" `Quick
            (rejects "1:27: `f` is already defined"
               "fun f(n) = match n with | f -> 1 end\nmain = 1");
          test_case "a function that an import lists" `Quick
            (rejects "2:27: `round` is already defined"
               "import Float exposing (round)\n\
                fun f(n) = match n with | round -> 1 end\n\
                main = 1");
          test_case "a function that an import lists is told where" `Quick
            (related "1:24" "round" "imports `round` from `Float`"
               "import Float exposing (round)\n\
                fun f(n) = match n with | round -> 1 end\n\
                main = 1");
          test_case "a name with its module is not a pattern" `Quick
            (rejects
               "1:33: `Float.round` is not a constructor, so it cannot be a \
                pattern"
               "fun f(n) = match n with | Float.round -> 1 end\nmain = 1");
          test_case "a name twice in one pattern" `Quick
            (rejects "2:35: `x` is already defined"
               (pair_type
              ^ "fun f(p) = match p with | Both(x, x) -> x end\nmain = 1"));
          test_case "a name of an outer match" `Quick
            (rejects "1:61: `x` is already defined"
               "fun f(o, p) = match o with | Some(x) -> match p with | Some(x) \
                -> x | None -> 0 end | None -> 0 end\n\
                main = 1");
          test_case "a let binding in the branch" `Quick
            (rejects "1:42: `x` is already defined"
               "fun f(o) = match o with | Some(x) -> let x = 1 in x | None -> \
                0 end\n\
                main = 1");
          test_case "each branch has its own names" `Quick
            (has_signature "f"
               "fun f(o : Option<a>, p : Option<a>) : a where a : Numeric"
               "fun f(o, p) = match o with | Some(x) -> x | None -> match p \
                with | Some(x) -> x | None -> 0 end end\n\
                main = 1");
          test_case "the same name in two branches" `Quick
            (has_type "f" "(Shape) -> Float"
               (shape_type
              ^ "fun f(s) = match s with | Circle(x) -> x | Rectangle(x, _) -> \
                 x end\n\
                 main = 1"));
        ] );
      ( "coverage",
        [
          test_case "a constructor that no branch matches" `Quick
            (rejects
               "2:26: this `match` does not cover every case: nothing matches \
                `Rectangle(_, _)`"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Circle(r) -> 1 end\n\
                 main = 1"));
          test_case "a case that is missing gets a hint" `Quick
            (hints
               "add a branch for it, or finish with `| _ -> …` to match \
                whatever is left"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | Circle(r) -> 1 end\n\
                 main = 1"));
          test_case "a constructor without data that no branch matches" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `None`"
               "fun f(o) = match o with | Some(x) -> x end\nmain = 1");
          test_case "the match is the one pointed at" `Quick
            (rejects
               "3:3: this `match` does not cover every case: nothing matches \
                `Some(Rectangle(_, _))`"
               (shape_type
              ^ "fun f(o) =\n\
                \  match o with\n\
                \  | Some(Circle(_)) -> 1\n\
                \  | None -> 2\n\
                \  end\n\
                 main = 1"));
          test_case "a nested case that is missing" `Quick
            (rejects
               "1:41: this `match` does not cover every case: nothing matches \
                `Some(None)`"
               "fun f(o : Option<Option<Bool>>) : Int = match o with | \
                Some(Some(True)) -> 1 | None -> 2 end\n\
                main = 1");
          test_case "a deeper case that is missing" `Quick
            (rejects
               "2:12: this `match` does not cover every case: nothing matches \
                `Node(Node(_, _, _), _, _)`"
               (tree_type
              ^ "fun f(t) = match t with | Node(Leaf, v, Leaf) -> v | Leaf -> \
                 0 end\n\
                 main = 1"));
          test_case "a combination that is missing" `Quick
            (rejects
               "2:12: this `match` does not cover every case: nothing matches \
                `Both(False, True)`"
               (pair_type
              ^ "fun f(p) = match p with | Both(True, _) -> 1 | Both(_, False) \
                 -> 2 end\n\
                 main = 1"));
          test_case "False" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `False`"
               "fun f(b) = match b with | True -> 1 end\nmain = 1");
          test_case "an Int that no branch matches" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `2`"
               "fun f(n) = match n with | 0 -> 1 | 1 -> 2 end\nmain = 1");
          test_case "the first nonnegative Int that no branch matches" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `0`"
               "fun f(n) = match n with | 1 -> 1 | -1 -> 2 end\nmain = 1");
          test_case "an Int in hexadecimal is the number that it writes" `Quick
            (rejects "1:39: this branch can never be chosen"
               "fun f(n) = match n with | 0x41 -> 1 | 65 -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "an octal pattern covers the same Int in binary" `Quick
            (rejects "1:39: this branch can never be chosen"
               "fun f(n) = match n with | 0o17 -> 1 | 0b1111 -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "the same large negative integer in two bases" `Quick
            (rejects "3:3: this branch can never be chosen"
               "fun f(n) = match n with\n\
                | -0x1_0000_0000_0000_0001 -> 1\n\
                | - 18446744073709551617 -> 2\n\
                | _ -> 0 end\n\
                main = 1");
          test_case "the earlier integer retains its source spelling" `Quick
            (related "2:3" "-0x8000_0000_0000_0000"
               "matches exactly the same values"
               "fun f(n) = match n with\n\
                | -0x8000_0000_0000_0000 -> 1\n\
                | - 9223372036854775808 -> 2\n\
                | _ -> 0 end\n\
                main = 1");
          test_case "two spellings of the same Int are duplicate branches"
            `Quick
            (hints "remove one of these branches"
               "fun f(n) = match n with | 0x41 -> 1 | 65 -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "Ints are never all listed" `Quick
            (hints
               "no list of numeric patterns covers every number; match the \
                rest with a name or with `_`, as in `| _ -> …`"
               "fun f(n) = match n with | 0 -> 1 | 1 -> 2 end\nmain = 1");
          test_case "an Int inside a constructor that no branch matches" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `Some(1)`"
               "fun f(o) = match o with | Some(0) -> 1 | None -> 2 end\n\
                main = 1");
          test_case "a name covers what is left" `Quick
            (has_signature "f" "fun f(n : a) : a where a : Numeric, a : Eq"
               "fun f(n) = match n with | 0 -> 1 | other -> other end\nmain = 1");
          test_case "every combination covered" `Quick
            (has_type "f" "(Both<Bool, Bool>) -> a"
               (pair_type
              ^ "fun f(p) = match p with | Both(True, _) -> 1 | Both(_, False) \
                 -> 2 | Both(False, True) -> 3 end\n\
                 main = 1"));
          test_case "a branch after a wildcard" `Quick
            (rejects "2:50: this branch can never be chosen"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | _ -> 1 | Circle(r) -> \
                 2 end\n\
                 main = 1"));
          test_case "a branch after a wildcard is told which one hides it"
            `Quick
            (related "2:41" "_"
               "already matches everything this pattern matches"
               (shape_type
              ^ "fun f(s : Shape) : Int = match s with | _ -> 1 | Circle(r) -> \
                 2 end\n\
                 main = 1"));
          test_case "a wildcard after a name" `Quick
            (rejects "1:36: this branch can never be chosen"
               "fun f(o) = match o with | x -> 1 | _ -> 2 end\nmain = 1");
          test_case "the same constructor twice" `Quick
            (rejects "4:5: this branch can never be chosen"
               "fun f(o) =\n\
               \  match o with\n\
               \  | None -> 1\n\
               \  | None -> 2\n\
               \  | Some(_) -> 3\n\
               \  end\n\
                main = 1");
          test_case "the same constructor twice is told where the first is"
            `Quick
            (related "3:5" "None" "matches exactly the same values"
               "fun f(o) =\n\
               \  match o with\n\
               \  | None -> 1\n\
               \  | None -> 2\n\
               \  | Some(_) -> 3\n\
               \  end\n\
                main = 1");
          test_case "the same Int twice" `Quick
            (rejects "1:36: this branch can never be chosen"
               "fun f(n) = match n with | 0 -> 1 | 0 -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "a pattern inside one that came first" `Quick
            (related "2:27" "Some(x)"
               "already matches everything this pattern matches"
               (shape_type
              ^ "fun f(o) = match o with | Some(x) -> 1 | Some(Circle(r)) -> 2 \
                 | None -> 3 end\n\
                 main = 1"));
          test_case "a wildcard after every constructor" `Quick
            (rejects "1:52: this branch can never be chosen"
               "fun f(b) = match b with | True -> 1 | False -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "a wildcard after every constructor is hidden by them all"
            `Quick
            (hints
               "remove this branch; the branches above already match \
                everything it does"
               "fun f(b) = match b with | True -> 1 | False -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "no single location for collective coverage" `Quick
            (has_no_related
               "fun f(b) = match b with | True -> 1 | False -> 2 | _ -> 3 end\n\
                main = 1");
          test_case "a branch of another type is reported before coverage"
            `Quick
            (rejects
               ~related:("1:35", "1", "this branch is a number")
               "1:47: the branches of a `match` must have the same type, but \
                this one is a Bool"
               "fun f(b) = match b with | True -> 1 | True -> False end\n\
                main = 1");
        ] );
      ( "patterns in a let",
        [
          test_case "a pair is taken apart" `Quick
            (has_signature "sum"
               "fun sum(pair : Pair<a, a>) : a where a : Numeric"
               "fun sum(pair) = let Pair(a, b) = pair in a + b\nmain = 1");
          test_case "each name has the type of its part" `Quick
            (accepts "String"
               "main = let Pair(n, text) = Pair(1, \"one\") in text");
          test_case "the pattern says what the value is" `Quick
            (has_signature "pick"
               "fun pick(pair : Pair<Bool, a>) : a where a : Numeric"
               "fun pick(pair) = let Pair(a, b) = pair in if a then b else b + 1\n\
                main = 1");
          test_case "a type with one constructor that the program declares"
            `Quick
            (has_signature "to_int" "fun to_int(id : UserId) : Int"
               "type UserId = UserId(Int)\n\
                fun to_int(id) = let UserId(n) = id in n\n\
                main = 1");
          test_case "the data of a constructor by its names" `Quick
            (has_signature "norm" "fun norm(point : Point) : Float"
               "type Point = Point(x : Float, y : Float)\n\
                fun norm(point) = let Point(x, y = up) = point in x * x + up * \
                up\n\
                main = 1");
          test_case "a pattern inside a pattern" `Quick
            (has_signature "f"
               "fun f(nested : Pair<Pair<a, b>, a>) : a where a : Numeric"
               "fun f(nested) = let Pair(Pair(a, _), c) = nested in a + c\n\
                main = 1");
          test_case "a type with a parameter keeps it" `Quick
            (signatures
               [
                 "type Box<a> = Box(value : a)\n# derives Eq where a : Eq";
                 "fun open(box : Box<a>) : a";
                 "main : Pair<Int, String>";
               ]
               "type Box<a> = Box(value : a)\n\
                fun open(box) = let Box(value) = box in value\n\
                main = Pair(open(Box(value = 1)), open(Box(value = \"a\")))");
          test_case "a binding below uses the names" `Quick
            (accepts "List<Int>"
               "main =\n\
               \  let\n\
               \    Pair(a, b) = Pair(1, 2)\n\
               \    Pair(c, d) = Pair(a + b, a - b)\n\
               \    total = c + d\n\
               \  in\n\
               \  [a, b, c, d, total]");
          test_case "a local function uses the names" `Quick
            (has_signature "f" "fun f(pair : Pair<a, a>) : a where a : Numeric"
               "fun f(pair) = let Pair(a, b) = pair fun add(n) = n + a in add(b)\n\
                main = 1");
          test_case "an fn uses the names" `Quick
            (has_signature "f"
               "fun f(pair : Pair<a, a>) : () -> a where a : Numeric"
               "fun f(pair) = let Pair(a, b) = pair in fn () -> a + b\nmain = 1");
          test_case "a field of a name from the pattern is read" `Quick
            (has_signature "f" "fun f(pair : Pair<Point, Float>) : Float"
               "type Point = Point(x : Float, y : Float)\n\
                fun f(pair) = let Pair(point, n) = pair in point.x + n\n\
                main = 1");
          test_case "the value can be a read of a field" `Quick
            (has_signature "f" "fun f(line : Line) : Int"
               "type Line = Line(ends : Pair<Int, Int>)\n\
                fun f(line) = let Pair(low, high) = line.ends in high - low\n\
                main = 1");
          test_case "what the parts are compared with goes into the type" `Quick
            (has_signature "same?" "fun same?(n : a) : Bool where a : Eq"
               "fun same?(n) = let Pair(a, b) = Pair(n, n) in a == b\nmain = 1");
          test_case "a constructor with its module" `Quick
            (accepts "Int" "main = let Pair.Pair(a, b) = Pair(1, 2) in a + b");
          test_case "in a function that calls itself" `Quick
            (has_signature "go"
               "fun go(pairs : List<Pair<a, a>>, total : a) : a where a : \
                Numeric"
               "fun go(pairs, total) =\n\
               \  match pairs with\n\
               \  | [] -> total\n\
               \  | pair :: rest -> let Pair(a, b) = pair in go(rest, total + \
                a * b)\n\
               \  end\n\
                main = 1");
          test_case "a part that does not fit how it is used" `Quick
            (rejects "1:64: `+` needs a number, but this is a String"
               "fun f(pair : Pair<Int, String>) = let Pair(a, b) = pair in a + b\n\
                main = 1");
          test_case "a use that does not fit the parts" `Quick
            (rejects
               "3:10: argument 1 of `f` must be a Pair<Int, Int>, but this is \
                a Pair<Int, Rational>"
               "fun f(pair) = let Pair(a, b) = pair in a + b\n\
                n = 1\n\
                main = f(Pair(n, 2.5))");
          test_case "a name of a pattern has one type" `Quick
            (rejects
               "1:62: argument 1 of `same` must be a number, but this is a \
                String"
               "fun f(pair) = let Pair(same, _) = pair in Pair(same(1), \
                same(\"a\"))\n\
                main = 1");
          test_case "a name of a pattern has one type, and gets a hint" `Quick
            (hints
               "`same` has no annotation, so its type comes from how it is \
                used, and an earlier use made it a function of type `(Int) -> \
                a`"
               "fun f(pair) = let Pair(same, _) = pair in Pair(same(1), \
                same(\"a\"))\n\
                main = 1");
          test_case "a value that the pattern does not take apart" `Quick
            (rejects
               "1:16: `Pair` is a constructor of `Pair`, but the value matched \
                here is a number"
               "fun f(n) = let Pair(a, b) = n + 1 in a + b\nmain = 1");
          test_case "too many parts" `Quick
            (rejects "1:19: `Pair` takes 2 arguments, but this pattern has 3"
               "fun f(pair) = let Pair(a, b, c) = pair in a\nmain = 1");
          test_case "a constructor that does not exist" `Quick
            (rejects "1:19: there is no constructor named `Both`"
               "fun f(pair) = let Both(a, b) = pair in a\nmain = 1");
          test_case "a field that is left out" `Quick
            (rejects "2:20: this pattern leaves out the field `y` of `Point`"
               "type Point = Point(x : Float, y : Float)\n\
                fun f(point) = let Point(x) = point in x\n\
                main = 1");
          test_case "a field that is left out gets a hint" `Quick
            (hints "write `_` for a field that is not used: `Point(x, _)`"
               "type Point = Point(x : Float, y : Float)\n\
                fun f(point) = let Point(x) = point in x\n\
                main = 1");
          test_case "the names are not in scope in the value" `Quick
            (rejects "1:37: there is no value named `b` in scope"
               "fun f(pair) = let Pair(a, b) = Pair(b, a) in a\nmain = 1");
          test_case "the names are not in scope after the block" `Quick
            (rejects "1:46: there is no value named `b` in scope"
               "fun f(pair) = (let Pair(a, b) = pair in a) + b\nmain = 1");
          test_case "a name that ends in a question mark" `Quick
            (rejects
               "1:24: `empty?` is a name in a pattern, and only the name of a \
                function can end in `?`"
               "fun f(pair) = let Pair(empty?, b) = pair in b\nmain = 1");
        ] );
      ( "assertions",
        [
          test_case "the condition must be a Bool" `Quick
            (rejects
               "1:19: the condition of an `assert` must be a Bool, but this is \
                a number"
               "main = let assert 42 in True");
          test_case "even False doesn't excuse a type error" `Quick
            (rejects "1:32: `+` needs a number, but this is a Bool"
               "main = let assert False in 1 + True");
          test_case "only the condition contributes requirements" `Quick
            (has_signature "keep"
               "fun keep(x : a, test : (a) uses e -> Bool) uses e : a where a \
                : Eq"
               "fun keep(x, test) = let assert test(x) assert x == x in x\n\
                main = 1");
          test_case "a pure signature still rules out an operation" `Quick
            (rejects "2:31: this call needs `Time`"
               (clock
              ^ "fun test() : Int = let assert now() == 1 in 0\nmain = 0"));
          test_case "a skipped condition still contributes its effects" `Quick
            (has_signature "run"
               "fun run() uses Time : Option<a> where a : Numeric"
               (clock
              ^ "fun run() = let Some(_) <- None assert now() == 1 in Some(2)\n\
                 main = 0"));
          test_case "a condition can settle an earlier binding's type" `Quick
            (has_signature "keep" "fun keep(ok : Bool, x : a) : a"
               "fun keep(ok, x) = let flag = ok assert flag in x\n\
                main = keep(True, 42)");
        ] );
      ( "fallible bindings",
        [
          test_case "an Option step can change the type of the success" `Quick
            (has_signature "dimensions"
               "fun dimensions(width : String, height : String) : \
                Option<Pair<Int, Int>>"
               {|fun dimensions(width, height) =
  let Some(w) <- String.to_int(width) Some(h) <- String.to_int(height) in
  Some(Pair(w, h))
main = 0|});
          test_case "only the error is shared, and only within one call" `Quick
            (signatures
               [
                 "fun pair_results(first : Result<a, b>, second : Result<c, \
                  b>) : Result<Pair<a, c>, b>";
                 "one : Result<Pair<Int, String>, Bool>";
                 "main : Result<Pair<Char, Bool>, Unit>";
               ]
               {|fun pair_results(first, second) =
  let Ok(left) <- first Ok(right) <- second in Ok(Pair(left, right))
one : Result<Pair<Int, String>, Bool> = pair_results(Ok(1), Err(False))
main : Result<Pair<Char, Bool>, Unit> = pair_results(Err(Unit), Ok(True))|});
          test_case "a step says what the answer after in has to be" `Quick
            (has_signature "next"
               "fun next(value : Result<a, b>, f : (a) uses e -> Result<c, b>) \
                uses e : Result<c, b>"
               "fun next(value, f) = let Ok(x) <- value in f(x)\nmain = 1");
          test_case "the success can itself be an Option" `Quick
            (has_signature "join"
               "fun join(value : Option<Option<a>>) : Option<a>"
               "fun join(value) = let Option.Some(x) <- value in x\nmain = 1");
          test_case "a success can name nothing, with or without a type" `Quick
            (has_signature "both"
               "fun both(first : Result<Unit, a>, second : Result<b, a>) : \
                Result<Unit, a>"
               "fun both(first, second) = let Ok(Unit) <- first Ok(_) <- \
                second in Ok(Unit)\n\
                main = 1");
          test_case "a pair inside a success, and a qualified constructor"
            `Quick
            (has_signature "keep"
               "fun keep(input : Result<Pair<a, Unit>, b>) : Result<a, b>"
               "fun keep(input) = let Result.Ok(Pair(x, Unit)) <- input in Ok(x)\n\
                main = 1");
          test_case "a local fun is generic but not in what the step gives it"
            `Quick
            (has_signature "both"
               "fun both(value : Option<a>) : Option<Pair<Pair<a, b>, Pair<a, \
                Bool>>> where b : Numeric"
               {|fun both(value) =
  let
    Some(x) <- value
    fun with_x(y) = Pair(x, y)
    first = with_x(1)
    Some(other) <- Some(with_x(True))
  in
  Some(Pair(first, other))
main = 0|});
          test_case "a field and a comparison still settle the types" `Quick
            (has_signature "same"
               "fun same(value : Option<Box<a>>, other : a) : Option<Bool> \
                where a : Eq"
               "type Box<a> = Box(item : a)\n\
                fun same(value, other) = let Some(box) <- value in \
                Some(box.item == other)\n\
                main = 1");
          test_case "an inner block answers only for itself" `Quick
            (has_signature "parse"
               "fun parse(input : Result<String, a>) : Result<Int, a>"
               {|fun parse(input) =
  let
    Ok(text) <- input
    half = let Some(n) <- String.to_int(text) in Some(n div 2)
  in
  Ok(Option.with_default(half, ~fallback = 0))
main = 0|});
          test_case "an explicit change of error type" `Quick
            (has_signature "convert"
               "fun convert(value : Result<a, Before>) : Result<a, After>"
               {|type Before = Missing
type After = Bad(Before)
fun convert(value) = let Ok(x) <- value |> Result.map_error(Bad) in Ok(x)
main = 0|});
          test_case "a local pattern can name the fields from another module"
            `Quick
            (files_have_signatures
               [
                 "fun first(value : Option<Points.Point>) : Option<Float>";
                 "main : Option<Float>";
               ]
               (with_points
                  "import Points\n\
                   fun first(value) = let Some(Points.Point(x, _)) <- value in \
                   Some(x)\n\
                   main = first(Some(Points.origin))"));
        ] );
      ( "errors in a fallible binding",
        [
          test_case "another constructor of the same name is no success" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (Choice(..))\n\
                     type Choice<a> = Some(a) | Missing")
               "main.nite:2:12: `<-` takes only the `Some` of `Option` or the \
                `Ok` of `Result` from the standard library"
               [
                 ( "main.nite",
                   "import Bool\n\
                    main = let Bool.Some(n) <- Bool.Some(1) in Some(n)" );
               ]);
          test_case "an inner pattern that misses a success" `Quick
            (rejects
               "1:12: this pattern does not match every success: it leaves out \
                `Ok(None)`"
               "main = let Ok(Some(x)) <- Ok(Some(1)) in Ok(x)");
          test_case "what to match instead" `Quick
            (hints
               "write `Ok(value) <- …` and use a `match` on `value` to handle \
                each case"
               "main = let Ok(Some(x)) <- Ok(Some(1)) in Ok(x)");
          test_case "a missing success inside a pair" `Quick
            (rejects
               "1:12: this pattern does not match every success: it leaves out \
                `Some(Pair(False, _))`"
               "main = let Some(Pair(True, n)) <- Some(Pair(True, 1)) in \
                Some(n)");
          test_case "a list inside a success" `Quick
            (rejects
               "1:12: this pattern does not match every success: it leaves out \
                `Ok([])`"
               "main = let Ok(n :: _) <- Ok([1]) in Ok(n)");
          test_case "a step with the wrong kind of answer" `Quick
            (rejects
               "1:12: `Some` is a constructor of `Option`, but the value \
                matched here is a Result<Int, a>"
               "main = let Some(n) <- Ok(1) in Some(n)");
          test_case "a step with the wrong constructor gets the right one"
            `Quick
            (hints
               "write `Some(value) <- …` to pass on `None` from this `let`, or \
                use a `match` to handle both cases"
               "main = let Ok(n) <- String.to_int(\"7\") in Ok(n)");
          test_case "an ordinary binding cannot silently pass on an error"
            `Quick
            (hints
               "write `Ok(value) <- …` to pass on `Err(…)` from this `let`, or \
                use a `match` to handle both cases"
               "main = let Ok(n) = Ok(1) in Ok(n)");
          test_case "Unit checks the success payload" `Quick
            (rejects
               "1:15: `Unit` is a constructor of `Unit`, but the value matched \
                here is a number"
               "main = let Ok(Unit) <- Ok(1) in Ok(Unit)");
          test_case "the last expression is not wrapped in Some" `Quick
            (rejects
               "1:20: this step can give `None`, so this `let` must give an \
                Option, but the rest of it gives an Int"
               "main = let Some(n) <- String.to_int(\"7\") in n");
          test_case "the last expression is not wrapped in Ok" `Quick
            (hints
               "give the answer after `in` explicitly, as in `Ok(…)`, or use a \
                `match` to handle `Err(…)` here"
               "main = let Ok(n) <- Ok(1) in n");
          test_case "two different kinds of failure" `Quick
            (rejects
               "1:18: this step can give `Err(…)`, so this `let` must give a \
                Result, but the rest of it gives an Option<Int>"
               "main = let Ok(n) <- Ok(1) Some(m) <- Some(n) in Some(m)");
          test_case "the choice between None and Err is the caller's" `Quick
            (hints
               "`<-` never turns an `Option` into a `Result` or a `Result` \
                into an `Option`; use a `match` to say what the failure means"
               "main = let Some(n) <- Some(1) in Ok(n)");
          test_case "two steps with different errors" `Quick
            (rejects
               "5:11: this step has error type `Missing`, but the rest of this \
                `let` has error type `Invalid`"
               {|type Missing = Absent
type Invalid = Bad
fun f(a : Result<Int, Missing>, b : Result<Bool, Invalid>) =
  let
    Ok(n) <- a
    Ok(flag) <- b
  in
  Ok(Pair(n, flag))
main = 0|});
          test_case "the error name is the one the file writes" `Quick
            (files_reject
               "main.nite:4:9: this step has error type `Source.Error`, but \
                the rest of this `let` has error type `Error`"
               [
                 ( "Input.nite",
                   "module Input exposing (Error, read)\n\
                    type Error = Missing\n\
                    fun read() : Result<Int, Error> = Err(Missing)" );
                 ( "main.nite",
                   "import Input as Source\n\
                    type Error = Invalid\n\
                    main = let\n\
                   \  Ok(n) <- Source.read()\n\
                    in if n < 0 then Err(Invalid) else Ok(n)" );
               ]);
          test_case "the body can fail differently too" `Quick
            (hints
               "`<-` passes the error on unchanged; use `Result.map_error` to \
                change it, or handle it with a `match`"
               "main = let Ok(_) <- Err(1) in Err(False)");
          test_case "a name is not in scope in its own step" `Quick
            (rejects "1:28: there is no value named `n` in scope"
               "main = let Some(n) <- Some(n) in Some(n)");
          test_case "two steps cannot give a part the same name" `Quick
            (rejects "1:36: `n` is already defined"
               "main = let Some(n) <- Some(1) Some(n) <- Some(2) in Some(n)");
          test_case "a name is not generic" `Quick
            (rejects
               "1:50: argument 1 of `f` must be a number, but this is a Bool"
               "fun g(x) = let Some(f) <- x in Some(Pair(f(1), f(True)))\n\
                main = 1");
        ] );
      ( "a pattern in a let matches every value",
        [
          test_case "a constructor of a type that has another" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `None`"
               "fun f(list) = let Some(n) = List.first(list) in n\nmain = 1");
          test_case "a constructor of a type that has another gets a hint"
            `Quick
            (hints
               "write `Some(value) <- …` to pass on `None` from this `let`, or \
                use a `match` to handle both cases"
               "fun f(list) = let Some(n) = List.first(list) in n\nmain = 1");
          test_case "the first of several constructors" `Quick
            (rejects
               "2:20: this pattern does not match every value: it leaves out \
                `Square(_)`"
               "type Shape = Circle(Float) | Square(Float) | Dot\n\
                fun f(shape) = let Circle(r) = shape in r\n\
                main = 1");
          test_case "such a constructor inside the pattern" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(None, _)`"
               "fun f(pair) = let Pair(Some(a), b) = pair in a\nmain = 1");
          test_case "True inside the pattern" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(False, _)`"
               "fun f(pair) = let Pair(True, n) = pair in n\nmain = 1");
          test_case "a number inside the pattern" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(1, _)`"
               "fun f(pair) = let Pair(0, n) = pair in n\nmain = 1");
          test_case "a string inside the pattern" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(\"\", _)`"
               "fun f(pair) = let Pair(\"a\", n) = pair in n\nmain = 1");
          test_case "a list inside the pattern" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(_ :: _, _)`"
               "fun f(pair) = let Pair([], n) = pair in n\nmain = 1");
          test_case "a first element and the rest" `Quick
            (rejects
               "1:20: this pattern does not match every value: it leaves out \
                `[]`"
               "fun f(pairs) = let Pair(a, b) :: _ = pairs in a\nmain = 1");
          test_case "a type that has grown a second constructor" `Quick
            (rejects
               "2:17: this pattern does not match every value: it leaves out \
                `Guest`"
               "type Id = UserId(Int) | Guest\n\
                fun f(id) = let UserId(n) = id in n\n\
                main = 1");
          test_case "a type with one constructor inside one with one" `Quick
            (has_signature "f" "fun f(wrapped : Wrapped) : Int"
               "type UserId = UserId(Int)\n\
                type Wrapped = Wrapped(id : UserId, count : Int)\n\
                fun f(wrapped) = let Wrapped(id = UserId(n), count) = wrapped \
                in n + count\n\
                main = 1");
        ] );
      ( "no shadowing in a pattern in a let",
        [
          test_case "a name twice in one pattern" `Quick
            (rejects "1:27: `a` is already defined"
               "fun f(pair) = let Pair(a, a) = pair in a\nmain = 1");
          test_case "a name twice in one pattern gets a hint" `Quick
            (hints "give this part another name"
               "fun f(pair) = let Pair(a, a) = pair in a\nmain = 1");
          test_case "the name of a parameter" `Quick
            (rejects "1:27: `a` is already defined"
               "fun f(pair, a) = let Pair(a, b) = pair in a + b\nmain = 1");
          test_case "the name of a binding above" `Quick
            (rejects "1:30: `a` is already defined"
               "fun f(pair) = let a = 1 Pair(a, b) = pair in a\nmain = 1");
          test_case "the name of a pattern above" `Quick
            (rejects "1:42: `a` is already defined"
               "fun f(pair) = let Pair(a, b) = pair Pair(a, c) = pair in a\n\
                main = 1");
          test_case "a binding below with a name of the pattern" `Quick
            (rejects "1:37: `a` is already defined"
               "fun f(pair) = let Pair(a, b) = pair a = 1 in a\nmain = 1");
          test_case "a binding below gets the hint of a binding" `Quick
            (hints "give this definition a different name"
               "fun f(pair) = let Pair(a, b) = pair a = 1 in a\nmain = 1");
          test_case "the name of a top-level value" `Quick
            (rejects "2:24: `total` is already defined"
               "total = 1\n\
                fun f(pair) = let Pair(total, b) = pair in total + b\n\
                main = 1");
          test_case "a field on its own that a parameter is named after" `Quick
            (rejects "2:29: `x` is already defined"
               "type Point = Point(x : Float, y : Float)\n\
                fun f(point, x) = let Point(x, y) = point in x + y\n\
                main = 1");
          test_case "a field on its own gets the hint of a field" `Quick
            (hints "give the field's value another name, as in `x = other`"
               "type Point = Point(x : Float, y : Float)\n\
                fun f(point, x) = let Point(x, y) = point in x + y\n\
                main = 1");
          test_case "the same name in two blocks is two values" `Quick
            (has_signature "f" "fun f(pair : Pair<a, a>) : a where a : Numeric"
               "fun f(pair) = (let Pair(a, _) = pair in a) + (let Pair(_, a) = \
                pair in a)\n\
                main = 1");
        ] );
      ( "patterns in a let across modules",
        [
          test_case "a constructor that an import lists" `Quick
            (files_have_signatures
               [ "fun norm(point : Point) : Float"; "main : Float" ]
               (with_points
                  "import Points exposing (Point(..))\n\
                   fun norm(point) = let Point(x, y) = point in x * x + y * y\n\
                   main = norm(Point(x = 3.0, y = 4.0))"));
          test_case "a constructor with its module" `Quick
            (files_have_signatures
               [ "fun norm(point : Points.Point) : Float"; "main : Int" ]
               (with_points
                  "import Points\n\
                   fun norm(point) = let Points.Point(x, y) = point in x * x + \
                   y * y\n\
                   main = 1"));
          test_case "a constructor that the module keeps" `Quick
            (files_reject
               "main.nite:2:28: the constructor `Hidden` is private to `Points`"
               (with_points
                  "import Points\n\
                   fun f(hidden) = let Points.Hidden(n) = hidden in n\n\
                   main = 1"));
        ] );
      ( "Bool is a declared type",
        [
          test_case "its constructors are matched" `Quick
            (accepts "Int"
               "main = match 1 < 2 with | True -> 1 | False -> 0 end");
          test_case "a comparison builds one" `Quick
            (accepts "Bool" "main = match 1 with | 0 -> True | _ -> 1 < 2 end");
          test_case "an if takes one apart" `Quick
            (accepts "Int"
               "main = if (match 1 with | 0 -> True | _ -> False end) then 1 \
                else 2");
          test_case "it has no type arguments" `Quick
            (rejects "1:5: `Bool` takes no type arguments, but this gives it 1"
               "x : Bool<Int> = True\nmain = 1");
          test_case "it is not printed among the declarations" `Quick
            (signatures [ "main : Bool" ] "main = True");
        ] );
      ( "comparing declared types",
        [
          test_case "equal" `Quick
            (accepts "Bool" (shape_type ^ "main = Circle(1.0) == Circle(1.0)"));
          test_case "not equal" `Quick (accepts "Bool" "main = Some(1) /= None");
          test_case "the other side says what a constructor without data is"
            `Quick
            (accepts "Bool" "main = None == Some(1)");
          test_case "an annotation says what is compared" `Quick
            (has_type "is_empty" "(Tree<Int>) -> Bool"
               (tree_type
              ^ "fun is_empty(tree : Tree<Int>) : Bool = tree == Leaf\n\
                 main = is_empty(Leaf)"));
          test_case "a constructor says what is compared" `Quick
            (has_signature "f"
               "fun f(o : Option<a>) : Bool where a : Numeric, a : Eq"
               "fun f(o) = o == Some(1)\nmain = f(None)");
          test_case "a nested declared type" `Quick
            (accepts "Bool"
               (shape_type ^ "main = Some(Circle(1.0)) == Some(Circle(1.0))"));
          test_case "a type that nothing settles" `Quick
            (rejects "2:30: `==` needs a type for `a` in `Tree<a>`"
               (tree_type
              ^ "fun f() = let tree = Leaf in tree == Leaf\nmain = 1"));
          test_case "a type that nothing settles is told to say or to match"
            `Quick
            (hints
               "give one side a type in `f`, for example `tree : Tree<Int>`, \
                or use `match` instead"
               (tree_type
              ^ "fun f() = let tree = Leaf in tree == Leaf\nmain = 1"));
          test_case "a type that nothing settles, with the name on the right"
            `Quick
            (hints
               "give one side a type, for example `tree : Tree<Int>`, or use \
                `match` instead"
               (tree_type ^ "main = let tree = Leaf in Leaf == tree"));
          test_case "two constructors without data" `Quick
            (rejects "1:8: `==` needs a type for `a` in `Option<a>`"
               "main = None == None");
          test_case "two constructors without data are told to match" `Quick
            (hints
               "give one side a type, for example `x : Option<Int> = None`, or \
                use `match` instead"
               "main = None == None");
          test_case "several types that nothing settles" `Quick
            (rejects
               "2:8: `/=` needs types for `a` and `b` in `Both<Option<a>, \
                Option<b>>`"
               (pair_type ^ "main = Both(None, None) /= Both(None, None)"));
          test_case "a type variable inside a declared type" `Quick
            (rejects "1:49: `==` needs `t : Eq` to compare `Option<t>` values"
               "fun same(a : Option<t>, b : Option<t>) : Bool = a == b\n\
                main = 1");
          test_case "a type variable inside a declared type gets a hint" `Quick
            (hints "add `where t : Eq` to the signature of `same`"
               "fun same(a : Option<t>, b : Option<t>) : Bool = a == b\n\
                main = 1");
          test_case "a type variable inside a constructor" `Quick
            (rejects "1:33: `==` needs `t : Eq` to compare `Option<t>` values"
               "fun same(a : t, b : t) : Bool = Some(a) == Some(b)\nmain = 1");
          test_case "equality asks for stored data, not every parameter" `Quick
            (has_signature "matches?"
               "fun matches?(x : Marked<a, b>, y : b) : Bool where b : Eq"
               (marked ^ "fun matches?(x, y) = x == Here(y)\nmain=1"));
          test_case "no evidence needed for an undetermined marker" `Quick
            (accepts "Bool" (marked ^ "main = Here(1) == Here(2)"));
          test_case "a function as marker through a concrete field" `Quick
            (accepts "Bool"
               (marked
              ^ "type Entry = Entry(Marked<() -> Int, String>)\n\
                 main = List.contains?([Entry(Here(\"a\"))], \
                 ~element=Entry(Here(\"b\")))"));
          test_case "a function as payload still needs equality" `Quick
            (hints
               "`Eq` for `Marked<p, a>` needs `a : Eq`; functions don't \
                support equality; compare their results instead"
               (marked ^ "main = Here(fn () -> 0) == Here(fn () -> 0)"));
          test_case "mutual recursion propagates requirements by position"
            `Quick
            (has_signature "matches?"
               "fun matches?(x : Left<a, b, c>, y : a) : Bool where a : Eq, b \
                : Eq"
               "type Left<u,v,w> = Stop(u) | Next(Right<w, v, u>)\n\
                type Right<p,q,r> = Back(Left<q, r, List<p>>)\n\
                fun matches?(x, y) = x == Stop(y)\n\
                main=1");
          test_case "a function becomes a payload after two substitutions"
            `Quick
            (rejects "2:8: `==` can't compare values of type `Turn<Int, a>`"
               "type Turn<a,b> = End(a) | Next(Turn<b, () -> a>)\n\
                main = End(0) == End(0)");
          test_case "a type that carries a function" `Quick
            (rejects "2:42: `==` can't compare values of type `Handler`"
               (handler_type
              ^ "fun f(a : Handler, b : Handler) : Bool = a == b\nmain = 1"));
          test_case "a type that carries a function is told which constructor"
            `Quick
            (hints
               "the `Handler` constructor can hold functions; compare their \
                results instead"
               (handler_type
              ^ "fun f(a : Handler, b : Handler) : Bool = a == b\nmain = 1"));
          test_case "a type that carries a function in one constructor" `Quick
            (hints
               "the `Link` constructor can hold a function; use `match` to \
                check which constructor you have"
               "type Chain = End | Link((Int) -> Int, Chain)\nmain = End == End");
          test_case "a type that carries a type that carries a function" `Quick
            (rejects "3:25: `/=` can't compare values of type `Box`"
               (handler_type
              ^ "type Box = Box(Handler) | Empty\n\
                 fun f(a : Box) : Bool = a /= Empty\n\
                 main = 1"));
          test_case
            "a type that carries a type that carries a function is told the \
             path"
            `Quick
            (hints
               "the `Box` constructor can contain a value of type `Handler`, \
                which can hold a function"
               (handler_type
              ^ "type Box = Box(Handler) | Empty\n\
                 fun f(a : Box) : Bool = a /= Empty\n\
                 main = 1"));
          test_case "a type that carries a function, declared afterwards" `Quick
            (rejects "1:25: `==` can't compare values of type `Box`"
               ("fun f(a : Box) : Bool = a == Empty\n\
                 type Box = Box(Handler) | Empty\n" ^ handler_type ^ "main = 1"
               ));
          test_case "a type applied to a function type" `Quick
            (rejects
               "1:42: `==` can't compare values of type `Option<(Int) -> Int>`"
               "fun f(a : Option<(Int) -> Int>) : Bool = a == None\nmain = 1");
          test_case "a type applied to a function type gets a hint" `Quick
            (hints
               "functions don't support equality; compare their results instead"
               "fun f(a : Option<(Int) -> Int>) : Bool = a == None\nmain = 1");
          test_case "a type applied to a type that carries a function" `Quick
            (rejects "2:37: `==` can't compare values of type `Option<Handler>`"
               (handler_type
              ^ "fun f(a : Option<Handler>) : Bool = a == None\nmain = 1"));
          test_case "a function found on the right" `Quick
            (rejects "2:23: `==` can't compare values of type `Option<Handler>`"
               (handler_type
              ^ "fun f(a) = Some(a) == Some(Handler(fn (x) -> x))\nmain = 1"));
          test_case "a parameter that is a function can still be held" `Quick
            (accepts "Bool"
               ("type Parser<a> = Parser((Int) -> a) | Fixed(a)\n"
              ^ "main = 1 == 1"));
          test_case "a type whose parameter is used in a function" `Quick
            (rejects "2:8: `==` can't compare values of type `Parser<Int>`"
               ("type Parser<a> = Parser((Int) -> a) | Fixed(a)\n"
              ^ "main = Fixed(1) == Fixed(1)"));
          test_case "two types" `Quick
            (rejects
               "2:23: `==` compares two values of the same type, but the left \
                side is a Shape and the right side is a number"
               (shape_type ^ "main = Circle(1.0) == 1"));
          test_case "one type applied to two types" `Quick
            (rejects
               "1:19: `==` compares two values of the same type, but the left \
                side is an Option<Int> and the right side is an Option<Float>"
               "main = Some(i) == Some(f)\ni = 1\nf : Float = 1.5");
          test_case "an order" `Quick
            (rejects
               "2:8: `<` needs a type that implements `Comparable`, but this \
                is a Shape"
               (shape_type ^ "main = Circle(1.0) < Circle(2.0)"));
          test_case "an order can be given by the type's module" `Quick
            (hints
               "compare what is inside, or declare `implement Comparable for \
                Shape = compare` in the module that declares the type"
               (shape_type ^ "main = Circle(1.0) < Circle(2.0)"));
          test_case "an order on an opaque type is not told to match" `Quick
            (hints
               "the constructors of `Set` are not in scope here; use a \
                comparison function or compare keys of type `Int`, `Rational`, \
                `Float`, `Char` or `String`"
               "import Set exposing (Set)\n\
                fun earlier(a : Set<Int>, b : Set<Int>) = a < b\n\
                main = 0");
          test_case "an order of a type with a parameter" `Quick
            (rejects
               "1:8: `>=` needs a type that implements `Comparable`, but this \
                is an Option<Int>"
               "main = Some(1) >= None");
          test_case "an order of Bools gets no hint" `Quick
            (has_no_hint "main = True < False");
          test_case "each comparison has its own type" `Quick
            (comparisons
               [
                 "== Shape";
                 "== Int";
                 "/= Bool";
                 "== Rational";
                 "/= Option.Option<Int>";
               ]
               (shape_type
              ^ "fun f(a : Shape, b : Shape) : Bool =\n\
                \  a == b and 1 == 1 and True /= False and 1.5 == 1.5\n\
                 main = f(Circle(1.0), Circle(1.0)) and Some(1) /= None"));
          test_case "a comparison constrained by its right side" `Quick
            (comparisons [ "== Option.Option<a>" ]
               "fun f(o) = o == Some(1)\nmain = f(None)");
          test_case "numbers and Bools" `Quick
            (comparisons [ "== Int"; "== Bool" ]
               "fun f(a, b : Int) = a == b\nmain = f(1, 2) == True");
        ] );
      ( "numeric operators",
        [
          test_case "generalize before defaulting, even without literals" `Quick
            (signatures
               [
                 "fun square(x : a) : a where a : Numeric";
                 "fun half(x : a) : Rational where a : Exact";
                 "fun offset(x : a) : a where a : Exact";
                 "empty : List<Int>";
                 "exact : Bool";
                 "approximate : Float";
                 "main : Pair<Bool, Float>";
               ]
               {|fun square(x) = x * x
fun half(x) = x / 2
fun offset(x) = x + 9007199254740993
empty = List.map([], square)
exact = 0.1 + 0.2 == 0.3
approximate : Float = 0.1 + 0.2
main = Pair(exact, approximate)|});
          test_case "one representation for arithmetic, independent divisors"
            `Quick
            (signatures
               [
                 "fun rise(x : a, n : Int) : a where a : Numeric";
                 "fun subtract(x : a, y : a) : a where a : Numeric";
                 "fun exact(x : a, y : b) : Rational where a : Exact, b : \
                  Exact, b : Eq";
                 "fun ratio(x : a, y : b) : Float where a : Numeric, b : \
                  Numeric";
                 "main : Pair<Rational, Float>";
               ]
               {|fun rise(x, n) = let assert n >= 0 in x ^ n
fun subtract(x, y) = x - y
fun exact(x, y) = let assert y /= 0 in x / y
fun ratio(x, y) = x /. y
main = Pair(exact(1, 1.5), ratio(1.5, 1))|});
          test_case "an exact use strengthens numeric without losing fractional"
            `Quick
            (signatures
               [
                 "fun halves(x : a) : Pair<Rational, Float> where a : Exact";
                 "fun step(x : a) : Pair<Rational, Float> where a : \
                  Fractional, a : Exact";
                 "main : Pair<Rational, Float>";
               ]
               {|fun halves(x) = Pair(x / 2, x /. 2)
fun step(x) = halves(x + 0.5)
main = step(1)|});
          test_case "all three promises support arithmetic" `Quick
            (accepts "Pair<Rational, Rational>"
               {|fun squared(x : a) : a where a : Numeric = x * x
fun neg(x : a) : a where a : Fractional = -x
fun exact(x : a) : a where a : Exact = x + x
main = Pair(squared(0.5), neg(exact(3)))|});
          test_case "division doesn't require promotion" `Quick
            (accepts "Pair<Pair<Rational, Rational>, Pair<Float, Float>>"
               {|i = 1
q = 1.0
f : Float = 1
main = Pair(Pair(i / q, q / i), Pair(i /. f, f /. q))|});
          test_case "a wide integer narrows the promise" `Quick
            (rejects
               "1:47: this integer literal needs `a : Exact` because a Float \
                can't represent it exactly"
               "fun offset(x : a) : a where a : Numeric = x + 9007199254740993\n\
                main = 1");
          test_case "an existing quantity needs explicit conversion" `Quick
            (rejects
               "3:16: `*` needs two numbers of the same type, but the left \
                side is a Rational and the right side is an Int"
               "price = 1.5\nquantity = 2\nmain = price * quantity");
          test_case "neither exact nor approximate values promote" `Quick
            (rejects
               "3:8: `-` needs two numbers of the same type, but the left side \
                is a Rational and the right side is a Float"
               "q = 1.0\nx : Float = 2\nmain = q - x");
          test_case "two independent promises don't guarantee one type" `Quick
            (rejects
               "1:62: `+` needs two numbers of the same type, but the left \
                side is a value of type `a` and the right side is a value of \
                type `b`"
               "fun f(x : a, y : b) : a where a : Numeric, b : Numeric = x + y\n\
                main = 1");
          test_case "a Float is never exact, even for an integral value" `Quick
            (rejects "2:8: `/` needs an exact number, but this is a Float"
               "f : Float = 2\nmain = f / 2");
          test_case "a generic exact quotient rejects a Float too" `Quick
            (rejects
               "3:13: argument 1 of `half` must be an exact number, but this \
                is a Float"
               "fun half(x) = x / 2\nf : Float = 0.2\nmain = half(f)");
          test_case "an annotated Float result doesn't change /" `Quick
            (rejects
               "1:16: `main` is annotated as a Float, but its definition is a \
                Rational"
               "main : Float = 1 / 3");
          test_case "an exponent is an Int, not an independent number" `Quick
            (rejects "3:12: `^` needs an Int exponent, but this is a Float"
               "n = 2\nx : Float = 2\nmain = n ^ x");
        ] );
      ( "arithmetic preconditions",
        [
          test_case "proofs don't change the signatures" `Quick
            (signatures
               [
                 "fun gcd(a : Int, b : Int) : Int";
                 "fun dampen(x : Int) : Rational";
                 "fun share(total : a, count : Int) : Option<Rational> where a \
                  : Exact";
                 "fun raise_to(x : a, n : Int) : a where a : Numeric";
                 "main : Int";
               ]
               {|fun gcd(a : Int, b : Int) : Int = if b == 0 then a else gcd(b, a mod b)
fun dampen(x : Int) = 1 / (x * x + 1)
fun share(total, count : Int) =
  match count with | 0 -> None | n -> Some(total / n) end
fun raise_to(x, n : Int) = let assert n >= 0 in x ^ n
main = 1|});
          test_case "constants are checked in initialization order" `Quick
            (accepts "Rational"
               {|main = 1 / unit
unit = -scale * steps
steps = alias
alias = 2.0 ^ 100
scale = 1.0e-400|});
          test_case "constant signs cross imports, not private alias names"
            `Quick
            (files_have_signatures
               [
                 "fun per_second(n : Int) : Rational";
                 "main : Pair<Rational, Int>";
               ]
               [
                 ( "Config.nite",
                   {|module Config exposing (rate, per_day)
rate = 1.08
per_day = seconds
seconds = 24 * 60 * 60|}
                 );
                 ( "Units.nite",
                   {|module Units exposing (price, day)
import Config exposing (per_day)
price = 100 / Config.rate
day = per_day|}
                 );
                 ( "main.nite",
                   {|import Units as U exposing (day)
fun per_second(n) = if n >= day then U.price / n else 0
main = Pair(1 / U.price, 1000000 div U.day)|}
                 );
               ]);
          test_case "identically named constants have distinct signs" `Quick
            (files_reject "main.nite:3:28: the divisor of `/` is zero"
               [
                 ("Config.nite", "module Config exposing (rate)\nrate = 1.08");
                 ("Zero.nite", "module Zero exposing (rate)\nrate = 1.0 - 1");
                 ( "main.nite",
                   "import Zero\n\
                    import Config\n\
                    main = (1 / Config.rate) / Zero.rate" );
               ]);
          test_case "an imported call result still needs a check" `Quick
            (files_reject "main.nite:2:12: the divisor of `/` might be zero"
               [
                 ( "Config.nite",
                   "module Config exposing (rate)\n\
                    fun read() = 1.08\n\
                    rate = read()" );
                 ("main.nite", "import Config\nmain = 1 / Config.rate");
               ]);
          test_case "aliases refine the original, including in a capture" `Quick
            (accepts "Rational"
               {|fun once(read : () -> Int) =
  let
    x = read()
    y = x
    z = y
    assert z /= 0
    fun go() = (3 / x) / y
  in go()
main = once(fn () -> 2)|});
          test_case "both orientations and both branches of a comparison" `Quick
            (accepts "List<Int>"
               {|fun a(n) = if 0 == n then 0 else 3 div n
fun b(n) = if n >= 0 then 1 else 2 div n
fun c(n) = if 0 < n then 2 mod n else 1
fun d(n) = if 0 <= n then 1 else 2 div n
fun e(n) = if not (n /= 0) then 0 else 2 div n
main = [a(1), b(0), c(1), d(0), e(-1)]|});
          test_case "guards against positive bounds, including equality" `Quick
            (signatures
               [
                 "fun share(total : a, n : Int) : Option<Rational> where a : \
                  Exact";
                 "fun reciprocal(n : a) : Rational where a : Exact, a : \
                  Comparable";
                 "fun quarter(n : Int) : Rational";
                 "main : Int";
               ]
               {|fun share(total, n : Int) = if n >= 1 then Some(total / n) else None
fun reciprocal(n) = if n > 5 then 1 / n else 0
fun quarter(n : Int) = let assert n == 4 in 1 / n
main = 0|});
          test_case "either operand can supply the bound on either path" `Quick
            (accepts "List<Int>"
               {|fun a(x, y) = if x * x < y then 12 div y else 0
fun b(x, y) = if y < 0 and y >= x then 12 mod x else 0
fun c(n) = if -2 < n then 0 else 12 div n
fun d(n) = if n < 1 then 0 else 12 div n
main = [a(1, 2), b(-2, -1), c(-3), d(2)]|});
          test_case "each bound can establish one way to take a power" `Quick
            (accepts "Rational"
               {|fun f(x : a, n : Int) : a where a : Fractional, a : Comparable =
  if x >= 0.5 or n >= 1 then x ^ n else 0
main = f(0.5, -1)|});
          test_case "differing from a positive value doesn't rule out zero"
            `Quick
            (rejects "1:37: the divisor of `/` might be zero"
               "fun f(x : Int) = if x /= 4 then 1 / x else 0\nmain = 0");
          test_case "a negative lower bound admits zero" `Quick
            (rejects "1:38: the divisor of `/` might be zero"
               "fun f(x : Int) = if x >= -1 then 1 / x else 0\nmain = 0");
          test_case "short circuit and the common sign at a join" `Quick
            (accepts "Bool"
               {|fun f(x) = x /= 0 and 12 div x < 3
fun g(x) = x == 0 or 12 mod x == 0
fun h(x) = if x > 0 or x < 0 then 1 div x else 0
fun k(x) = let assert x /= 0 and 10 div x > 0 in 2 mod x
main = f(h(1)) or g(k(2))|});
          test_case "branch results can agree on a sign but not a value" `Quick
            (accepts "Pair<Int, Int>"
               {|fun f(x) = let y = if x then -1 else 1 in 2 div y
fun g(d) = let n = if d < 0 then -d else d in 3 ^ n
main = Pair(f(True), g(-2))|});
          test_case "the matched value and a pattern name after zero" `Quick
            (accepts "Int"
               {|fun f(n) = match n with | -0 -> 0 | 1 -> 10 mod n | x -> 10 div n + 1 mod x end
main = f(2)|});
          test_case "the remaining pattern can name a computation" `Quick
            (accepts "Rational"
               {|fun f(read : () -> Rational) = match read() with | 0.0 -> 0 | n -> 1 / n end
main = f(fn () -> 3)|});
          test_case "an even power is nonnegative" `Quick
            (accepts "Rational" "fun f(x : Int) = 1 / (1 + x ^ 4)\nmain = f(-1)");
          test_case "check powers after defaulting" `Quick
            (rejects
               "1:12: this exponent is negative, but an Int base needs a \
                nonnegative exponent"
               "main = 2 ^ -1");
          test_case "rational zero has no reciprocal" `Quick
            (rejects "1:8: rational zero cannot be raised to a negative power"
               "main = 0.0 ^ -1");
          test_case "only a Float needs no proof for either operand" `Quick
            (accepts "Pair<Float, Float>"
               "fun f(x : Float, n) = x ^ n\nmain = Pair(f(-0, -1), 0 /. 0)");
          test_case "nonzero is enough when Fractional rules out Int" `Quick
            (signatures
               [
                 "fun inverse(x : a) : a where a : Fractional, a : Eq";
                 "fun third() : a where a : Fractional";
                 "main : Pair<Rational, Rational>";
               ]
               {|fun inverse(x : a) : a where a : Fractional, a : Eq = let assert x /= 0 in x ^ -1
fun third() = 3.0 ^ -1
main = Pair(inverse(3), third())|});
          test_case "both paths satisfy the rational power precondition" `Quick
            (accepts "Pair<Option<Rational>, Rational>"
               {|fun f(x : Rational, n) = if n < 0 and x == 0 then None else Some(x ^ n)
fun g(x : Rational, n) = let assert n >= 0 or x /= 0 in x ^ n
main = Pair(f(0, -1), g(2, -2))|});
          test_case "a guard on a different base doesn't suffice" `Quick
            (rejects
               "1:58: this exponent might be negative when the base is zero"
               "fun f(x : Rational, y, n) = let assert n>=0 or y/=0 in x^n\n\
                main = 0");
          test_case "a caller cannot specialize away a precondition" `Quick
            (rejects
               "1:21: this exponent might be negative, but the base could be \
                an Int"
               "fun pow(x, n) = x ^ n\nmain : Float = pow(2, -1)");
          test_case "Exact admits Int even for a nonzero base" `Quick
            (rejects
               "1:78: this exponent might be negative, but the base could be \
                an Int"
               "fun f(x : a, n : Int) : a where a : Exact, a : Eq = let assert \
                x /= 0 in x ^ n\n\
                main = 0");
          test_case "a negative exponent needs a nonzero rational base" `Quick
            (rejects
               "1:23: this base might be zero, but the exponent is negative"
               "fun f(x : Rational) = x ^ -1\nmain = f(4.0)");
          test_case "an unknown exponent has a checked alternative" `Quick
            (hints
               "check `n >= 0` or use `Numeric.power(…)`; use `assert` only \
                for an internal invariant"
               "fun power(x, n : Int) = x ^ n\nmain = 1");
          test_case "an unknown exact divisor" `Quick
            (rejects "1:36: the divisor of `/` might be zero"
               "fun divide(x : Int, y : Int) = x / y\nmain = 1");
          test_case "suggest the checked operation before an assertion" `Quick
            (hints
               "check `y /= 0` or use `Rational.divide(…)` to handle zero; use \
                `assert` only for an internal invariant"
               "fun divide(x : Int, y : Int) = x / y\nmain = 1");
          test_case "a known zero in a numeric pattern" `Quick
            (rejects "1:44: the divisor of `mod` is zero"
               "fun f(x : Int) = match x with | 0 -> 1 mod x | _ -> 3 end\n\
                main = f(2)");
          test_case "matching a different number leaves zero" `Quick
            (rejects "1:53: the divisor of `div` might be zero"
               "fun f(x : Int) = match x with | 1 -> 0 | n -> 1 div n end\n\
                main = f(2)");
          test_case "facts cannot excuse an incomplete match" `Quick
            (rejects
               "1:33: this `match` does not cover every case: nothing matches \
                `1`"
               "fun f(d) = let assert d /= 0 in match d with | 0 -> 1 end\n\
                main = 1");
          test_case "zero is not positive" `Quick
            (rejects "1:45: the divisor of `div` might be zero"
               "fun f(n : Int) = let assert n >= 0 in 2 div n\nmain = 0");
          test_case "a minus on exact zero" `Quick
            (rejects "1:12: the divisor of `/` is zero" "main = 1 / -0.0");
          test_case "signed literals use their exact values" `Quick
            (accepts "List<Rational>"
               "main = [1 / (0.1 + -0.10000000000000001), 1 / (-1 mod 2)]");
          test_case "equal decimals give a known zero" `Quick
            (rejects "1:12: the divisor of `/` is zero"
               "main = 1 / (1.0 - 1.00)");
          test_case "a negative quotient rounds away from zero" `Quick
            (accepts "Rational"
               "fun f(x : Int) = if x < 0 then 1 / (x div 3) else 0\n\
                main = f(-1)");
          test_case "a positive quotient may round to zero" `Quick
            (rejects "1:36: the divisor of `/` might be zero"
               "fun f(x : Int) = if x > 0 then 1 / (x div 3) else 0\n\
                main = f(1)");
          test_case "a quotient rounded down to zero" `Quick
            (rejects "1:12: the divisor of `/` is zero" "main = 1 / (1 div 2)");
          test_case "a known zero needs no speculative guard" `Quick
            (hints "use a nonzero divisor or handle `None` from `Int.modulo(…)`"
               "main = 1 mod -0");
          test_case "the right of or runs on the false path" `Quick
            (rejects "1:31: the divisor of `mod` is zero"
               "fun f(n) = if n /= 0 or 1 mod n == 0 then 1 else 2\nmain = 1");
          test_case "a later guard cannot protect the assertion itself" `Quick
            (rejects "1:35: the divisor of `div` might be zero"
               "fun f(x : Int) = let assert 1 div x == 2 and x /= 0 in 1 div x\n\
                main = 0");
          test_case "even a statically skipped operation must be checked" `Quick
            (rejects "1:24: the divisor of `mod` is zero"
               "main = False and 1 mod 0 == 0");
          test_case "assert False isn't a proof" `Quick
            (rejects "1:32: the divisor of `/` is zero"
               "main = let assert False in 1 / 0");
          test_case "a contradictory assertion cannot hide a known zero" `Quick
            (rejects "1:41: the divisor of `div` is zero"
               "main = let n = 0 assert n /= 0 in 1 div n");
          test_case "no facts from only one path through or" `Quick
            (rejects "1:46: the divisor of `div` might be zero"
               "fun f(x : Int) = if x > 0 or True then 1 div x else 0\nmain = 0");
          test_case "either result of a conditional can be the divisor" `Quick
            (rejects "1:25: the divisor of `/` might be zero"
               "fun f(x : Int, b) = 1 / (if b then 1 else x)\nmain = 0");
          test_case "both ways to fail a conjunction must be safe" `Quick
            (rejects "1:53: the divisor of `/` might be zero"
               "fun f(x : Int, b) = if x == 0 and b then 0 else 1 / x\nmain = 0");
          test_case "a product of different bindings isn't a square" `Quick
            (rejects "1:25: the divisor of `/` might be zero"
               "fun f(x : Int, y) = 1 / (x * y + 1)\nmain = 0");
          test_case "no facts from a completed branch" `Quick
            (rejects "1:62: the divisor of `/` might be zero"
               "fun f(x : Int) = let y = if x > 0 then 1 div x else 1 in 1 / x\n\
                main = 1");
          test_case "an arbitrary predicate is not a comparison" `Quick
            (rejects "2:39: the divisor of `div` might be zero"
               "fun positive?(x : Int) = x > 0\n\
                fun f(x) = if positive?(x) then 1 div x else 0\n\
                main = f(2)");
          test_case "a guard in the caller is not a proof in the callee" `Quick
            (rejects "1:19: the divisor of `div` might be zero"
               "fun f(x) = 10 div x\n\
                fun g(x) = if x == 0 then 0 else f(x)\n\
                main = g(3)");
          test_case "a second read is a different value" `Quick
            (rejects "1:60: the divisor of `div` might be zero"
               "fun f(read : () -> Int) = let assert read() /= 0 in 10 div \
                read()\n\
                main = 1");
          test_case "two calls do not make a square" `Quick
            (rejects "1:31: the divisor of `/` might be zero"
               "fun f(read : () -> Int) = 1 / (read() * read() + 1)\nmain = 1");
          test_case "a square can be zero" `Quick
            (rejects "1:22: the divisor of `/` might be zero"
               "fun f(x : Int) = 1 / (x * x)\nmain = 1");
          test_case "a nonzero number minus itself is zero" `Quick
            (rejects "1:37: the divisor of `/` is zero"
               "fun f(d) = let assert d /= 0 in 1 / (d - d)\nmain = 1");
        ] );
      ( "checked arithmetic",
        [
          test_case "no extra equality or ordering promise" `Quick
            (signatures
               [
                 "fun checked(x : a, y : b) : Option<Rational> where a : \
                  Exact, b : Exact";
                 "fun power(x : a, y : Int) : Option<a> where a : Numeric";
                 "fun validate(x : a) : Option<NonZero<a>> where a : Exact";
                 "fun get(d : NonZero<a>) : a";
                 "main : Int";
               ]
               {|fun checked(x, y) = Rational.divide(x, y)
fun power(x, y) = Numeric.power(x, y)
fun validate(x) = NonZero.from(x)
fun get(d) = NonZero.value(d)
main = 0|});
          test_case "a later use determines the captured divisor's shape" `Quick
            (signatures
               [
                 "fun f(d : NonZero<a>) : Pair<Rational, a> where a : Exact";
                 "main : Option<Pair<Rational, Int>>";
               ]
               {|fun f(d) = let fun inside() = 1 / d in Pair(inside(), NonZero.value(d))
main = NonZero.from(3) |> Option.map(f)|});
          test_case "two siblings settle a field holding a divisor" `Quick
            (has_signature "f"
               "fun f(box : Box<NonZero<a>>) : Pair<Rational, a> where a : \
                Exact"
               {|type Box<a> = Box(d : a)
fun f(box) =
  let
    fun divide(x) = x / box.d
    fun read() = NonZero.value(box.d)
  in
  Pair(divide(1), read())
main = NonZero.from(3) |> Option.map(fn (d) -> f(Box(d)))|});
          test_case "a field can hold the proof" `Quick
            (accepts "Option<Int>"
               {|type Box = Box(d : NonZero<Int>)
fun f(x,b) = x div b.d
main = NonZero.from(-2) |> Option.map(fn (d) -> f(5,Box(d)))|});
          test_case "the unwrapped value is nonzero too" `Quick
            (accepts "Int"
               {|fun f(d : NonZero<Rational>) = NonZero.value(d) ^ -1
fun g(d : NonZero<Int>) = let x = d |> NonZero.value() in 3 mod x
main = 0|});
          test_case "a private proof can't be forged" `Quick
            (rejects "1:16: the constructor `Checked` is private to `NonZero`"
               "main = NonZero.Checked(0)");
          test_case "a client cannot take a proof apart" `Quick
            (rejects "1:39: the constructor `Checked` is private to `NonZero`"
               "fun f(d : NonZero<Int>) = let NonZero.Checked(x) = d in x\n\
                main = 0");
          test_case "a function called value cannot confer a proof" `Quick
            (rejects "2:34: the divisor of `div` might be zero"
               "fun value(x : NonZero<Int>) = 0\n\
                fun f(d : NonZero<Int>) = 10 div value(d)\n\
                main = 0");
          test_case "a type with the same name is not a proof" `Quick
            (files_reject ~library:[]
               "main.nite:2:12: `/` needs an exact number, but this is a \
                NonZero<Int>"
               [
                 ("main.nite", "type NonZero<a> = Wrap(a)\nmain = 1 / Wrap(0)");
               ]);
          test_case "validation requires an exact operand" `Quick
            (rejects
               "1:21: argument 1 of `NonZero.from` must be an exact number, \
                but this is a Float"
               "main = NonZero.from(0 /. 1)");
          test_case "a validated divisor doesn't need a checked division" `Quick
            (hints
               "use `/` with this divisor for a Rational, or pass \
                `NonZero.value(…)` to keep the Option"
               "fun f(d : NonZero<Int>) = Rational.divide(1, d)\nmain = 1");
          test_case "an integer divisor can be used directly" `Quick
            (hints
               "use `mod` with this divisor for an Int, or pass \
                `NonZero.value(…)` to keep the Option"
               "fun f(d : NonZero<Int>) = Int.modulo(9, d)\nmain = 0");
          test_case "unwrapping still wouldn't give a number" `Quick
            (has_no_hint "fun f(d : NonZero<a>) = d + 1\nmain = 1");
          test_case
            "a wrapper isn't enough to establish an abstract payload's type"
            `Quick
            (hints "only `Int` and `Rational` are exact"
               "fun f(d : NonZero<a>) = Rational.divide(1, d)\nmain = 1");
          test_case "unwrap a validated number for a generic argument" `Quick
            (hints "use `NonZero.value(…)` to get the number for this operation"
               "fun f(d : NonZero<Rational>) = Float.approximate(d)\nmain = 1");
          test_case "approximate division does not accept a validated divisor"
            `Quick
            (hints
               "use `Float.approximate(…)` to allow rounding; \
                `Rational.to_float(…)` returns `None` if it would round"
               "fun f(d : NonZero<Int>) : Float = 7 / d\nmain = 1");
          test_case "the divisor type is not numeric" `Quick
            (rejects "1:27: `+` needs a number, but this is a NonZero<Int>"
               "fun f(d : NonZero<Int>) = d + d\nmain = 0");
          test_case "no unwrapping on the left" `Quick
            (rejects
               "1:27: `/` needs an exact number, but this is a NonZero<Int>"
               "fun f(d : NonZero<Int>) = d / 2\nmain = 0");
          test_case "approximate division doesn't take a proof" `Quick
            (hints "use `NonZero.value(…)` to get the number for this operation"
               "fun f(d : NonZero<Int>) = 1 /. d\nmain = 0");
          test_case "an exponent must be explicitly unwrapped" `Quick
            (hints "use `NonZero.value(…)` to get the number for this operation"
               "fun f(d : NonZero<Int>) = 2 ^ d\nmain = 0");
          test_case "integer remainder still needs an integer" `Quick
            (rejects
               "1:38: `mod` needs an Int on each side, but this is a Rational"
               "fun f(d : NonZero<Rational>) = 1 mod d\nmain = 0");
          test_case "a generic divisor still needs its exact representation"
            `Quick
            (rejects "1:29: `/` needs `a : Exact`"
               "fun f(d : NonZero<a>) = 1 / d\nmain = 0");
        ] );
      ( "numeric literals",
        [
          test_case "generalize functions, not their callers or values" `Quick
            (signatures
               [
                 "fun one() : a where a : Numeric";
                 "fun price() : a where a : Fractional";
                 "fun wide() : a where a : Exact";
                 "whole : Int";
                 "decimal : Rational";
                 "large : Int";
                 "main : Pair<Float, Rational>";
               ]
               {|fun one() = 1
fun price() = 19.99
fun wide() = 9_007_199_254_740_993
whole = one()
decimal = price()
large = wide()
main : Pair<Float, Rational> = Pair(one(), wide())|});
          test_case "default only the counter hidden from a recursive caller"
            `Quick
            (signatures
               [
                 "fun f(n : a) : Bool where a : Numeric, a : Eq";
                 "fun g(n : a, acc : Int) : Bool where a : Numeric, a : Eq";
                 "main : Bool";
               ]
               {|fun f(n) = if n == 0 then True else g(n - 1, 0)
fun g(n, acc) = if acc > 100 then False else f(n)
main = f(10)|});
          test_case "two occurrences in one signature aren't two signatures"
            `Quick
            (has_signature "repeat" "fun repeat(x : Int, y : Int) : Bool"
               {|fun start() = repeat(0, 0)
fun repeat(x, y) = if x == y then True else start()
main = start()|});
          test_case "a decimal shared by only part of a recursive group" `Quick
            (signatures
               [
                 "fun g(n : a, acc : Rational) : Bool where a : Numeric, a : Eq";
                 "fun h(n : a, acc : Rational) : Bool where a : Numeric, a : Eq";
                 "fun f(n : a) : Bool where a : Numeric, a : Eq";
                 "main : Bool";
               ]
               {|fun g(n, acc) = h(n, acc)
fun h(n, acc) = acc <= 1 and f(n)
fun f(n) = if n == 0 then True else g(n - 1, 0.5)
main = f(2.0)|});
          test_case "a hidden numeric element defaults without a literal" `Quick
            (has_signature "g" "fun g(xs : List<Int>) : Bool"
               {|fun f() = g([])
fun g(xs) = List.sum(xs) == List.product(xs) and f()
main = f()|});
          test_case "a late prerequisite decides the recursive default" `Quick
            (has_signature "g" "fun g(x : Rational, xs : List<a>) : Bool"
               {|type Box<a> = Box(a)
implement Eq for Box<a> where a : Fractional = equal?
fun equal?(_, _) = True
fun f() = g(0, [])
fun g(x, xs) = Box(x) == Box(x) or f()
main = f()|});
          test_case "sibling captures pass all their promises to the owner"
            `Quick
            (has_signature "f"
               "fun f(x : a) : Rational where a : Fractional, a : Exact, a : Eq"
               {|fun f(x) =
  let
    fun first() = if x == 0 then 1 else x
    fun second() = 0.5 + first()
  in
  second() / 2
main = f(0.5)|});
          test_case "one variable, even across later local uses" `Quick
            (accepts "Float" "main = let d = 0.1 r = Float.to_int(d) in d");
          test_case "each use of a local function chooses independently" `Quick
            (accepts "Pair<Rational, Float>"
               "main = let fun x() = -1.25 f : Float = x() in Pair(x(), f)");
          test_case "a local value cannot take two representations" `Quick
            (rejects
               "1:67: argument 1 of `Float.to_string` must be a Float, but \
                this is a Rational"
               "main = let x = 0.1 in Pair(Rational.numerator(x), \
                Float.to_string(x))");
          test_case "a point anywhere rules out Int, in either order" `Quick
            (accepts "Pair<List<Rational>, List<Rational>>"
               "main = Pair([1, 2.0], [2.0, 1])");
          test_case "a comparison does not default the operand of a function"
            `Quick
            (signatures
               [
                 "fun zero?(x : a) : Bool where a : Numeric, a : Eq";
                 "fun below?(x : a) : Bool where a : Fractional, a : Comparable";
                 "fun offset(x : a) : a where a : Exact, a : Eq";
                 "main : Bool";
               ]
               {|fun zero?(x) = x == 0
fun below?(x) = x < 1.0
fun offset(x) = if x == 0 then 9007199254740993 else x
main = zero?(0) and below?(0) and offset(0) > 0|});
          test_case "default numeric constraints even without any digits" `Quick
            (accepts "Pair<List<Int>, Pair<List<Rational>, List<Rational>>>"
               {|fun identity(x : a) : a where a : Numeric = x
fun decimal(x : a) : a where a : Fractional = x
fun ratio(x : a) : a where a : Fractional, a : Exact = x
main = Pair(List.map([], identity), Pair(List.map([], decimal), List.map([], ratio)))|});
          test_case "a constraint introduced only by structural equality" `Quick
            (has_signature "same?"
               "fun same?(x : Box<a>) : Bool where a : Fractional"
               {|type Box<a> = Box(a)
implement Eq for Box<a> where a : Fractional = equal?
fun equal?(_, _) = True
fun same?(x) = x == Box(1)
main = same?(Box(1))|});
          test_case "defaulting doesn't settle unrelated variables" `Quick
            (rejects
               "2:1: `main` needs a type for `a` in `Pair<List<Int>, List<a>>`"
               "fun f(x : a) : a where a : Numeric = x\n\
                main = Pair(List.map([], f), [])");
          test_case "no search for a non-default implementation" `Quick
            (rejects
               "4:8: the numeric default `Rational` doesn't implement `Label`"
               (label_constraint
              ^ {|implement Label for Float = float_label
fun float_label(x) = Float.to_string(x)
main = label(0.5)|}
               ));
          test_case "check all prerequisites even in the absence of a literal"
            `Quick
            (rejects "3:21: the numeric default `Int` doesn't implement `Label`"
               (label_constraint
              ^ {|fun combine(x : a) : String where a : Label, a : Numeric = label(x)
main = List.map([], combine)|}
               ));
          test_case "write a constraint in a where clause, not as a type" `Quick
            (hints
               "`Numeric` is a constraint, not a type; use a type variable and \
                write `where a : Numeric`"
               "fun f(x : Numeric) = x\nmain = 1");
          test_case "a nonliteral Int needs an explicit conversion" `Quick
            (hints "convert this Int with `Int.to_rational(…)`"
               "fun frac(x : a) : a where a : Fractional = x\n\
                n = 1\n\
                main = frac(n)");
          test_case "strengthen the prerequisite instead of repeating it" `Quick
            (hints
               "replace `a : Numeric` with `a : Fractional` in the \
                implementation's `where` clause"
               {|type Box<a> = Box(a)
implement Eq for Box<a> where a : Numeric = same?
fun same?(x, _) = x == Box(1.0)
main = 1|});
          test_case "a numeric promise doesn't supply equality" `Quick
            (rejects "1:44: `a` has `Numeric`, but `==` needs `Eq`"
               "fun same(x : a) : Bool where a : Numeric = x == 0\nmain = 1");
          test_case "a fractional promise doesn't supply ordering" `Quick
            (rejects
               "1:55: `a` has `Fractional` and `Eq`, but `<` needs `Comparable`"
               "fun less(x : a) : Bool where a : Fractional, a : Eq = x < 2.5\n\
                main = 1");
          test_case "both stronger promises support ordinary integer literals"
            `Quick
            (accepts "Pair<Int, Rational>"
               {|fun exact() : a where a : Exact = -0b10
fun fractional() : a where a : Fractional = 0o10
main = Pair(exact(), fractional())|});
          test_case "the intersection keeps both promises" `Quick
            (signatures
               [
                 "fun pick(x : Bool) : a where a : Exact, a : Fractional";
                 "main : Rational";
               ]
               "fun pick(x) = if x then 0.5 else 9007199254740993\n\
                main = pick(False)");
          test_case "a provider can forward both promises to an inferred helper"
            `Quick
            (accepts "Bool"
               {|type Box<a> = Box(x : a)
implement Eq for Box<a> where a : Exact, a : Fractional = same?
fun same?(left : Box<b>, right : Box<b>) : Bool where b : Exact, b : Fractional = step(left.x) == step(right.x)
fun step(x) = (x + 0.5) / 2
main = Box(x = 1) == Box(x = 1.0)|});
          test_case "an intersection has only one concrete choice" `Quick
            (rejects
               "3:13: argument 1 of `step` must be a Rational (both `Exact` \
                and `Fractional`), but this is an Int"
               "fun step(x) = (x + 0.5) / 2\nn = 1\nmain = step(n)");
          test_case "a Float needs a checked conversion for the intersection"
            `Quick
            (hints
               "use `Float.to_rational(…)` and handle `None` for infinity or \
                NaN"
               "fun step(x) = (x + 0.5) / 2\nn : Float = 1\nmain = step(n)");
          test_case "the inferred representation must meet every constraint"
            `Quick
            (hints "only `Rational` satisfies both `Exact` and `Fractional`"
               (label_constraint
              ^ "fun f(x) = Pair(label(x), (x + 0.5) / 2)\nmain = f(1)"));
          test_case "a written variable isn't an alias for Rational" `Quick
            (hints
               "`t` in the signature of `other` stays abstract even with both \
                `Exact` and `Fractional`; use `Rational` to work with a \
                concrete fraction"
               {|fun other(y : t) : Rational where t : Exact, t : Fractional = y
main = other(1)|});
          test_case "a decimal needs Fractional even under Exact" `Quick
            (hints "add `a : Fractional` to the `where` clause of `hold`"
               "fun hold() : a where a : Exact = 2.0\nmain = 1");
          test_case "a decimal needs more than Numeric" `Quick
            (hints "replace `a : Numeric` with `a : Fractional`"
               "fun hold() : a where a : Numeric = 2.0\nmain = 1");
          test_case "a Float doesn't meet Exact" `Quick
            (rejects
               "3:14: argument 1 of `exact` must be an exact number, but this \
                is a Float"
               "fun exact(x : a) : a where a : Exact = x\n\
                n : Float = 2.5\n\
                main = exact(n)");
          test_case "Numeric is redundant in either order" `Quick (fun () ->
              List.iter
                (fun (first, second, stronger) ->
                  hints
                    (Printf.sprintf "`%s` includes `Numeric`; keep `a : %s`"
                       stronger stronger)
                    (Printf.sprintf
                       "fun f(x : a) : a where a : %s, a : %s = x\nmain = 1"
                       first second)
                    ())
                [
                  ("Numeric", "Fractional", "Fractional");
                  ("Exact", "Numeric", "Exact");
                ]);
          test_case "the numeric constraints are closed" `Quick (fun () ->
              List.iter
                (fun name ->
                  rejects
                    (Printf.sprintf
                       "1:11: `%s` is built in and can't be implemented" name)
                    (Printf.sprintf "implement %s for Int = number\nmain = 1"
                       name)
                    ();
                  rejects
                    (Printf.sprintf "1:12: `%s` is already defined" name)
                    (Printf.sprintf
                       "constraint %s<a> = fun number(x : a) : a end\nmain = 1"
                       name)
                    ())
                [ "Numeric"; "Exact"; "Fractional" ]);
          test_case "the test runner defaults an instance, not the declaration"
            `Quick (fun () ->
              let program =
                checked_files
                  (test_entry "fun it() = Test.equal([0.5], ~expected = [0])")
              in
              let test = List.hd program.tests in
              check string "mismatch payload" "List<Rational>"
                (Type_checker.string_of_ty test.payload);
              check bool "runner's arguments" true
                (test.evidence = [ Representation Rationals; Equal Fraction ]);
              check (list string) "ordinary signature"
                [
                  "fun it() : Test.Check<List<a>> where a : Fractional, a : Eq";
                ]
                (Type_checker.signatures (entry program)));
        ] );
      ( "literal precision",
        [
          test_case "significant bits, not magnitude" `Quick
            (signatures
               [
                 "fun first() : a where a : Numeric";
                 "fun next() : a where a : Exact";
                 "fun last() : a where a : Numeric";
                 "main : List<Float>";
               ]
               {|fun first() = 9007199254740992
fun next() = -0x20_0000_0000_0001
fun last() = 9007199254740994
main : List<Float> = [first(), last()]|});
          test_case
            "the largest exactly representable integer and its neighbours"
            `Quick (fun () ->
              let beyond = Z.shift_left Z.one 1024 in
              let largest = Z.sub beyond (Z.shift_left Z.one 971) in
              let source n = "main : Float = " ^ Z.to_string n in
              accepts "Float" (source largest) ();
              List.iter
                (fun n ->
                  rejects
                    "1:16: this integer literal cannot be represented exactly \
                     as a Float"
                    (source n) ())
                [ Z.pred largest; Z.succ largest; beyond ]);
          test_case "a later Float use points back at the integer" `Quick
            (rejects
               "1:16: this integer literal cannot be represented exactly as a \
                Float"
               "main = let x = 9007199254740993 in Float.to_string(x)");
          test_case "a wide integer weakens no explicit promise" `Quick
            (rejects
               "1:33: this integer literal needs `a : Exact` because a Float \
                can't represent it exactly"
               "fun f() : a where a : Numeric = 9007199254740993\nmain = 1");
          test_case "suggest the required constraint, not rounding" `Quick
            (hints "replace `a : Numeric` with `a : Exact`"
               "fun f() : a where a : Numeric = 9007199254740993\nmain = 1");
          test_case "a decimal point explicitly permits rounding for Float"
            `Quick
            (accepts "Float" "main : Float = 9_007_199_254_740_993.0");
          test_case "nonzero exact decimal expansion is bounded" `Quick
            (fun () ->
              List.iter
                (fun power ->
                  rejects
                    "1:8: this exact literal exceeds the compiler's exponent \
                     limit of 1,000,000"
                    ("main = 1.0e" ^ power) ())
                [ "1000001"; "-1000001"; String.make 100 '9' ]);
          test_case "Float does not require an exact expansion" `Quick
            (accepts "List<Float>"
               "main : List<Float> = [1.0e999999999999999999, 1.0e-1000001]");
        ] );
      ( "numeric pattern coverage",
        [
          test_case "the pattern needs the literal's constraint and equality"
            `Quick
            (signatures
               [
                 "fun zero(x : a) : Bool where a : Fractional, a : Eq";
                 "fun big(x : a) : Bool where a : Exact, a : Eq";
                 "main : Pair<Bool, Bool>";
               ]
               {|fun zero(x) = match x with | 0.00 -> True | _ -> False end
fun big(x) = match x with | -9_007_199_254_740_993 -> False | _ -> True end
main = Pair(zero(1), big(0.0))|});
          test_case "an unconstrained pattern reports both requirements" `Quick
            (rejects
               "1:38: this numeric pattern needs `a : Fractional` and `a : Eq`"
               "fun f(x : a) : Bool = match x with | 0.0 -> False | _ -> True \
                end\n\
                main = 1");
          test_case "matching needs Eq even with a numeric promise" `Quick
            (hints "add `a : Eq` to the `where` clause of `f`"
               "fun f(x : a) : Bool where a : Numeric = match x with | 0 -> \
                False | _ -> True end\n\
                main = 1");
          test_case "an integer pattern must be exactly representable" `Quick
            (rejects
               "1:39: this integer literal cannot be represented exactly as a \
                Float"
               "fun check(x : Float) = match x with | 9007199254740993 -> True \
                | _ -> False end\n\
                main = 1");
          test_case "an integer and a decimal can denote the same pattern"
            `Quick
            (rejects
               ~related:("1:31", "1", "matches exactly the same values")
               "1:43: this branch can never be chosen"
               "fun check(x) = match x with | 1 -> True | 1.0 -> False | _ -> \
                True end\n\
                main = 1");
          test_case "represented values decide reachability" `Quick (fun () ->
              List.iter
                (fun (first, second) ->
                  let source =
                    Printf.sprintf
                      "fun f(x : Float) = match x with | %s -> 0 | %s -> 1 | _ \
                       -> 2 end\n\
                       main = 1"
                      first second
                  in
                  let d = diagnostic source in
                  check string source "this branch can never be chosen"
                    d.message;
                  check_related
                    [ ("test.nite", source) ]
                    [
                      in_test ("1:35", first, "matches exactly the same values");
                    ]
                    d.related)
                [
                  ("-0.0", "0");
                  ("0", "1.0e-400");
                  ("1.0e400", "2.0e400");
                  ("0.1", "0.10000000000000001");
                  ("0x10", "1.6e1");
                ]);
          test_case "resolution can come after a local match" `Quick
            (rejects "1:55: this branch can never be chosen"
               "fun f(x) = let fun g() = match x with | 0.1 -> True | \
                0.10000000000000001 -> False | _ -> True end in Pair(g, \
                Float.to_int(x))\n\
                main = 1");
          test_case "the exact patterns remain distinct" `Quick
            (accepts "Bool"
               "main = match 0.1 with | 0.1 -> True | 0.10000000000000001 -> \
                False | _ -> True end");
          test_case "floating patterns still need a catch-all" `Quick
            (rejects
               "1:20: this `match` does not cover every case: nothing matches \
                `1`"
               "fun f(x : Float) = match x with | 0.0 -> True end\nmain = 1");
        ] );
      ( "inferred constraints",
        [
          test_case
            "an ordering makes the function generic in what has an order" `Quick
            (has_signature "max"
               "fun max(a : a, b : a) : a where a : Comparable"
               (generic_max ^ "main = max(1, 2)"));
          test_case "an equality makes it generic in what can be compared"
            `Quick
            (has_signature "same" "fun same(a : a, b : a) : Bool where a : Eq"
               (generic_same ^ "main = same(1, 2)"));
          test_case "one function is used at an Int and at a Float" `Quick
            (accepts "Int"
               (generic_max
              ^ "main = max(3, 7) + Option.with_default(Float.to_int(max(1.5, \
                 2.5)), ~fallback = 0)"));
          test_case "equality is used at a number, a Bool and a declared type"
            `Quick
            (accepts "Bool"
               (shape_type ^ generic_same
              ^ "main = same(1, 2) or same(True, False) or same(Circle(1.0), \
                 Circle(1.0))"));
          test_case "the constraint is on the type inside a declared type"
            `Quick
            (has_signature "contains"
               "fun contains(tree : Tree<a>, value : a) : Bool where a : Eq"
               (tree_type ^ generic_contains
              ^ "main = contains(Node(Leaf, 1, Leaf), 1)"));
          test_case "a comparison with a constructor without data" `Quick
            (has_signature "is_empty"
               "fun is_empty(tree : Tree<a>) : Bool where a : Eq"
               (tree_type
              ^ "fun is_empty(tree) = tree == Leaf\n\
                 empty : Tree<Int> = Leaf\n\
                 main = is_empty(empty)"));
          test_case "each type variable has its own constraint" `Quick
            (has_signature "f"
               "fun f(x : a, y : b) : Bool where a : Eq, b : Comparable"
               "fun f(x, y) = x == x and y < y\nmain = f(True, 1)");
          test_case "an order includes equality" `Quick
            (has_signature "f" "fun f(x : a, y : a) : Bool where a : Comparable"
               "fun f(x, y) = x == y or x < y\nmain = f(1, 2)");
          test_case "either order of the two comparisons" `Quick
            (has_signature "f" "fun f(x : a, y : a) : Bool where a : Comparable"
               "fun f(x, y) = x < y or x == y\nmain = f(1, 2)");
          test_case "a comparison of something known adds no constraint" `Quick
            (has_signature "is_zero" "fun is_zero(n : Int) : Bool"
               "fun is_zero(n : Int) = n == 0\nmain = is_zero(1)");
          test_case "a function called with a parameter" `Quick
            (has_signature "f"
               "fun f(g : (a) uses e -> a, b : a) uses e : Bool where a : \
                Comparable"
               "fun f(g, b) = g(b) <= b\nmain = 1");
          test_case "the result of a parameter that is called" `Quick
            (has_signature "f"
               "fun f(g : (a) uses e -> b) uses e : Bool where a : Numeric, b \
                : Comparable"
               "fun f(g) = g(1) < g(2)\nmain = 1");
          test_case "a comparison inside a local value" `Quick
            (has_signature "f" "fun f(x : a) : Bool where a : Eq"
               "fun f(x) = let y = x == x in y\nmain = f(1)");
          test_case "a comparison inside an fn" `Quick
            (has_signature "g" "fun g(x : a) : Bool where a : Eq"
               (apply ^ "fun g(x) = apply(fn (y) -> y == x, x)\nmain = g(1.5)"));
          test_case "a constraint is passed on by a caller" `Quick
            (has_signature "g" "fun g(x : a) : Bool where a : Eq"
               (generic_same ^ "fun g(x) = same(x, x)\nmain = g(1)"));
          test_case "a constraint is passed on through a declared type" `Quick
            (has_signature "g" "fun g(x : a, y : b) : Bool where a : Eq, b : Eq"
               (pair_type ^ generic_same
              ^ "fun g(x, y) = same(Both(x, y), Both(x, y))\nmain = g(1, True)"
               ));
          test_case "a constraint is passed on through a local value" `Quick
            (has_signature "f" "fun f(x : a) : Bool where a : Eq"
               (generic_same ^ "fun f(x) = let g = same in g(x, x)\nmain = f(1)"));
          test_case "the result can be built from what is compared" `Quick
            (has_signature "pair_max"
               "fun pair_max(a : a, b : a) : Both<a, a> where a : Comparable"
               (pair_type
              ^ "fun pair_max(a, b) = if a > b then Both(a, b) else Both(b, a)\n\
                 main = pair_max(1, 2)"));
          test_case "a function that calls itself" `Quick
            (has_signature "insert"
               "fun insert(tree : Tree<a>, value : a) : Tree<a> where a : \
                Comparable"
               (tree_type
              ^ "fun insert(tree, value) =\n\
                \  match tree with\n\
                \  | Leaf -> Node(Leaf, value, Leaf)\n\
                \  | Node(left, here, right) ->\n\
                \      if value < here then Node(insert(left, value), here, \
                 right)\n\
                \      else if value > here then Node(left, here, \
                 insert(right, value))\n\
                \      else tree\n\
                \  end\n\
                 main = insert(insert(Leaf, 2.5), 1.5)"));
          test_case "functions that call each other" `Quick
            (has_signature "odd"
               "fun odd(n : a, k : b) : Bool where a : Eq, b : Numeric, b : Eq"
               "fun even(n, k) = if k == 0 then n == n else odd(n, k - 1)\n\
                fun odd(n, k) = if k == 0 then False else even(n, k - 1)\n\
                main = even(Some(1), 3)");
          test_case "a recursive caller cannot supply a sibling's hidden Eq"
            `Quick
            (rejects
               "1:40: Midnite can't tell which implementation of `Eq` to use \
                in `ping`"
               "fun ping(n) = if n == 0 then True else pong(n - 1, [])\n\
                fun pong(n, xs) = if xs == xs then ping(n) else False\n\
                main = ping(3)");
          test_case "a recursive caller can fix the element type" `Quick
            (accepts "Bool"
               "fun ping(n) = if n == 0 then True else let xs : List<Int> = [] \
                in pong(n - 1, xs)\n\
                fun pong(n, xs) = if xs == xs then ping(n) else False\n\
                main = ping(3)");
          test_case "a local fun is generic in what it compares" `Quick
            (has_signature "outer" "fun outer(n : Int) : Bool"
               "fun outer(n : Int) = let fun lt(a, b) = a < b in lt(n, 1) and \
                lt(1.5, 2.5)\n\
                main = outer(0)");
          test_case "a local fun that compares with a parameter around it"
            `Quick
            (has_signature "outer"
               "fun outer(n : a) : Bool where a : Comparable"
               "fun outer(n) = let fun below(b) = n < b in below(n)\n\
                main = outer(0)");
          test_case "a local fun used at several types leaves one constraint"
            `Quick
            (has_signature "outer" "fun outer(n : a) : Bool where a : Eq"
               "fun outer(n) = let fun eq(a, b) = a == b in eq(n, n) and eq(1, \
                1) and eq(True, False)\n\
                main = outer(Some(2))");
          test_case "a local fun in a value" `Quick
            (accepts "Bool"
               "main = let fun eq(a, b) = a == b in eq(1, 1) and eq(True, \
                False)");
          test_case "a function with a constraint is passed as a value" `Quick
            (accepts "Bool"
               (generic_same
              ^ "fun apply2(f : (a, a) -> Bool, x : a) : Bool = f(x, x)\n\
                 main = apply2(same, 1)"));
          test_case "a value that an annotation settles" `Quick
            (accepts "Int"
               (generic_max
              ^ "pick : (Int, Int) -> Int = max\nmain = pick(1, 2)"));
        ] );
      ( "where clauses",
        [
          test_case "a constraint that is written" `Quick
            (has_signature "max"
               "fun max(a : t, b : t) : t where t : Comparable"
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main = max(1, 2)");
          test_case "is met by an Int" `Quick
            (accepts "Int"
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main = max(1, 2)");
          test_case "is met by a Float" `Quick
            (accepts "Float"
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main : Float = max(1.5, 2.5)");
          test_case "Eq" `Quick
            (has_signature "same" "fun same(a : t, b : t) : Bool where t : Eq"
               "fun same(a : t, b : t) : Bool where t : Eq = a == b\n\
                main = same(True, False)");
          test_case "Eq is met by a declared type" `Quick
            (accepts "Bool"
               (shape_type
              ^ "fun same(a : t, b : t) : Bool where t : Eq = a == b\n\
                 main = same(Some(Circle(1.0)), None)"));
          test_case "Comparable allows equality" `Quick
            (accepts "Bool"
               "fun same(a : t, b : t) : Bool where t : Comparable = a == b\n\
                main = same(1, 2)");
          test_case "Comparable stays Comparable when only equality is used"
            `Quick
            (has_signature "same"
               "fun same(a : t, b : t) : Bool where t : Comparable"
               "fun same(a : t, b : t) : Bool where t : Comparable = a == b\n\
                main = same(1, 2)");
          test_case "two constraints" `Quick
            (has_signature "f"
               "fun f(a : t, b : u) : Bool where t : Eq, u : Comparable"
               "fun f(a : t, b : u) : Bool where t : Eq, u : Comparable = a == \
                a and b < b\n\
                main = f(True, 2)");
          test_case "constraints are printed in the order of the type variables"
            `Quick
            (has_signature "f"
               "fun f(a : t, b : u) : Bool where t : Eq, u : Comparable"
               "fun f(a : t, b : u) : Bool where u : Comparable, t : Eq = a == \
                a and b < b\n\
                main = f(True, 2)");
          test_case "a constraint on one type variable of two" `Quick
            (has_signature "f" "fun f(a : t, b : u) : u where t : Eq"
               "fun f(a : t, b : u) : u where t : Eq = if a == a then b else b\n\
                main = f(1, fn (x) -> x)(2)");
          test_case "a constraint that the body does not need is kept" `Quick
            (has_signature "f" "fun f(x : a) : a where a : Eq"
               "fun f(x : a) : a where a : Eq = x\nmain = f(1)");
          test_case
            "a constraint that the body does not need still binds the callers"
            `Quick
            (rejects
               "2:10: argument 1 of `f` must be a value that `==` can compare, \
                but this is a function of type `(a) -> a`"
               "fun f(x : a) : a where a : Eq = x\nmain = f(fn (y) -> y)(1)");
          test_case "a signature that leaves a parameter out" `Quick
            (has_signature "f" "fun f(x : a, y : a) : Bool where a : Comparable"
               "fun f(x : a, y) where a : Comparable = x < y\nmain = f(1, 2)");
          test_case "a signature without a return type" `Quick
            (has_signature "f" "fun f(x : a, y : a) : Bool where a : Eq"
               "fun f(x : a, y : a) where a : Eq = x == y\nmain = f(1, 2)");
          test_case "over several lines" `Quick
            (has_signature "f"
               "fun f(x : a, y : b) : Bool where a : Eq, b : Comparable"
               "fun f(x : a, y : b) : Bool\n\
               \  where a : Eq,\n\
               \        b : Comparable\n\
               \  = x == x and y < y\n\
                main = f(True, 1)");
          test_case "on a local fun" `Quick
            (accepts "Bool"
               "main = let fun same(x : a, y : a) : Bool where a : Eq = x == y \
                in same(1, 2)");
          test_case
            "a local fun can compare what the function around it constrains"
            `Quick
            (has_signature "outer" "fun outer(x : a) : Bool where a : Eq"
               "fun outer(x : a) : Bool where a : Eq = let fun inner(y : a) : \
                Bool = y == x in inner(x)\n\
                main = outer(1)");
          test_case "an fn can compare what the function around it constrains"
            `Quick
            (accepts "Bool"
               (apply
              ^ "fun g(x : a) : Bool where a : Eq = apply(fn (y : a) -> y == \
                 x, x)\n\
                 main = g(1)"));
          test_case
            "a function with a complete signature calls itself at another type"
            `Quick
            (accepts "Bool"
               "fun deep(x : t, n : Int) : Bool where t : Eq = if n == 0 then \
                x == x else deep(Some(x), n - 1)\n\
                main = deep(1, 3)");
          test_case "functions with complete signatures that call each other"
            `Quick
            (has_signature "even" "fun even(n : a, k : Int) : Bool where a : Eq"
               "fun even(n : a, k : Int) : Bool where a : Eq = if k == 0 then \
                n == n else odd(Some(n), k - 1)\n\
                fun odd(n : a, k : Int) : Bool where a : Eq = if k == 0 then \
                False else even(n, k - 1)\n\
                main = even(1, 3)");
          test_case
            "a parameter without annotation takes the type variable and its \
             constraint"
            `Quick
            (has_signature "f" "fun f(a : t, b : t, c : t) : t where t : Eq"
               "fun f(a : t, b, c) : t where t : Eq = if b == c then a else b\n\
                main = f(1, 2, 3)");
        ] );
      ( "where clause errors",
        [
          test_case "a type variable that the signature does not mention" `Quick
            (rejects
               "1:27: there is no type variable named `b` in the signature of \
                `f`"
               "fun f(x : a) : Bool where b : Eq = True\nmain = 1");
          test_case
            "a type variable that the signature does not mention gets a hint"
            `Quick
            (hints
               "use `b` in a parameter type or the return type of `f`, or \
                remove this constraint"
               "fun f(x : a) : Bool where b : Eq = True\nmain = 1");
          test_case "a signature without type variables" `Quick
            (rejects
               "1:16: there is no type variable named `a` in the signature of \
                `f`"
               "fun f(x) where a : Eq = True\nmain = 1");
          test_case "the second of two constraints" `Quick
            (rejects
               "1:42: there is no type variable named `c` in the signature of \
                `f`"
               "fun f(x : a, y : b) : Bool where b : Eq, c : Eq = True\n\
                main = 1");
          test_case "a type variable of the function around" `Quick
            (rejects
               "1:61: the type variable `a` belongs to `outer`, not `inner`"
               "fun outer(x : a) : Bool = let fun inner(y : a) : Bool where a \
                : Eq = y == x in inner(x)\n\
                main = 1");
          test_case
            "a type variable of the function around is told where to state it"
            `Quick
            (hints "add `where a : Eq` to the signature of `outer`"
               "fun outer(x : a) : Bool = let fun inner(y : a) : Bool where a \
                : Eq = y == x in inner(x)\n\
                main = 1");
          test_case
            "a type variable of a function around that has a where clause"
            `Quick
            (hints "add `a : Eq` to the `where` clause of `outer`"
               "fun outer(x : a, z : b) : Bool where b : Eq = let fun inner(y \
                : a) : Bool where a : Eq = y == x in inner(x)\n\
                main = 1");
          test_case "an unknown constraint" `Quick
            (rejects "1:31: there is no constraint named `Foo`"
               "fun f(x : a) : Bool where a : Foo = True\nmain = 1");
          test_case "an unknown constraint is told which there are" `Quick
            (hints
               "the built-in constraints are `Eq`, `Comparable`, `Numeric`, \
                `Exact` and `Fractional`; declare another with `constraint` or \
                import it"
               "fun f(x : a) : Bool where a : Foo = True\nmain = 1");
          test_case "Ord is Comparable" `Quick
            (hints
               "use `Comparable` to compare values with `<`, `<=`, `>` or `>=`"
               "fun f(x : a) : Bool where a : Ord = True\nmain = 1");
          test_case "PartialEq is Eq" `Quick
            (hints "use `Eq` to test values for equality"
               "fun f(x : a) : Bool where a : PartialEq = True\nmain = 1");
          test_case "a built-in type is not a constraint" `Quick
            (hints
               "`Int` is a type, not a constraint; the built-in constraints \
                are `Eq`, `Comparable`, `Numeric`, `Exact` and `Fractional`"
               "fun f(x : a) : Bool where a : Int = True\nmain = 1");
          test_case "a declared type is not a constraint" `Quick
            (hints
               "`Shape` is a type, not a constraint; the built-in constraints \
                are `Eq`, `Comparable`, `Numeric`, `Exact` and `Fractional`"
               (shape_type
              ^ "fun f(x : a) : Bool where a : Shape = True\nmain = 1"));
          test_case "a constraint stated twice" `Quick
            (rejects "1:35: `a` already has this constraint"
               "fun f(x : a) : Bool where a : Eq, a : Eq = True\nmain = 1");
          test_case "a constraint stated twice gets a hint" `Quick
            (hints "remove one of the two"
               "fun f(x : a) : Bool where a : Eq, a : Eq = True\nmain = 1");
          test_case "two constraints on one type variable" `Quick
            (hints "`Comparable` includes `Eq`; keep `a : Comparable`"
               "fun f(x : a) : Bool where a : Eq, a : Comparable = True\n\
                main = 1");
          test_case "two constraints on one type variable, the other way round"
            `Quick
            (hints "`Comparable` includes `Eq`; keep `a : Comparable`"
               "fun f(x : a) : Bool where a : Comparable, a : Eq = True\n\
                main = 1");
          test_case "the type variable is looked at before the constraint"
            `Quick
            (rejects
               "1:27: there is no type variable named `b` in the signature of \
                `f`"
               "fun f(x : a) : Bool where b : Foo = True\nmain = 1");
          test_case "a signature with a mistake in a type comes first" `Quick
            (rejects "1:11: there is no type named `Foo`"
               "fun f(x : Foo) : Bool where b : Eq = True\nmain = 1");
        ] );
      ( "comparing a type variable",
        [
          test_case "an order with a where clause that lacks the type variable"
            `Quick
            (hints "add `u : Comparable` to the `where` clause of `f`"
               "fun f(a : t, b : u) : Bool where t : Eq = a == a and b < b\n\
                main = 1");
          test_case
            "an equality with a where clause that lacks the type variable"
            `Quick
            (hints "add `u : Eq` to the `where` clause of `f`"
               "fun f(a : t, b : u) : Bool where t : Eq = a == a and b == b\n\
                main = 1");
          test_case "an order of a type variable that is only Eq" `Quick
            (rejects "1:43: `t` has `Eq`, but `<` needs `Comparable`"
               "fun f(a : t, b : t) : Bool where t : Eq = a < b\nmain = 1");
          test_case "an order of a type variable that is only Eq gets a hint"
            `Quick
            (hints
               "replace `t : Eq` with `t : Comparable` to allow both equality \
                and ordering"
               "fun f(a : t, b : t) : Bool where t : Eq = a < b\nmain = 1");
          test_case "an order of a declared type that holds a type variable"
            `Quick
            (rejects
               "1:59: `<` needs a type that implements `Comparable`, but this \
                is an Option<t>"
               "fun f(a : t, b : Option<t>) : Bool where t : Comparable = \
                Some(a) < b\n\
                main = 1");
          test_case "a comparison that is settled later as a type variable"
            `Quick
            (rejects "1:29: `t` can be any type, but `<` needs `Comparable`"
               "fun f(a : t, b, c) : t = if b < c then a else b\nmain = 1");
          test_case "a comparison that is settled later names the function"
            `Quick
            (hints "add `where t : Comparable` to the signature of `f`"
               "fun f(a : t, b, c) : t = if b < c then a else b\nmain = 1");
          test_case "an equality that is settled later as a type variable"
            `Quick
            (rejects "1:29: `t` can be any type, but `==` needs `Eq`"
               "fun f(a : t, b, c) : t = if b == c then a else b\nmain = 1");
          test_case "an equality that is settled later names the function"
            `Quick
            (hints "add `where t : Eq` to the signature of `f`"
               "fun f(a : t, b, c) : t = if b == c then a else b\nmain = 1");
          test_case "a type variable that is only Eq, settled later" `Quick
            (hints
               "replace `t : Eq` with `t : Comparable` to allow both equality \
                and ordering"
               "fun f(a : t, b, c) : t where t : Eq = if b < c then a else b\n\
                main = 1");
        ] );
      ( "declared constraints",
        [
          test_case "a member and the functions that use it" `Quick
            (signatures
               [
                 "constraint Label<a> =\n  fun label(x : a) : String\nend";
                 "implement Label for Int = text";
                 "fun text(x : Int) : String";
                 "fun labels(xs : List<a>) : List<String> where a : Label";
                 "main : List<String>";
               ]
               (int_label
              ^ "fun labels(xs) = List.map(xs, label)\nmain = labels([1])"));
          test_case "independent constraints inferred on the same variable"
            `Quick
            (has_signature "report"
               "fun report(x : a) : Pair<String, Bool> where a : Label, a : \
                Comparable"
               (int_label
              ^ "fun report(x) = Pair(label(x), x < x)\nmain = report(1)"));
          test_case "a comparison constrains a parameter of a declared type"
            `Quick
            (has_signature "earlier"
               "fun earlier(x : a, y : a) : Bool where a : Comparable"
               (ordered_tag
              ^ "fun earlier(x, y) = Tag(value=x) < Tag(value=y)\n\
                 main = earlier(1, 2)"));
          test_case "a missing prerequisite is reported on the element" `Quick
            (hints
               "`Comparable` for `Tag<a>` needs `a : Comparable`; there is no \
                implementation of `Comparable` for `Bool`"
               (ordered_tag ^ "main = Tag(value=True) < Tag(value=False)"));
          test_case "a prerequisite can differ from what it provides" `Quick
            (has_signature "show"
               "fun show(x : a) : String where a : Comparable"
               (label_constraint ^ tagged
              ^ "implement Label for Tag<a> where a : Comparable = text\n\
                 fun text(t) = if t.value <= t.value then \"some\" else \"none\"\n\
                 fun show(x) = label(Tag(value=x))\n\
                 main = show(1)"));
          test_case
            "a nested mismatch distinguishes the constraint from its \
             prerequisite"
            `Quick
            (hints
               "`a` needs `Label`; `Label` for `Tag<a>` needs `a : \
                Comparable`; there is no implementation of `Comparable` for \
                `Bool`"
               (label_constraint ^ tagged
              ^ "implement Label for Tag<a> where a : Comparable = text\n\
                 fun text(t) = \"tag\"\n\
                 fun all(xs) = List.map(xs, label)\n\
                 main = all([Tag(value=True)])"));
          test_case "a constraint can rule out the only type with a field"
            `Quick
            (hints "there is no implementation of `Label` for `Tag<a>`"
               (label_constraint ^ tagged
              ^ "fun describe(x) = Pair(x.value, label(x))\nmain=1"));
          test_case "a parameter not needed for resolution can remain unknown"
            `Quick
            (accepts "String"
               (label_constraint
              ^ "implement Label for List<a> = text\n\
                 fun text(_) = \"list\"\n\
                 main = label([])"));
          test_case "a written variable needs its declared constraint" `Quick
            (hints "add `a : Label` to the `where` clause of `test`"
               (label_constraint
              ^ "fun test(x : a) where a : Eq = label(x)\nmain=1"));
          test_case "a declared constraint can work without equality" `Quick
            (accepts "String"
               (label_constraint
              ^ "type Source = Source(() -> String)\n\
                 implement Label for Source = call\n\
                 fun call(source) = match source with | Source(f) -> f() end\n\
                 main = label(Source(fn () -> \"hello\"))"));
          test_case "a declared constraint does not imply equality" `Quick
            (hints "add `a : Eq` to the `where` clause of `test`"
               (label_constraint
              ^ "fun test(x : a) where a : Label = x == x\nmain = 1"));
          test_case "the same constraint twice, through an alias" `Quick
            (files_related
               [ ("main.nite:2:23", "a : Label", "earlier constraint") ]
               [
                 labels_module;
                 ( "main.nite",
                   "import Labels as L exposing (Label)\n\
                    fun test(x : a) where a : Label, a : L.Label = L.label(x)\n\
                    main=1" );
               ]);
          test_case "no implicit default even for a single implementation"
            `Quick
            (rejects "4:16: `label` needs a type for `a` in `(a) -> String`"
               (int_label ^ "main = let f = label in 1"));
          test_case
            "the caller in a recursive group needs a way to select the \
             implementation"
            `Quick
            (rejects
               "3:11: Midnite can't tell which implementation of `Label` to \
                use in `g`"
               (label_constraint
              ^ "fun f(x) = if True then label(x) else g()\n\
                 fun g() = f([])\n\
                 implement Label for List<a> where a : Label = items\n\
                 fun items(xs) = \"hi\"\n\
                 main=1"));
          test_case "a result-only constraint needs context too" `Quick
            (hints "add a type annotation; `a` must implement `Default`"
               "constraint Default<a> = fun default() : a end\n\
                main = let answer = default() in 1");
          test_case "no invented type or variable name for a constrained value"
            `Quick
            (hints "give `saved` a type that implements `Default`"
               "constraint Default<a> = fun default() : a end\n\
                saved = default()\n\
                main = 0");
          test_case "empty list with a required type argument" `Quick
            (hints "add a type annotation; `a` must implement `Label`"
               (label_constraint
              ^ "implement Label for List<a> where a : Label = text\n\
                 fun text(xs) = \"hi\"\n\
                 main = label([])"));
          test_case "no missing parameter in a member" `Quick
            (rejects
               "1:23: the signature of `label` must use `a` and no other \
                variables"
               "constraint Label<a> = fun label(x : Int) : String end\nmain=1");
          test_case "no extra effect variable in a member" `Quick
            (rejects
               "1:23: the signature of `label` must use `a` and no other \
                variables"
               "constraint Label<a> = fun label(x : () uses e -> a) : String end\n\
                main=1");
          test_case "the member is an ordinary name in scope" `Quick
            (rejects "2:5: `label` is already defined"
               (label_constraint ^ "fun label(x) = \"\"\nmain=1"));
          test_case "the built-ins cannot be redefined" `Quick
            (rejects "1:12: `Eq` is already defined"
               "constraint Eq<a> = fun equal(x : a) : Bool end\nmain=1");
        ] );
      ( "implementations",
        [
          test_case "only one for each pair" `Quick
            (rejects "4:21: `Int` already implements `Label`"
               (int_label ^ "implement Label for Int = text\nmain=1"));
          test_case "a duplicate points to the first implementation" `Quick
            (related "2:21" "Int" "first implemented here"
               (int_label ^ "implement Label for Int = text\nmain=1"));
          test_case "no blanket implementation" `Quick
            (rejects "2:21: an implementation is for an entire named type"
               (label_constraint ^ "implement Label for a = text\nmain=1"));
          test_case "no specialization at one argument" `Quick
            (rejects "2:26: an implementation is for an entire named type"
               (label_constraint
              ^ "implement Label for List<Int> = text\nmain=1"));
          test_case "no repeated parameter" `Quick
            (rejects "2:28: an implementation is for an entire named type"
               (label_constraint
              ^ "implement Label for Pair<a,a> = text\nmain=1"));
          test_case "only parameters of the target can have prerequisites"
            `Quick
            (rejects "2:35: `b` is not a parameter of `List<a>`"
               (label_constraint
              ^ "implement Label for List<a> where b : Label = items\nmain = 0"
               ));
          test_case "an implementation has no effect variable to constrain"
            `Quick
            (rejects
               "2:35: an implementation has type constraints, not effect bounds"
               (label_constraint
              ^ "implement Label for List<a> where a fits () = items\nmain = 0"
               ));
          test_case "a value is not a declared function" `Quick
            (rejects "2:27: `text` must be a `fun` declared in this file"
               (label_constraint
              ^ "implement Label for Int = text\ntext = Int.to_string\nmain=1"));
          test_case "the function has to fit the member" `Quick
            (rejects
               "2:27: to implement `Label` for `Int`, `text` must have type \
                `(Int) -> String`, but it has type `(a) -> a`"
               (label_constraint
              ^ "implement Label for Int = text\nfun text(x) = x + 1\nmain=1"));
          test_case "the function needs more than was promised" `Quick
            (hints "add `a : Label` to the implementation's `where` clause"
               (label_constraint ^ tagged
              ^ "implement Label for Tag<a> = text\n\
                 fun text(x) = label(x.value)\n\
                 main=1"));
          test_case "the function cannot introduce effects via a callback"
            `Quick
            (rejects
               "3:27: this needs `Clock.Read`, which the signature does not \
                allow"
               ("import Clock\n" ^ label_constraint
              ^ "implement Label for Int = text\n\
                 fun text(x) = apply(Clock.now)\n\
                 fun apply(f) = Int.to_string(f())\n\
                 main=1"));
          test_case
            "an implicit promise at the use itself has no second location"
            `Quick
            (has_no_related
               ("import Clock\n" ^ label_constraint
              ^ "implement Label for Int = text\n\
                 fun text(x) = Int.to_string(Clock.now())\n\
                 main=1"));
          test_case "a comparator is pure too" `Quick
            (rejects
               "4:32: this needs `Clock.Read`, which the signature does not \
                allow"
               "import Clock\n\
                import Order\n\
                type Day = Day(Int)\n\
                implement Comparable for Day = compare\n\
                fun compare(x,y) = Order.compare(Clock.now(), 1)\n\
                main=0");
          test_case "an order is a three-way comparison" `Quick
            (rejects
               "2:48: to implement `Comparable` for `Tag<a>`, `first?` must \
                have type `(Tag<a>, Tag<a>) -> Order.Order`, but it has type \
                `(b, c) -> Bool`"
               (tagged
              ^ "implement Comparable for Tag<a> where a : Eq = first?\n\
                 fun first?(x,y) = False\n\
                 main = 1"));
          test_case "Order.Comparable and Comparable name the same constraint"
            `Quick
            (related "2:23" "a : O.Comparable" "earlier constraint"
               "import Order as O\n\
                fun test(x : a) where a : O.Comparable, a : Comparable = x < x\n\
                main=1");
          test_case "a public constructor fixes structural equality" `Quick
            (files_reject
               "Tags.nite:3:18: `Tag` exposes its constructors, so it can't \
                implement `Eq`"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag(..))\n" ^ tagged
                   ^ "implement Eq for Tag<a> = same?\nfun same?(x,y) = True" );
               ]);
          test_case "public constructors don't take a second structural rule"
            `Quick
            (files_hint
               "remove this declaration; Midnite already checks the fields for \
                equality"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag(..))\n" ^ tagged
                   ^ "implement Eq for Tag<t> where t : Eq" );
               ]);
          test_case
            "requesting field comparisons doesn't infer a public promise" `Quick
            (files_hint "add `t : Eq` to the implementation's `where` clause"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag)\n" ^ tagged
                   ^ "implement Eq for Tag<t>" );
               ]);
          test_case "a written rule is checked at changed recursive arguments"
            `Quick
            (hints
               "`Eq` for `Turn<a, b>` needs `a : Eq`; add `y : Eq` to the \
                implementation's `where` clause"
               "type Turn<a,b> = Done(a) | Next(Turn<b,a>)\n\
                implement Eq for Turn<x,y> where x : Eq\n\
                main = 1");
          test_case
            "a stronger written rule constrains derived types even in a cycle"
            `Quick
            (has_signature "same?"
               "fun same?(x : Row<a>) : Bool where a : Comparable"
               "type Row<a> = Row(Tags<a>)\n\
                implement Eq for Tags<t> where t : Comparable\n\
                type Tags<a> = Here(a) | More(Row<a>)\n\
                fun same?(x) = let Row(tags) = x in x == Row(tags)\n\
                main = 1");
          test_case "field comparisons can skip a recursively unused parameter"
            `Quick
            (accepts "Bool"
               (marked
              ^ "implement Eq for Marked<p,a> where a : Eq\n\
                 n : Marked<() -> Int,Int> = Here(1)\n\
                 main = n == n"));
          test_case "a function field rules out the structural opt-in" `Quick
            (rejects
               "2:18: this `Eq` implementation can't compare all the fields of \
                `Key`"
               ~related:("1:24", "() -> Int", "this field of `Key` needs `Eq`")
               "type Key = Key(String, () -> Int)\n\
                implement Eq for Key\n\
                main = 0");
          test_case "a requested rule can't compete with a named one" `Quick
            (rejects "3:18: `Tag` already implements `Eq`"
               (tagged
              ^ "implement Eq for Tag<a> where a : Eq\n\
                 implement Eq for Tag<a> = same?\n\
                 fun same?(x,y) = True\n\
                 main = 0"));
          test_case
            "ordering has to imply even an unused structural prerequisite"
            `Quick
            (hints
               "`Eq` for `Tag<a>` needs `a : Comparable`; replace `a : Eq` \
                with `a : Comparable` in the implementation's `where` clause"
               (tagged
              ^ "implement Comparable for Tag<a> where a : Eq = compare\n\
                 implement Eq for Tag<a> where a : Comparable\n\
                 fun compare(x,y) = Order.Equal\n\
                 main = 1"));
          test_case "only the owner can provide equality" `Quick
            (files_reject
               "main.nite:2:18: this file cannot implement `Eq` for \
                `Shape.Size`"
               (with_shape
                  "import Shape\n\
                   implement Eq for Shape.Size = same?\n\
                   fun same?(x,y) = True\n\
                   main = 0"));
          test_case "no replacement for built-in equality" `Quick
            (rejects "1:18: this file cannot implement `Eq` for `Int`"
               "implement Eq for Int = same?\nfun same?(x,y) = True\nmain = 0");
          test_case "one equality per type even with different prerequisites"
            `Quick
            (rejects "3:18: `Tag` already implements `Eq`"
               (tagged
              ^ "implement Eq for Tag<a> where a : Eq = equal?\n\
                 implement Eq for Tag<a> where a : Comparable = equal?\n\
                 fun equal?(x, y) = x.value == y.value\n\
                 main = 0"));
          test_case "equality must compare exactly two values of its type"
            `Quick
            (rejects
               "2:27: to implement `Eq` for `Tag<a>`, `same?` must have type \
                `(Tag<a>, Tag<a>) -> Bool`, but it has type `(Int, Int) -> \
                Bool`"
               (tagged
              ^ "implement Eq for Tag<a> = same?\n\
                 fun same?(x : Int, y : Int) = x == y\n\
                 main = 0"));
          test_case "a comparison can't require the caller's handler" `Quick
            (rejects
               "3:24: this needs `Secret`, which the signature does not allow"
               "type Box = Box(Int)\n\
                effect Secret = fun ask() : Bool end\n\
                implement Eq for Box = equal?\n\
                fun equal?(x,y) = ask()\n\
                main = Box(1) == Box(2)");
          test_case "omitting a prerequisite doesn't infer it" `Quick
            (hints "add `t : Eq` to the implementation's `where` clause"
               (tagged
              ^ "implement Eq for Tag<t> = same?\n\
                 fun same?(x, y) = x.value == y.value\n\
                 main = 0"));
          test_case "the provider needs an order, not a second constraint"
            `Quick
            (hints
               "replace `a : Eq` with `a : Comparable` in the implementation's \
                `where` clause"
               (tagged
              ^ "implement Eq for Tag<a> where a : Eq = same?\n\
                 fun same?(x, y) = not (x.value < y.value or y.value < x.value)\n\
                 main = 0"));
          test_case "the ordering must guarantee the equality prerequisites"
            `Quick
            (hints
               "`Eq` for `Tag<a>` needs `a : Comparable`; replace `a : Eq` \
                with `a : Comparable` in the implementation's `where` clause"
               (tagged
              ^ "implement Comparable for Tag<a> where a : Eq = compare\n\
                 implement Eq for Tag<a> where a : Comparable = same?\n\
                 fun compare(x, y) = Order.Equal\n\
                 fun same?(x,y) = True\n\
                 main = 0"));
          test_case "an order prerequisite is still needed under a fixed field"
            `Quick
            (hints
               "`Eq` for `Tag<a>` needs `a : Comparable`; there is no \
                implementation of `Comparable` for `Bool`"
               (tagged
              ^ "implement Eq for Tag<a> where a : Comparable = same?\n\
                 fun same?(x,y) = x.value == y.value\n\
                 type Row = Row(Tag<Bool>)\n\
                 main = Row(Tag(value = True)) == Row(Tag(value = True))"));
          test_case "a repeated argument is diagnosed in the right position"
            `Quick
            (hints
               "`Eq` for `Both<a, b>` needs `b : Comparable`; there is no \
                implementation of `Comparable` for `Bool`"
               (pair_type
              ^ "implement Eq for Both<x,y> where y : Comparable = same?\n\
                 fun same?(_, _) = True\n\
                 both = Both(True, True)\n\
                 main = both == both"));
          test_case "a long path keeps the outer rule and the cause" `Quick
            (hints
               "`Eq` for `List<a>` needs `a : Eq`; …; `Eq` for `Tag<a>` needs \
                `a : Comparable`; there is no implementation of `Comparable` \
                for `Bool`"
               (tagged
              ^ "implement Eq for Tag<a> where a : Comparable\n\
                 main = [[[Tag(value = True)]]] == []"));
          test_case "an explicit rule can discard a function parameter" `Quick
            (accepts "Bool"
               "type Field<a> = Field(path : String, get : () -> a)\n\
                implement Eq for Field<a> = same?\n\
                fun same?(x,y) = x.path == y.path\n\
                type Wrapped = Wrapped(Field<() -> Int>)\n\
                w = Wrapped(Field(path = \"x\", get = fn () -> fn () -> 1))\n\
                main = Some([w]) == Some([w])");
          test_case
            "a function field prevents an order without explicit equality"
            `Quick
            (rejects
               "2:26: `Comparable` includes `Eq`, but `Box` does not have it"
               "type Box = Box(() -> Int)\n\
                implement Comparable for Box = first?\n\
                fun first?(x,y) = False\n\
                main=1");
          test_case "a built-in type cannot be given an order by a client"
            `Quick
            (rejects "1:26: this file cannot implement `Comparable` for `Bool`"
               "implement Comparable for Bool = first?\n\
                fun first?(x, y) = False\n\
                main = 1");
          test_case "an order need only imply the derived prerequisites" `Quick
            (accepts "Bool"
               ("import Order\n" ^ marked
              ^ "implement Comparable for Marked<p,a> where a : Comparable = \
                 compare\n\
                 fun compare(x, y) = Order.Equal\n\
                 main = Here(1) < Here(2)"));
          test_case "a generic order still has to imply equality" `Quick
            (hints "add `a : Eq` to the implementation's `where` clause"
               (tagged
              ^ "implement Comparable for Tag<a> = first?\n\
                 fun first?(x,y) = False\n\
                 main=1"));
          test_case "initialization reaches a value through a structural field"
            `Quick
            (orders [ "offset"; "main" ]
               "type Key = Key(n : Int)\n\
                type Row = Row(Option<Key>)\n\
                implement Eq for Key = equal?\n\
                fun equal?(x, y) = x.n + offset == y.n + offset\n\
                main = Row(Some(Key(n = 1))) == Row(Some(Key(n = 2)))\n\
                offset = 10");
          test_case "a structural field cannot hide a value cycle" `Quick
            (rejects "5:1: the value `main` is defined in terms of itself"
               "type Key = Key(Int)\n\
                type Row = Row(Key)\n\
                implement Eq for Key = equal?\n\
                fun equal?(x, y) = main\n\
                main = Row(Key(1)) == Row(Key(2))");
          test_case "initialization follows implicit references" `Quick
            (orders [ "title"; "main" ]
               (label_constraint
              ^ "implement Label for Int = text\n\
                 fun text(x) = title\n\
                 main = label(1)\n\
                 title = \"one\""));
          test_case "an implicit reference cannot close a value cycle" `Quick
            (rejects
               "4:1: these values are defined in terms of each other: `main`, \
                `title`"
               (label_constraint
              ^ "implement Label for Int = text\n\
                 fun text(x) = title\n\
                 main = label(1)\n\
                 title = main"));
        ] );
      ( "constraint visibility",
        [
          test_case "no implementation outside either owner's module" `Quick
            (files_reject
               "main.nite:2:28: this file cannot implement `Labels.Label` for \
                `Bool`"
               [
                 labels_module;
                 ( "main.nite",
                   "import Labels\n\
                    implement Labels.Label for Bool = text\n\
                    fun text(x) = \"hi\"\n\
                    main=1" );
               ]);
          test_case "a member cannot be exposed on its own" `Quick
            (files_reject
               "Labels.nite:1:25: `label` belongs to `Label` and is not \
                exposed on its own"
               [
                 ("Labels.nite", "module Labels exposing (label)\n" ^ int_label);
               ]);
          test_case "nor can the constraint" `Quick
            (files_reject
               "Labels.nite:1:25: the constraint `Label` cannot be exposed \
                without its function"
               [
                 ("Labels.nite", "module Labels exposing (Label)\n" ^ int_label);
               ]);
          test_case
            "an inferred public signature cannot mention a private constraint"
            `Quick
            (files_reject
               "Labels.nite:1:25: `text` is exposed, but its type mentions the \
                private constraint `Label`"
               [
                 ( "Labels.nite",
                   "module Labels exposing (text)\n" ^ label_constraint
                   ^ "fun text(x) = label(x)" );
               ]);
          test_case "a member cannot mention a private type" `Quick
            (files_reject
               "Labels.nite:1:25: `label` is exposed, but its type mentions \
                `Name`, which is private"
               [
                 ( "Labels.nite",
                   "module Labels exposing (Label(..))\n\
                    type Name = Name(String)\n\
                    constraint Label<a> = fun label(x : a) : Name end" );
               ]);
          test_case "a public implementation cannot need a private constraint"
            `Quick
            (files_reject
               "Labels.nite:5:1: this public implementation requires the \
                private constraint `Label`"
               [
                 ( "Labels.nite",
                   "module Labels exposing (Tag(..))\nimport Order\n"
                   ^ label_constraint ^ tagged
                   ^ "implement Comparable for Tag<a> where a : Eq, a : Label \
                      = compare\n\
                      fun compare(x,y) = Order.compare(label(x.value), \
                      label(y.value))" );
               ]);
          test_case "opaque equality can't require a private constraint" `Quick
            (files_reject
               "Tags.nite:4:1: this public implementation requires the private \
                constraint `Label`"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag)\n" ^ label_constraint ^ tagged
                   ^ "implement Eq for Tag<a> where a : Label = same?\n\
                      fun same?(x,y) = label(x.value) == label(y.value)" );
               ]);
          test_case "a private constraint cannot be used by qualification"
            `Quick
            (files_reject "main.nite:2:31: `Labels` does not expose `Label`"
               [
                 ( "Labels.nite",
                   "module Labels exposing (one)\n" ^ int_label
                   ^ "one = label(1)" );
                 ( "main.nite",
                   "import Labels\n\
                    fun f(x : a) where a : Labels.Label = x\n\
                    main=1" );
               ]);
          test_case
            "a private type named Comparable cannot hide the built-in \
             constraint"
            `Quick
            (files_have_signatures [ "main : Bool" ]
               [
                 ( "Foo.nite",
                   "module Foo exposing (Token, make)\n\
                    import Order\n\
                    type Comparable = Tag\n\
                    type Token = Token(Int)\n\
                    implement Comparable for Token = compare\n\
                    implement Eq for Token = equal?\n\
                    fun compare(x,y) = Order.Equal\n\
                    fun equal?(x,y) = True\n\
                    fun make(x) = Token(x)" );
                 ("main.nite", "import Foo\nmain = Foo.make(1) < Foo.make(2)");
               ]);
        ] );
      ( "a constraint that a use does not meet",
        [
          test_case "a Bool where an order is needed" `Quick
            (rejects
               "2:12: argument 1 of `max` must be a value whose type \
                implements `Comparable`, but this is a Bool"
               (generic_max ^ "main = max(True, False)"));
          test_case
            "a Bool where an order is needed names the missing implementation"
            `Quick
            (hints "there is no implementation of `Comparable` for `Bool`"
               (generic_max ^ "main = max(True, False)"));
          test_case "a declared type where an order is needed" `Quick
            (rejects
               "3:12: argument 1 of `max` must be a value whose type \
                implements `Comparable`, but this is a Shape"
               (shape_type ^ generic_max
              ^ "main = max(Circle(1.0), Circle(2.0))"));
          test_case "the two arguments still have to agree" `Quick
            (rejects
               "2:15: argument 2 of `max` must be an Int, but this is a Float"
               (generic_max ^ "main = max(i, f)\ni = 1\nf : Float = 2.5"));
          test_case "a function where equality is needed" `Quick
            (rejects
               "2:13: argument 1 of `same` must be a value that `==` can \
                compare, but this is a function of type `(Int) -> Int`"
               (generic_same ^ "main = same(fn (x) -> x + 1, fn (x) -> x + 1)"));
          test_case "a function where equality is needed gets a hint" `Quick
            (hints "functions don't support equality"
               (generic_same ^ "main = same(fn (x) -> x + 1, fn (x) -> x + 1)"));
          test_case "a constraint that is written is checked the same way"
            `Quick
            (rejects
               "2:12: argument 1 of `max` must be a value whose type \
                implements `Comparable`, but this is a Bool"
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main = max(True, False)");
          test_case "a constructor that was not given its arguments" `Quick
            (rejects
               "2:13: argument 1 of `same` must be a value that `==` can \
                compare, but this is a function of type `(a) -> Option<a>`"
               (generic_same ^ "main = same(Some, Some)"));
          test_case "a constructor that was not given its arguments gets a hint"
            `Quick
            (hints
               "`Some` is a constructor that takes 1 argument, so on its own \
                it is a function; write `Some(…)` to build a value"
               (generic_same ^ "main = same(Some, Some)"));
          test_case "a type that carries a function" `Quick
            (rejects
               "3:27: argument 1 of `same` must be a value that `==` can \
                compare, but this is a Handler"
               (handler_type ^ generic_same
              ^ "fun f(h : Handler) = same(h, h)\nmain = 1"));
          test_case "a type that carries a function is told which constructor"
            `Quick
            (hints
               "the `Handler` constructor can hold functions; compare their \
                results instead"
               (handler_type ^ generic_same
              ^ "fun f(h : Handler) = same(h, h)\nmain = 1"));
          test_case "a type that holds a type that carries a function" `Quick
            (rejects
               "3:27: argument 1 of `same` must be a value that `==` can \
                compare, but this is an Option<Handler>"
               (handler_type ^ generic_same
              ^ "fun f(h : Handler) = same(Some(h), None)\nmain = 1"));
          test_case
            "a type that carries a type that carries a function is told the \
             path"
            `Quick
            (hints
               "the `Wrap` constructor can contain a value of type `Handler`, \
                which can hold a function"
               (handler_type ^ generic_same
              ^ "type Wrap = Wrap(Handler)\n\
                 fun f(w : Wrap) = same(Some(w), None)\n\
                 main = 1"));
          test_case "inside a declared type, an order" `Quick
            (rejects
               "9:15: argument 1 of `insert` must be a Tree<a>, but this is a \
                Tree<Bool>"
               (tree_type
              ^ "fun insert(tree, value) =\n\
                \  match tree with\n\
                \  | Leaf -> Node(Leaf, value, Leaf)\n\
                \  | Node(left, here, right) ->\n\
                \      if value < here then Node(insert(left, value), here, \
                 right) else tree\n\
                \  end\n\
                 bools : Tree<Bool> = Leaf\n\
                 main = insert(bools, False)"));
          test_case "inside a declared type, an order names the type variable"
            `Quick
            (hints
               "`a` needs `Comparable`; there is no implementation of \
                `Comparable` for `Bool`"
               (tree_type
              ^ "fun insert(tree, value) =\n\
                \  match tree with\n\
                \  | Leaf -> Node(Leaf, value, Leaf)\n\
                \  | Node(left, here, right) ->\n\
                \      if value < here then Node(insert(left, value), here, \
                 right) else tree\n\
                \  end\n\
                 bools : Tree<Bool> = Leaf\n\
                 main = insert(bools, False)"));
          test_case "inside a declared type, an equality" `Quick
            (rejects
               "9:17: argument 1 of `contains` must be a Tree<a>, but this is \
                a Tree<(Int) -> Int>"
               (tree_type ^ generic_contains
              ^ "fun inc(n) = n + 1\n\
                 main = contains(Node(Leaf, inc, Leaf), inc)"));
          test_case
            "inside a declared type, an equality names the type variable" `Quick
            (hints "`a` needs `Eq`; functions don't support equality"
               (tree_type ^ generic_contains
              ^ "fun inc(n) = n + 1\n\
                 main = contains(Node(Leaf, inc, Leaf), inc)"));
          test_case "inside a declared type, a type that carries a function"
            `Quick
            (hints
               "`a` needs `Eq`; the `Handler` constructor can hold functions; \
                compare their results instead"
               (tree_type ^ handler_type ^ generic_contains
              ^ "fun f(tree : Tree<Handler>, h : Handler) = contains(tree, h)\n\
                 main = 1"));
          test_case "a type variable without a constraint" `Quick
            (rejects
               "2:35: argument 1 of `same` must be a value that `==` can \
                compare, but this is a value of type `t`"
               (generic_same
              ^ "fun f(x : t, y : t) : Bool = same(x, y)\nmain = 1"));
          test_case "a type variable without a constraint is told what to add"
            `Quick
            (hints "add `where t : Eq` to the signature of `f`"
               (generic_same
              ^ "fun f(x : t, y : t) : Bool = same(x, y)\nmain = 1"));
          test_case
            "a type variable without a constraint where an order is needed"
            `Quick
            (rejects
               "2:31: argument 1 of `max` must be a value whose type \
                implements `Comparable`, but this is a value of type `t`"
               (generic_max ^ "fun f(x : t, y : t) : t = max(x, y)\nmain = 1"));
          test_case
            "a type variable without a constraint where an order is needed \
             gets a hint"
            `Quick
            (hints "add `where t : Comparable` to the signature of `f`"
               (generic_max ^ "fun f(x : t, y : t) : t = max(x, y)\nmain = 1"));
          test_case "a type variable that is only Eq where an order is needed"
            `Quick
            (hints
               "replace `t : Eq` with `t : Comparable` to allow both equality \
                and ordering"
               (generic_max
              ^ "fun f(x : t, y : t) : t where t : Eq = max(x, y)\nmain = 1"));
          test_case "a type variable with the constraint" `Quick
            (accepts "Int"
               (generic_max
              ^ "fun f(x : t, y : t) : t where t : Comparable = max(x, y)\n\
                 main = f(1, 2)"));
          test_case
            "a type variable that is Comparable where equality is needed" `Quick
            (accepts "Bool"
               (generic_same
              ^ "fun f(x : t, y : t) : Bool where t : Comparable = same(x, y)\n\
                 main = f(1, 2)"));
          test_case "a type variable inside a declared type" `Quick
            (hints "add `where t : Eq` to the signature of `f`"
               (generic_same
              ^ "fun f(x : t) : Bool = same(Some(x), None)\nmain = 1"));
          test_case
            "a type variable under a type variable of the function called"
            `Quick
            (rejects
               "8:48: argument 1 of `contains` must be a Tree<a>, but this is \
                a Tree<t>"
               (tree_type ^ generic_contains
              ^ "fun f(tree : Tree<t>, x : t) : Bool = contains(tree, x)\n\
                 main = 1"));
          test_case
            "a type variable under a type variable of the function called gets \
             a hint"
            `Quick
            (hints "`a` needs `Eq`; add `where t : Eq` to the signature of `f`"
               (tree_type ^ generic_contains
              ^ "fun f(tree : Tree<t>, x : t) : Bool = contains(tree, x)\n\
                 main = 1"));
          test_case "one type variable of two is missing from the where clause"
            `Quick
            (hints
               "`Eq` for `Both<a, b>` needs `a : Eq`; add `t : Eq` to the \
                `where` clause of `f`"
               (pair_type ^ generic_same
              ^ "fun f(x : t, y : u) : Bool where u : Eq = same(Both(x, y), \
                 Both(x, y))\n\
                 main = 1"));
          test_case "an annotation that the constraint rules out" `Quick
            (rejects
               "2:31: `pick` is annotated as a function of type `(Bool, Bool) \
                -> Bool`, but its definition is a function of type `(a, a) -> \
                a`"
               (generic_max
              ^ "pick : (Bool, Bool) -> Bool = max\nmain = pick(True, False)"));
          test_case "an annotation that the constraint rules out gets a hint"
            `Quick
            (hints
               "`a` needs `Comparable`; there is no implementation of \
                `Comparable` for `Bool`"
               (generic_max
              ^ "pick : (Bool, Bool) -> Bool = max\nmain = pick(True, False)"));
          test_case "an annotation with functions where equality is needed"
            `Quick
            (hints "`a` needs `Eq`; functions don't support equality"
               (generic_same
              ^ "pick : ((Int) -> Int, (Int) -> Int) -> Bool = same\nmain = 1"));
          test_case "a function passed where the parameter is compared" `Quick
            (rejects
               "3:21: argument 2 of `apply2` must be a value that `==` can \
                compare, but this is a function of type `(a) -> a`"
               (generic_same
              ^ "fun apply2(f : (a, a) -> Bool, x : a) : Bool = f(x, x)\n\
                 main = apply2(same, fn (x) -> x)"));
          test_case "a parameter that was compared is called" `Quick
            (rejects
               "2:31: `x` is a value that `==` can compare, not a function, so \
                it cannot be called"
               (generic_same
              ^ "fun f(x) = if same(x, x) then x(1) else 0\nmain = 1"));
          test_case "a parameter that was compared is called gets a hint" `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a value that `==` can compare"
               (generic_same
              ^ "fun f(x) = if same(x, x) then x(1) else 0\nmain = 1"));
          test_case "a parameter that was ordered is used as a Bool" `Quick
            (rejects
               "2:38: `not` needs a Bool, but this is a value whose type \
                implements `Comparable`"
               (generic_max
              ^ "fun f(x) = if max(x, x) > x then not x else True\nmain = 1"));
          test_case "a parameter that was ordered is used as a Bool gets a hint"
            `Quick
            (hints
               "`x` has no annotation, so its type comes from how it is used, \
                and an earlier use made it a value whose type implements \
                `Comparable`"
               (generic_max
              ^ "fun f(x) = if max(x, x) > x then not x else True\nmain = 1"));
          test_case "what was ordered is matched against a constructor" `Quick
            (rejects
               "2:35: `Some` is a constructor of `Option`, but the value \
                matched here is a value whose type implements `Comparable`"
               (generic_max
              ^ "fun f(x) = match max(x, x) with | Some(y) -> y | None -> 0 end\n\
                 main = 1"));
          test_case "the branches of an if" `Quick
            (rejects
               "2:40: both branches of an `if` must have the same type, but \
                the `else` branch is a Bool, not a value whose type implements \
                `Comparable`"
               (generic_max
              ^ "fun f(x) = if True then max(x, x) else True\nmain = 1"));
          test_case "a comparison of something ordered with a Bool" `Quick
            (rejects
               "2:25: `==` compares two values of the same type, but the left \
                side is a value whose type implements `Comparable` and the \
                right side is a Bool"
               (generic_max ^ "fun f(x) = max(x, x) == True\nmain = 1"));
          test_case
            "a function with a complete signature that calls itself with a \
             function"
            `Quick
            (rejects
               "1:80: argument 1 of `deep` must be a value that `==` can \
                compare, but this is a function of type `() -> t`"
               "fun deep(x : t, n : Int) : Bool where t : Eq = if n == 0 then \
                x == x else deep(fn () -> x, n - 1)\n\
                main = deep(1, 3)");
        ] );
      ( "types that a constraint needs and nothing settles",
        [
          test_case "two constructors without data" `Quick
            (rejects
               "2:8: `same` needs a type for `a` in `(Option<a>, Option<a>) -> \
                Bool`"
               (generic_same ^ "main = same(None, None)"));
          test_case "two constructors without data are told to annotate" `Quick
            (hints "add a type annotation, for example `x : Option<Int>`"
               (generic_same ^ "main = same(None, None)"));
          test_case "in a function" `Quick
            (rejects
               "2:11: `same` needs a type for `a` in `(Option<a>, Option<a>) \
                -> Bool`"
               (generic_same ^ "fun f() = same(None, None)\nmain = f()"));
          test_case "in a function, how it is called does not count" `Quick
            (hints "add a type annotation in `f`, for example `x : Option<Int>`"
               (generic_same ^ "fun f() = same(None, None)\nmain = f()"));
          test_case
            "a constructor without data, passed to a function that compares"
            `Quick
            (rejects
               "3:8: `is_empty` needs a type for `a` in `(Tree<a>) -> Bool`"
               (tree_type
              ^ "fun is_empty(tree) = tree == Leaf\nmain = is_empty(Leaf)"));
          test_case "a constructor without data is told what to annotate" `Quick
            (hints "add a type annotation, for example `x : Tree<Int>`"
               (tree_type
              ^ "fun is_empty(tree) = tree == Leaf\nmain = is_empty(Leaf)"));
          test_case "an order" `Quick
            (rejects "2:42: `max` needs a type for `a` in `(a, a) -> a`"
               (generic_max
              ^ "fun f() = let h = if True then fn (x) -> max(x, x) else fn \
                 (y) -> y in 1\n\
                 main = 1"));
          test_case "an order is told to annotate" `Quick
            (hints "add a type annotation in `f`, for example `x : Int`"
               (generic_max
              ^ "fun f() = let h = if True then fn (x) -> max(x, x) else fn \
                 (y) -> y in 1\n\
                 main = 1"));
          test_case "a local value that is never used" `Quick
            (rejects "2:16: `same` needs a type for `a` in `(a, a) -> Bool`"
               (generic_same ^ "main = let g = same in 1"));
          test_case "a local value in a function" `Quick
            (rejects "2:19: `same` needs a type for `a` in `(a, a) -> Bool`"
               (generic_same ^ "fun f() = let g = same in 1\nmain = f()"));
          test_case
            "a value that keeps the function open is reported as the value"
            `Quick
            (rejects "2:1: `pick` needs a type for `a` in `(a, a) -> a`"
               (generic_max ^ "pick = max\nmain = pick(1, 2)"));
          test_case "a value that keeps the function open is told to annotate"
            `Quick
            (hints
               "try `pick : (Int, Int) -> Int = max`, or use `fun` to allow \
                different types at each call"
               (generic_max ^ "pick = max\nmain = pick(1, 2)"));
          test_case "main cannot be the function" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               (generic_max ^ "main = max"));
          test_case "several types that nothing settles" `Quick
            (rejects
               "3:8: `same` needs types for `a` and `b` in `(Both<Option<a>, \
                Option<b>>, Both<Option<a>, Option<b>>) -> Bool`"
               (pair_type ^ generic_same
              ^ "main = same(Both(None, None), Both(None, None))"));
          test_case
            "a type that the function is generic in and one that it is not"
            `Quick
            (rejects "2:15: `==` needs a type for `b` in `Both<a, Option<b>>`"
               (pair_type
              ^ "fun f(x, y) = Both(x, None) == Both(y, None)\nmain = 1"));
          test_case "a local value that a later use settles" `Quick
            (accepts "Bool" (generic_same ^ "main = let g = same in g(1, 2)"));
          test_case "an annotation on a value settles it" `Quick
            (accepts "Bool"
               (generic_same
              ^ "empty : Option<Int> = None\nmain = same(empty, None)"));
        ] );
      ( "what the backend is told about constraints",
        [
          test_case "the functions that have constraints" `Quick
            (constrains
               [
                 ("max", [ "a : Comparable" ]);
                 ("both", [ "t : Eq"; "a : Comparable" ]);
               ]
               (generic_max
              ^ "fun plain(x) = x\n\
                 fun both(x : t, y) where t : Eq = x == x and y < y\n\
                 main = max(1, 2)"));
          test_case "a program without constraints" `Quick
            (constrains [] "fun is_zero(n : Int) = n == 0\nmain = is_zero(1)");
          test_case "an equality at a type left open stays generic" `Quick
            (comparisons [ "== a" ] (generic_same ^ "main = same(1, 2)"));
          test_case "so does one at a type variable that is written" `Quick
            (comparisons [ "/= a" ]
               "fun same(a : t, b : t) : Bool where t : Eq = a /= b\n\
                main = same(1, 2)");
          test_case "and one at a declared type that holds a type left open"
            `Quick
            (comparisons [ "== Option.Option<a>" ]
               "fun f(x) = Some(x) == None\nmain = f(1)");
          test_case "an order stays generic too" `Quick
            (comparisons [ "> a" ] (generic_max ^ "main = max(1, 2)"));
        ] );
      ( "underscore",
        [
          test_case "a parameter that is not used" `Quick
            (has_type "first" "(a, b) -> a"
               "fun first(x, _) = x\nmain = first(1, 2.0)");
          test_case "several parameters that are not used" `Quick
            (accepts "Int" "fun first(x, _, _) = x\nmain = first(1, 2.0, True)");
          test_case "each has its own type" `Quick
            (has_type "first" "(a, b, c) -> a"
               "fun first(x, _, _) = x\nmain = first(1, 2.0, True)");
          test_case "with an annotation" `Quick
            (has_type "zero" "(Float) -> Int"
               "fun zero(_ : Float) : Int = 0\nmain = zero(1.5)");
          test_case "in an fn" `Quick
            (accepts "Int" (apply ^ "main = apply(fn (_) -> 1, 2.0)"));
          test_case "in a local fun" `Quick
            (accepts "Int" "main = let fun const(x, _) = x in const(1, 2)");
          test_case "still takes an argument" `Quick
            (rejects "2:8: `f` takes 1 argument, but this call passes 0"
               "fun f(_) = 1\nmain = f()");
          test_case "is printed in a signature" `Quick
            (signatures
               [ "fun first(x : a, _ : b, _ : c) : a"; "main : Int" ]
               "fun first(x, _, _) = x\nmain = first(1, 2.0, True)");
          test_case "inside a function with a parameter of that name" `Quick
            (accepts "Int"
               "fun f(_, o) = match o with | Some(_) -> 1 | _ -> 0 end\n\
                main = f(1, Some(2))");
        ] );
      ( "the shapes program",
        [
          test_case "has an Int for main" `Quick (accepts "Int" shapes);
          test_case "its declarations" `Quick
            (signatures
               [
                 "type Shape =\n\
                 \  | Circle(Float)\n\
                 \  | Rectangle(Float, Float)\n\
                  # derives Eq";
                 "type Tree<a> =\n\
                 \  | Leaf\n\
                 \  | Node(Tree<a>, a, Tree<a>)\n\
                  # derives Eq where a : Eq";
                 "fun area(shape : Shape) : Float";
                 "fun insert(tree : Tree<Int>, value : Int) : Tree<Int>";
                 "fun smallest(tree : Tree<a>) : Option<a>";
                 "fun with_default(option : Option<a>, fallback : a) : a";
                 "main : Int";
               ]
               shapes);
          test_case "its comparisons of numbers and a declared type" `Quick
            (comparisons [ "< Int"; "> Int"; "== Option.Option<Shape>" ] shapes);
          test_case "without the annotation, insert works for any order" `Quick
            (has_signature "insert"
               "fun insert(tree : Tree<a>, value : a) : Tree<a> where a : \
                Comparable"
               (tree_type
              ^ "fun insert(tree, value) =\n\
                \  match tree with\n\
                \  | Leaf -> Node(Leaf, value, Leaf)\n\
                \  | Node(left, here, right) ->\n\
                \      if value < here then Node(insert(left, value), here, \
                 right)\n\
                \      else tree\n\
                \  end\n\
                 main = 1"));
        ] );
      ( "bytes",
        [
          test_case "the public functions and their types" `Quick
            (library_functions "Bytes"
               [
                 ("empty", "() -> Bytes");
                 ("length", "(Bytes) -> Int");
                 ("from_list", "(List<Int>) -> Option<Bytes>");
                 ("to_list", "(Bytes) -> List<Int>");
                 ("at", "(Bytes, Int) -> Option<Int>");
                 ("take", "(Bytes, Int) -> Bytes");
                 ("drop", "(Bytes, Int) -> Bytes");
                 ("concat", "(List<Bytes>) -> Bytes");
                 ("from_string", "(String) -> Bytes");
                 ("to_string", "(Bytes) -> Option<String>");
               ]);
          test_case "a built-in type, not a constructor" `Quick
            (hints
               "`Bytes` is a type, not a constructor; use `Bytes.from_list(…)` \
                or `Bytes.from_string(…)`"
               "main = Bytes([1])");
          test_case "not a String" `Quick
            (hints "encode this String as UTF-8 with `Bytes.from_string(…)`"
               {|main : Bytes = "text"|});
          test_case "not a list" `Quick
            (hints
               "use `Bytes.from_list(…)` and handle `None` for a value outside \
                0 through 255"
               "main : Bytes = [1, 2]");
          test_case "not even an empty list" `Quick
            (hints "the empty byte sequence is `Bytes.empty()`"
               "main : Bytes = []");
          test_case "no implicit decoding" `Quick
            (hints
               "`Bytes.to_string(…)` gives `Some(text)` for UTF-8 and `None` \
                for invalid input"
               {|main = "prefix" <> Bytes.empty()|});
          test_case "already encoded" `Quick
            (hints
               "this is already a Bytes value, so there is nothing to convert"
               "main = Bytes.from_string(Bytes.empty())");
          test_case "already decoded" `Quick
            (hints "this is already a String, so there is nothing to convert"
               {|main = Bytes.to_string("text")|});
          test_case "characters are not bytes" `Quick
            (hints
               "`Bytes.to_string` takes a Bytes value; for a List<Char>, use \
                `List.to_string(…)`"
               "main = Bytes.to_string(['a'])");
          test_case "the length in bytes, not characters" `Quick
            (hints
               "`String.length` takes a String; for a Bytes value, use \
                `Bytes.length(…)`"
               "main = String.length(Bytes.empty())");
          test_case "no fields" `Quick
            (hints "write `Bytes.length(data)` or `data |> Bytes.length()`"
               "data = Bytes.empty()\nmain = data.length");
          test_case "join two byte sequences with concat" `Quick
            (hints
               "to join two byte sequences, write `Bytes.concat([left, right])`"
               "main = Bytes.append(Bytes.empty(), Bytes.empty())");
          test_case "slice with drop and take" `Quick
            (hints
               "to take three bytes starting at index 2, write `data |> \
                Bytes.drop(~count = 2) |> Bytes.take(~count = 3)`"
               "main = Bytes.slice(Bytes.empty(), 2, 3)");
          test_case "no concatenation operator" `Quick
            (hints
               "`<>` joins Strings; use `Bytes.concat([left, right])` to join \
                bytes"
               "main = Bytes.empty() <> Bytes.empty()");
          test_case "the operands keep their type in Core" `Quick
            (comparisons [ "== Bytes"; "/= Bytes" ]
               {|x : Bytes = Bytes.empty()
main = x == Bytes.from_string("") and x /= Bytes.from_string("a")|});
          test_case "Bytes meets Eq" `Quick
            (accepts "Bool"
               (generic_same ^ "main = same(Bytes.empty(), Bytes.concat([]))"));
          test_case "no direct order" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is a Bytes value"
               "main = Bytes.empty() < Bytes.empty()");
          test_case "no order after inference" `Quick
            (hints
               "`Bytes` has no order; use `==` to compare contents or \
                `Bytes.length(…)` to compare sizes"
               "fun before(x, y) = x < y and Bytes.length(x) == 1\nmain = 1");
          test_case "Bytes does not meet Comparable" `Quick
            (hints
               "`a` needs `Comparable`; there is no implementation of \
                `Comparable` for `Bytes`"
               "main = List.sort([Bytes.empty()])");
        ] );
      ( "strings",
        [
          test_case "a string" `Quick (accepts "String" {|main = "hello"|});
          test_case "the empty string" `Quick (accepts "String" {|main = ""|});
          test_case "<> joins two strings" `Quick
            (accepts "String" {|main = "hello, " <> "world"|});
          test_case "<> joins several" `Quick
            (accepts "String" {|name = "Ada"
main = "hello, " <> name <> "!"|});
          test_case "an annotation" `Quick
            (accepts "String" {|main : String = "a"|});
          test_case "a parameter that is joined is a String" `Quick
            (has_signature "greet" "fun greet(name : String) : String"
               {|fun greet(name) = "hello, " <> name
main = greet("Ada")|});
          test_case "two strings can be tested for being equal" `Quick
            (accepts "Bool" {|main = "a" == "a" and "a" /= "b"|});
          test_case "an equality of strings" `Quick
            (comparisons [ "== String" ] {|main = "a" == "b"|});
          test_case "a String meets Eq" `Quick
            (accepts "Bool" (generic_same ^ {|main = same("a", "b")|}));
          test_case "a String inside a declared type" `Quick
            (accepts "Option<String>" {|main = Some("a")|});
          test_case "a String in the data of a constructor" `Quick
            (accepts "Named"
               {|type Named = Named(String, Int)
main = Named("a", 1)|});
          test_case "a String as an argument and a result" `Quick
            (has_type "twice" "(String) -> String"
               {|fun twice(text : String) : String = text <> text
main = twice("a")|});
        ] );
      ( "the order of Strings",
        [
          test_case "one String before another" `Quick
            (accepts "Bool" {|main = "a" < "b"|});
          test_case "each of the four operators" `Quick
            (accepts "List<Bool>"
               {|main = ["a" < "b", "a" <= "b", "a" > "b", "a" >= "b"]|});
          test_case "a String meets Comparable" `Quick
            (accepts "String" (generic_max ^ {|main = max("a", "b")|}));
          test_case "a String meets a constraint that is written" `Quick
            (accepts "String"
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main = max(\"a\", \"b\")");
          test_case "a function that orders is still generic" `Quick
            (has_signature "first_of"
               "fun first_of(a : a, b : a) : a where a : Comparable"
               "fun first_of(a, b) = if a < b then a else b\n\
                main = first_of(\"pear\", \"peach\")");
          test_case "an order settles nothing about a parameter" `Quick
            (has_signature "f" "fun f(a : a, b : a) : Bool where a : Comparable"
               "fun f(a, b) = a < b\nmain = f(\"a\", \"b\") and f(1, 2)");
          test_case "a parameter that is ordered and joined is a String" `Quick
            (has_signature "f" "fun f(a : String, b : String) : Bool"
               "fun f(a, b) = a < b <> \"!\"\nmain = f(\"a\", \"b\")");
          test_case "Strings in a declared type that asks for an order" `Quick
            (accepts "Tree<String>"
               "type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>)\n\
                fun insert(tree, value) =\n\
               \  match tree with\n\
               \  | Leaf -> Node(Leaf, value, Leaf)\n\
               \  | Node(left, here, right) ->\n\
               \      if value < here then Node(insert(left, value), here, \
                right)\n\
               \      else Node(left, here, insert(right, value))\n\
               \  end\n\
                main = insert(insert(Leaf, \"b\"), \"a\")");
          test_case "a list of Strings has no order" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is a List<String>"
               {|main = ["a"] < ["b"]|});
          test_case "a list of Strings is told to take the lists apart" `Quick
            (hints
               "to order two lists, take them apart with `match` and compare \
                what is inside"
               {|main = ["a"] < ["b"]|});
          test_case "a list of Chars has no order" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is a List<Char>"
               "main = ['a'] < ['b']");
          test_case "an Option of a String has no order" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is an Option<String>"
               {|main = Some("a") < Some("b")|});
          test_case "an order of Strings" `Quick
            (comparisons [ "< String" ] {|main = "a" < "b"|});
          test_case "each ordering operator" `Quick
            (comparisons
               [ "< String"; "<= String"; "> String"; ">= String" ]
               {|main = ["a" < "b", "a" <= "b", "a" > "b", "a" >= "b"]|});
          test_case "an order of Ints" `Quick
            (comparisons [ "< Int" ] "main = 1 < 2");
          test_case "an order of Floats" `Quick
            (comparisons [ ">= Float" ] "n : Float = 1.5\nmain = n >= 2.5");
          test_case "an order of Chars" `Quick
            (comparisons [ "< Char" ] "main = 'a' < 'b'");
          test_case "a String order is itself a Bool" `Quick
            (comparisons
               [ "== Bool"; "< String"; "== String" ]
               {|main = ("a" < "b") == ("a" == "b")|});
          test_case "an inferred order stays generic for String arguments"
            `Quick
            (comparisons [ "> a" ] (generic_max ^ {|main = max("x", "y")|}));
          test_case "an order under a written constraint does too" `Quick
            (comparisons [ "> a" ]
               "fun max(a : t, b : t) : t where t : Comparable = if a > b then \
                a else b\n\
                main = max(1, 2)");
          test_case "an order that is settled later as one of Strings" `Quick
            (comparisons
               [ "< String"; "== String" ]
               "fun f(a, b) = a < b and a == \"\"\nmain = f(\"\", \"\")");
          test_case "an order that is settled later as one of Ints" `Quick
            (comparisons [ "< Int"; "== Int" ]
               "fun f(a, b) = a < b and a div 1 == 0\nmain = f(1, 2)");
        ] );
      ( "string errors",
        [
          test_case "an Int on the right of <>" `Quick
            (rejects
               "1:15: `<>` needs a String on each side, but this is a number"
               {|main = "a" <> 1|});
          test_case "an Int on the right of <> is told how to convert" `Quick
            (hints "convert this Int with `Int.to_string(…)`"
               {|main = "a" <> 1|});
          test_case "a Float on the right of <> is told how to convert" `Quick
            (hints "convert this Float with `Float.to_string(…)`"
               {|main = "a" <> x
x : Float = 1.5|});
          test_case "an Int on the left of a String" `Quick
            (rejects
               "1:8: `<>` needs a String on each side, but this is a number"
               {|main = 1 <> "a"|});
          test_case "an Int on the left of a String is told how to convert"
            `Quick
            (hints "convert this Int with `Int.to_string(…)`"
               {|main = 1 <> "a"|});
          test_case "a Bool has no conversion" `Quick
            (has_no_hint {|main = "a" <> True|});
          test_case "<> between two Ints, as in OCaml and SQL" `Quick
            (rejects
               "1:8: `<>` needs a String on each side, but this is a number"
               "main = 1 <> 2");
          test_case "<> between two Ints is told about /=" `Quick
            (hints
               "`<>` joins two Strings; to test that two values differ, write \
                `/=`"
               "main = 1 <> 2");
          test_case "<> between two Bools is told about /=" `Quick
            (hints
               "`<>` joins two Strings; to test that two values differ, write \
                `/=`"
               "main = True <> False");
          test_case "<> as a condition" `Quick
            (rejects
               "1:18: the condition of an `if` must be a Bool, but this is a \
                String"
               "fun f(a, b) = if a <> b then 1 else 2\nmain = f(\"\", \"\")");
          test_case "<> as a condition is told about /=" `Quick
            (hints
               "`<>` joins two Strings; to test that two values differ, write \
                `/=`"
               "fun f(a, b) = if a <> b then 1 else 2\nmain = f(\"\", \"\")");
          test_case "a String as a condition gets no hint" `Quick
            (has_no_hint {|main = if "a" then 1 else 2|});
          test_case "<> on lists" `Quick
            (rejects
               "1:8: `<>` needs a String on each side, but this is a List<Int>"
               "main = [1] <> [2]");
          test_case "<> on lists is told about ++" `Quick
            (hints "`<>` joins Strings; use `++` to append lists"
               "main = [1] <> [2]");
          test_case "+ on strings" `Quick
            (rejects "1:8: `+` needs a number, but this is a String"
               {|main = "a" + "b"|});
          test_case "+ on strings is told about <>" `Quick
            (hints "`+` works on numbers; use `<>` to join Strings"
               {|main = "a" + "b"|});
          test_case "+ with a String on the right is told about <>" `Quick
            (hints "`+` works on numbers; use `<>` to join Strings"
               {|main = 1 + "a"|});
          test_case "a Float beside a String is told about <>" `Quick
            (hints "`+` works on numbers; use `<>` to join Strings"
               {|x : Float = 1.5
main = x + "b"|});
          test_case "^ on strings, as in OCaml, is told about <>" `Quick
            (hints "`^` works on numbers; use `<>` to join Strings"
               {|main = "a" ^ "b"|});
          test_case "- on strings gets no hint" `Quick
            (has_no_hint {|main = "a" - "b"|});
          test_case "++ on strings" `Quick
            (rejects "1:8: `++` needs a list on each side, but this is a String"
               {|main = "a" ++ "b"|});
          test_case "++ on strings is told about <>" `Quick
            (hints "`++` appends lists; use `<>` to join Strings"
               {|main = "a" ++ "b"|});
          test_case "a String on the right of ++ is told about <>" `Quick
            (hints "`++` appends lists; use `<>` to join Strings"
               {|main = ["a"] ++ "b"|});
          test_case "an order between a String and an Int" `Quick
            (rejects
               "1:14: `<` compares two values of the same type, but the left \
                side is a String and the right side is a number"
               {|main = "a" < 1|});
          test_case "an order between an Int and a String" `Quick
            (rejects
               "1:12: `<` compares two values of the same type, but the left \
                side is a number and the right side is a String"
               {|main = 1 < "a"|});
          test_case "an order between a String and a decimal" `Quick
            (rejects
               "1:15: `>=` compares two values of the same type, but the left \
                side is a String and the right side is a Rational or Float"
               {|main = "a" >= 1.5|});
          test_case "an equality of a String and an Int" `Quick
            (rejects
               "1:15: `==` compares two values of the same type, but the left \
                side is a String and the right side is a number"
               {|main = "1" == 1|});
          test_case "not on a String" `Quick
            (rejects "1:12: `not` needs a Bool, but this is a String"
               {|main = not "a"|});
          test_case "a String that is called" `Quick
            (rejects
               "1:8: this is a String, not a function, so it cannot be called"
               {|main = "f"(1)|});
          test_case "a String where an Int is declared" `Quick
            (rejects
               "1:14: `main` is annotated as an Int, but its definition is a \
                String"
               {|main : Int = "1"|});
        ] );
      ( "string functions",
        [
          test_case "Int.to_string" `Quick
            (accepts "String" {|main = "n = " <> Int.to_string(42)|});
          test_case "Float.to_string" `Quick
            (accepts "String" {|main = Float.to_string(1.5) <> "!"|});
          test_case "their types" `Quick
            (accepts "List<(Int) -> String>" "main = [Int.to_string]");
          test_case "passed as a value" `Quick
            (accepts "String" (apply ^ "main = apply(Float.to_string, 2.5)"));
          test_case "a Float given to Int.to_string" `Quick
            (rejects
               "1:22: argument 1 of `Int.to_string` must be an Int, but this \
                is a Float"
               "main = Int.to_string(x)\nx : Float = 1.5");
          test_case "a decimal given to Int.to_string is told its twin" `Quick
            (hints
               "`Int.to_string` takes an Int; for a Rational, use \
                `Rational.to_string(…)`"
               "main = Int.to_string(1.5)");
          test_case "an Int given to Float.to_string" `Quick
            (rejects
               "1:24: argument 1 of `Float.to_string` must be a Float, but \
                this is an Int"
               "main = Float.to_string(n)\nn = 1");
          test_case "an Int given to Float.to_string is told its twin" `Quick
            (hints
               "`Float.to_string` takes a Float; for an Int, use \
                `Int.to_string(…)`"
               "main = Float.to_string(n)\nn = 1");
          test_case "converting what is already a String" `Quick
            (hints "this is already a String, so there is nothing to convert"
               {|main = Int.to_string("1")|});
          test_case "wrong number of arguments" `Quick
            (rejects
               "1:8: `Int.to_string` takes 1 argument, but this call passes 2"
               "main = Int.to_string(1, 2)");
          test_case "listed in an import" `Quick
            (accepts "String"
               "import Int exposing (to_string)\nmain = to_string(1)");
          test_case "listed from both modules" `Quick
            (rejects "2:24: `to_string` is already imported"
               "import Int exposing (to_string)\n\
                import Float exposing (to_string)\n\
                main = to_string(1)");
        ] );
      ( "the characters of a String",
        [
          test_case "String.length" `Quick
            (accepts "Int" {|main = String.length("héllo")|});
          test_case "String.at" `Quick
            (accepts "Option<Char>" {|main = String.at("abc", ~index = 1)|});
          test_case "String.take and String.drop" `Quick
            (accepts "String"
               {|main = String.take("midnite", ~count = 3) <> String.drop("midnite", ~count = 5)|});
          test_case "a part from the middle, piped" `Quick
            (accepts "String"
               {|main = "midnite" |> String.drop(~count = 2) |> String.take(~count = 3)|});
          test_case "String.pad_start and String.pad_end" `Quick
            (accepts "String"
               {|main = String.pad_start("7", ~width = 3, ~fill = '0') <> String.pad_end("ab", ~width = 4, ~fill = '.')|});
          test_case "String.to_list" `Quick
            (accepts "List<Char>" {|main = String.to_list("hé")|});
          test_case "List.to_string" `Quick
            (accepts "String" "main = List.to_string(['h', 'i'])");
          test_case "the list of no characters is a String too" `Quick
            (accepts "String" "main = List.to_string([])");
          test_case "a String through the functions of List" `Quick
            (has_signature "backwards" "fun backwards(text : String) : String"
               "fun backwards(text) =\n\
               \  text |> String.to_list() |> List.reverse() |> List.to_string()\n\
                main = backwards(\"stressed\")");
          test_case "a match on the characters of a String" `Quick
            (has_signature "heading?" "fun heading?(line : String) : Bool"
               "fun heading?(line) =\n\
               \  match String.to_list(line) with\n\
               \  | '#' :: _ -> True\n\
               \  | _ -> False\n\
               \  end\n\
                main = heading?(\"# a\")");
          test_case "a function of them as a value" `Quick
            (accepts "List<Int>" {|main = List.map(["a", "bc"], String.length)|});
          test_case "a fill that is a String" `Quick
            (rejects
               "1:52: the argument `fill` of `String.pad_start` must be a \
                Char, but this is a String"
               {|main = String.pad_start("abc", ~width = 5, ~fill = "0")|});
          test_case "a fill that is a String is told the quotes of a Char"
            `Quick
            (hints "a Char is written between single quotes: `'0'`"
               {|main = String.pad_start("abc", ~width = 5, ~fill = "0")|});
          test_case "a fill of several characters is told how many" `Quick
            (hints "a Char is exactly one character, and this String holds 2"
               {|main = String.pad_start("abc", ~width = 5, ~fill = "ab")|});
          test_case "a String given to a function of List with a twin" `Quick
            (rejects
               "1:20: argument 1 of `List.length` must be a List<a>, but this \
                is a String"
               {|main = List.length("abc")|});
          test_case "a String given to a function of List is told its twin"
            `Quick
            (hints
               "`List.length` takes a List<a>; for a String, use \
                `String.length(…)`"
               {|main = List.length("abc")|});
          test_case "each of the four is told its twin" `Quick (fun () ->
              List.iter
                (fun (name, arguments) ->
                  hints
                    (Printf.sprintf
                       "`List.%s` takes a List<a>; for a String, use \
                        `String.%s(…)`"
                       name name)
                    (Printf.sprintf "main = List.%s(\"abc\"%s)" name arguments)
                    ();
                  hints
                    (Printf.sprintf
                       "`String.%s` takes a String; for a List<Int>, use \
                        `List.%s(…)`"
                       name name)
                    (Printf.sprintf "main = String.%s([1, 2]%s)" name arguments)
                    ())
                [
                  ("length", "");
                  ("at", ", ~index = 0");
                  ("take", ", ~count = 1");
                  ("drop", ", ~count = 1");
                ]);
          test_case "a piped String is told the twin too" `Quick
            (hints
               "`List.take` takes a List<a>; for a String, use `String.take(…)`"
               {|main = "abc" |> List.take(~count = 2)|});
          test_case "a String given to another function of List" `Quick
            (rejects
               "1:21: argument 1 of `List.reverse` must be a List<a>, but this \
                is a String"
               {|main = List.reverse("abc")|});
          test_case
            "a String given to another function of List is told the list of \
             its characters"
            `Quick
            (hints
               "a String is not a list; `String.to_list(…)` gives the list of \
                its characters"
               {|main = List.reverse("abc")|});
          test_case "so is one that is piped into List.map" `Quick
            (hints
               "a String is not a list; `String.to_list(…)` gives the list of \
                its characters"
               {|main = "abc" |> List.map(fn (char) -> char)|});
          test_case "a second argument that is a String gets no such hint"
            `Quick
            (has_no_hint {|main = List.take([1], ~count = "a")|});
          test_case "a list given to a function that only String has" `Quick
            (has_no_hint {|main = String.repeat([1], ~times = 2)|});
          test_case "the length of a String read with a dot" `Quick
            (rejects "1:29: `text` is a String, not a record"
               "fun f(text : String) = text.length\nmain = 1");
          test_case
            "the length of a String read with a dot is told the function" `Quick
            (hints "write `String.length(text)` or `text |> String.length()`"
               "fun f(text : String) = text.length\nmain = 1");
          test_case "a method of a String is told the arguments with a name"
            `Quick
            (hints
               "write `String.pad_start(text, ~width = 3, ~fill = '0')` or \
                `text |> String.pad_start(~width = 3, ~fill = '0')`"
               "fun f(text : String) = text.pad_start(3, \"0\")\nmain = 1");
          test_case "a slice" `Quick
            (rejects "1:15: the module `String` has no value named `slice`"
               {|main = String.slice("abc", 1, 2)|});
          test_case "each name for a slice is told to drop and to take" `Quick
            (fun () ->
              List.iter
                (fun written ->
                  hints
                    "there is no slice: drop what comes before the part and \
                     take the part, as in `text |> String.drop(~count = 2) |> \
                     String.take(~count = 3)` for the three characters from \
                     position 2 on"
                    (Printf.sprintf "fun it() = String.%s\nmain = 1" written)
                    ())
                [ "slice"; "sub"; "substring" ]);
          test_case "String.reverse is told to reverse the characters" `Quick
            (hints
               "reverse the list of its characters: `text |> String.to_list() \
                |> List.reverse() |> List.to_string()`"
               {|main = String.reverse("abc")|});
          test_case
            "each name that asks whether a String is empty is told to compare"
            `Quick (fun () ->
              List.iter
                (fun written ->
                  hints "compare it with the empty String: `text == \"\"`"
                    (Printf.sprintf "fun it() = String.%s\nmain = 1" written)
                    ())
                [ "is_empty"; "isEmpty"; "empty?" ]);
        ] );
      ( "splitting, replacing and trimming",
        [
          test_case "String.split" `Quick
            (accepts "List<String>"
               {|main = String.split("a,b,,c", ~separator = ",")|});
          test_case "String.replace" `Quick
            (accepts "String"
               {|main = String.replace("a-b-c", ~each = "-", ~by = "+")|});
          test_case "the three that trim" `Quick
            (accepts "List<String>"
               {|main = [String.trim(" a "), String.trim_start(" a "), String.trim_end(" a ")]|});
          test_case "a split and a join undo each other" `Quick
            (has_signature "same?"
               "fun same?(text : String, separator : String) : Bool"
               "fun same?(text, separator) =\n\
               \  (String.split(text, ~separator) |> List.join(~separator)) == \
                text\n\
                main = same?(\"a,b\", \",\")");
          test_case "the parts of a split are read by a pattern in brackets"
            `Quick
            (has_signature "parse" "fun parse(line : String) : Option<String>"
               "fun parse(line) =\n\
               \  match String.split(line, ~separator = \":\") with\n\
               \  | [name, _] -> Some(String.trim(name))\n\
               \  | _ -> None\n\
               \  end\n\
                main = parse(\"a: 1\")");
          test_case "a trim as a value" `Quick
            (accepts "List<String>"
               {|main = List.map([" a ", "b "], String.trim)|});
          test_case "a separator that is a Char" `Quick
            (rejects
               "1:41: the argument `separator` of `String.split` must be a \
                String, but this is a Char"
               {|main = String.split("a,b", ~separator = ',')|});
          test_case "a separator that is a Char is told the quotes of a String"
            `Quick
            (hints "a String is written between double quotes: `\",\"`"
               {|main = String.split("a,b", ~separator = ',')|});
          test_case "a separator under another name" `Quick
            (rejects "1:29: `String.split` has no parameter named `on`"
               {|main = String.split("a,b", ~on = ",")|});
          test_case "a separator under another name is told the name" `Quick
            (hints "the argument that it takes by name is `~separator`"
               {|main = String.split("a,b", ~on = ",")|});
          test_case "what is replaced under other names" `Quick
            (hints "the arguments that it takes by name are `~each` and `~by`"
               {|main = String.replace("a", ~from = "a", ~to = "b")|});
          test_case "a method that trims is told the function" `Quick
            (hints "write `String.trim(text)` or `text |> String.trim()`"
               "fun f(text : String) = text.trim()\nmain = 1");
          test_case "a method that splits is told the function and its name"
            `Quick
            (hints
               {|write `String.split(text, ~separator = ",")` or `text |> String.split(~separator = ",")`|}
               "fun f(text : String) = text.split(\",\")\nmain = 1");
          test_case "String.lines" `Quick
            (rejects "1:15: the module `String` has no value named `lines`"
               {|main = String.lines("a")|});
          test_case "String.lines is told to split" `Quick
            (hints
               "split the text where a line ends: `String.split(text, \
                ~separator = \"\\n\")`"
               {|main = String.lines("a")|});
        ] );
      ( "changing case",
        [
          test_case "piped and passed as a value" `Quick
            (accepts "List<String>"
               {|main = List.map(["ß" |> String.to_upper()], String.to_lower)|});
          test_case "an imported function still takes a String" `Quick
            (hints "convert this Char with `Char.to_string(…)`"
               "import String exposing (to_lower)\n\
                fun f(c : Char) = to_lower(c)\n\
                main = 1");
          test_case "uppercase is not limited to ASCII" `Quick
            (hints
               "`String.to_upper` changes case for all of Unicode, not just \
                ASCII"
               {|main = String.uppercase_ascii("é")|});
          test_case "lowercase is not limited to ASCII" `Quick
            (hints
               "`String.to_lower` changes case for all of Unicode, not just \
                ASCII"
               {|main = String.lowercase_ascii("É")|});
          test_case "uppercase is not capitalisation" `Quick
            (hints
               "`String.to_upper` changes the whole text, not just the first \
                character"
               {|main = String.capitalize("hello")|});
        ] );
      ( "reading a number",
        [
          test_case "String.to_int" `Quick
            (accepts "Option<Int>" {|main = String.to_int("42")|});
          test_case "String.to_float" `Quick
            (accepts "Option<Float>" {|main = String.to_float("2.5")|});
          test_case "one of them handed to Option.and_then" `Quick
            (accepts "Option<Int>"
               {|main = List.first(["1"]) |> Option.and_then(String.to_int)|});
          test_case "a text that is trimmed and then read" `Quick
            (has_signature "read" "fun read(field : String) : Option<Int>"
               "fun read(field) = field |> String.trim() |> String.to_int()\n\
                main = read(\" 4 \")");
          test_case "an Int given to String.to_int" `Quick
            (rejects
               "1:22: argument 1 of `String.to_int` must be a String, but this \
                is a number"
               "main = String.to_int(5)");
          test_case "an Int given to String.to_int is told it is one already"
            `Quick
            (hints "this is already an Int, so there is nothing to convert"
               "main = String.to_int(5)");
          test_case "a Float given to String.to_float is told it is one already"
            `Quick
            (hints "this is already a Float, so there is nothing to convert"
               "main = String.to_float(x)\nx : Float = 2.5");
          test_case "a base is not an argument" `Quick
            (rejects
               "1:8: `String.to_int` takes 1 argument, but this call passes 2"
               {|main = String.to_int("5", 10)|});
          test_case "a String where an Int is needed" `Quick
            (rejects
               "1:48: the argument `count` of `List.take` must be an Int, but \
                this is a String"
               "fun f(text : String) = List.take([1], ~count = text)\nmain = 1");
          test_case
            "a String literal that writes an Int is told to drop the quotes"
            `Quick
            (hints "an Int is written without quotes: `3`"
               {|main = List.take([1], ~count = "3")|});
          test_case "so is one with a minus" `Quick
            (hints "an Int is written without quotes: `-3`"
               {|main = List.take([1], ~count = "-3")|});
          test_case "a String literal that writes a Float is told the same"
            `Quick
            (hints "a Float is written without quotes: `2.5`"
               {|main = Float.to_int("2.5")|});
          test_case "a String literal that writes an Int beside an operator"
            `Quick
            (rejects "1:8: `*` needs a number, but this is a String"
               "main = \"5\" * 2");
          test_case
            "such a literal beside an operator is told to drop the quotes"
            `Quick
            (hints "an Int is written without quotes: `5`" "main = \"5\" * 2");
          test_case "any other String beside multiplication gets no hint" `Quick
            (has_no_hint "fun f(text : String) = text * 2\nmain = 1");
          test_case "a String beside + is still told about <>" `Quick
            (hints "`+` works on numbers; use `<>` to join Strings"
               "fun f(text : String) = text + 2\nmain = 1");
          test_case "a name of another language without a module" `Quick
            (rejects "1:8: there is no function named `parseInt` in scope"
               {|main = parseInt("5")|});
          test_case "each such name is told the function" `Quick (fun () ->
              List.iter
                (fun (written, function_name) ->
                  hints
                    (Printf.sprintf "the function is `%s`" function_name)
                    (Printf.sprintf "main = %s(\"5\")" written)
                    ())
                [
                  ("int_of_string", "String.to_int");
                  ("parse_int", "String.to_int");
                  ("parseInt", "String.to_int");
                  ("float_of_string", "String.to_float");
                  ("parse_float", "String.to_float");
                  ("parseFloat", "String.to_float");
                ]);
          test_case "to_float without its module is told the two that have one"
            `Quick
            (hints
               "`Int`, `Rational` and `String` each expose a `to_float`: write \
                `Int.to_float`, `Rational.to_float` or `String.to_float`"
               "main = to_float(1)");
        ] );
      ( "characters",
        [
          test_case "a Char" `Quick (accepts "Char" "main = 'a'");
          test_case "an escape" `Quick (accepts "Char" {|main = '\n'|});
          test_case "an annotation" `Quick (accepts "Char" "main : Char = 'a'");
          test_case "a Char as an argument and a result" `Quick
            (has_type "same" "(Char) -> Char"
               "fun same(char : Char) : Char = char\nmain = same('a')");
          test_case "a list of them" `Quick
            (accepts "List<Char>" "main = ['h', 'i']");
          test_case "a Char inside a declared type" `Quick
            (accepts "Option<Char>" "main = Some('a')");
          test_case "a Char in the data of a constructor" `Quick
            (accepts "Key" "type Key = Key(char : Char)\nmain = Key(char = 'a')");
          test_case "two Chars can be tested for being equal" `Quick
            (accepts "Bool" "main = 'a' == 'a' and 'a' /= 'b'");
          test_case "an equality of Chars" `Quick
            (comparisons [ "== Char" ] "main = 'a' == 'b'");
          test_case "a Char meets Eq" `Quick
            (accepts "Bool" (generic_same ^ "main = same('a', 'b')"));
          test_case "Char.to_int" `Quick
            (accepts "Int" "main = Char.to_int('a')");
          test_case "Char.to_string" `Quick
            (accepts "String" {|main = Char.to_string('a') <> "b"|});
          test_case "Int.to_char" `Quick
            (accepts "Option<Char>" "main = Int.to_char(97)");
          test_case "their types" `Quick
            (accepts "List<(Char) -> Int>" "main = [Char.to_int]");
          test_case "a parameter that is converted is a Char" `Quick
            (has_signature "code" "fun code(char : Char) : Int"
               "fun code(char) = Char.to_int(char)\nmain = code('a')");
          test_case "piped" `Quick
            (accepts "String" "main = 'a' |> Char.to_string()");
          test_case "two Chars can be ordered" `Quick
            (accepts "Bool" "main = 'a' < 'b' and 'b' >= 'a'");
          test_case "an order settles that a parameter is a Char" `Quick
            (has_signature "lower?" "fun lower?(char : Char) : Bool"
               "fun lower?(char) = 'a' <= char and char <= 'z'\n\
                main = lower?('a')");
          test_case "a Char meets Comparable" `Quick
            (accepts "Char" (generic_max ^ "main = max('a', 'b')"));
          test_case "Char.digit?" `Quick
            (accepts "Bool" "main = Char.digit?('7')");
          test_case "Char.whitespace?" `Quick
            (accepts "Bool" "main = Char.whitespace?(' ')");
          test_case "the types of the two" `Quick
            (accepts "List<(Char) -> Bool>"
               "main = [Char.digit?, Char.whitespace?]");
          test_case "one of them given to a function of List" `Quick
            (accepts "List<Char>" "main = List.filter(['a', '1'], Char.digit?)");
          test_case "listed in an import" `Quick
            (accepts "Int" "import Char exposing (to_int)\nmain = to_int('a')");
        ] );
      ( "character errors",
        [
          test_case "a type named Char" `Quick
            (rejects "1:6: the type `Char` is already defined"
               "type Char = Char(Int)\nmain = 1");
          test_case "a type named Char is told it is built in" `Quick
            (hints "`Char` is a built-in type" "type Char = Char(Int)\nmain = 1");
          test_case "a Char on the left of <>" `Quick
            (rejects "1:8: `<>` needs a String on each side, but this is a Char"
               {|main = 'a' <> "b"|});
          test_case "a Char literal beside <> is told the quotes of a String"
            `Quick
            (hints "a String is written between double quotes: `\"a\"`"
               {|main = 'a' <> "b"|});
          test_case "the quote of a String is escaped there" `Quick
            (hints "a String is written between double quotes: `\"\\\"\"`"
               {|main = "say " <> '"'|});
          test_case "a Char that is no literal is told how to convert" `Quick
            (hints "convert this Char with `Char.to_string(…)`"
               "fun f(char : Char) = char <> \"b\"\nmain = f('a')");
          test_case "a Char on the left of +" `Quick
            (rejects "1:8: `+` needs a number, but this is a Char"
               "main = 'a' + 1");
          test_case "a Char beside + is told how to convert" `Quick
            (hints "convert this Char with `Char.to_int(…)`" "main = 'a' + 1");
          test_case "a String where a Char is needed" `Quick
            (rejects
               "1:20: argument 1 of `Char.to_int` must be a Char, but this is \
                a String"
               {|main = Char.to_int("a")|});
          test_case "a String of one character is told the quotes of a Char"
            `Quick
            (hints "a Char is written between single quotes: `'a'`"
               {|main = Char.to_int("a")|});
          test_case "the quote of a Char is escaped there" `Quick
            (hints "a Char is written between single quotes: `'\\''`"
               {|main = Char.to_int("'")|});
          test_case "a String of several is told how many" `Quick
            (hints "a Char is exactly one character, and this String holds 2"
               {|main = Char.to_int("ab")|});
          test_case "characters are counted, and not bytes" `Quick
            (hints "a Char is exactly one character, and this String holds 2"
               "main = Char.to_int(\"\xc3\xa9\xf0\x9f\x98\x80\")");
          test_case "a String of none is told so" `Quick
            (hints "a Char is exactly one character, and this String holds none"
               {|main = Char.to_int("")|});
          test_case "a String that is no literal gets no hint" `Quick
            (has_no_hint "fun f(text : String) = Char.to_int(text)\nmain = 1");
          test_case "a Char where a String is declared" `Quick
            (rejects
               "1:17: `main` is annotated as a String, but its definition is a \
                Char"
               "main : String = 'a'");
          test_case "a Char where a String is declared is told the quotes"
            `Quick
            (hints "a String is written between double quotes: `\"a\"`"
               "main : String = 'a'");
          test_case "a Char among Strings is told the quotes" `Quick
            (hints "a String is written between double quotes: `\"b\"`"
               {|main = ["a", 'b']|});
          test_case "an equality of a Char and a String" `Quick
            (rejects
               "1:15: `==` compares two values of the same type, but the left \
                side is a Char and the right side is a String"
               {|main = 'a' == "a"|});
          test_case "an order between a Char and a String" `Quick
            (rejects
               "1:14: `<` compares two values of the same type, but the left \
                side is a Char and the right side is a String"
               {|main = 'a' < "b"|});
          test_case "an order between a Char and an Int" `Quick
            (rejects
               "1:14: `<` compares two values of the same type, but the left \
                side is a Char and the right side is a number"
               "main = 'a' < 98");
          test_case "a String compared with a Char is told the quotes of a Char"
            `Quick
            (hints "a Char is written between single quotes: `'a'`"
               "fun f(char : Char) = char == \"a\"\nmain = f('a')");
          test_case "a String on the left of a Char is told them too" `Quick
            (hints "a Char is written between single quotes: `'a'`"
               "fun f(char : Char) = \"a\" /= char\nmain = f('a')");
          test_case "a String of several compared with a Char is told how many"
            `Quick
            (hints "a Char is exactly one character, and this String holds 2"
               "fun f(char : Char) = char == \"ab\"\nmain = f('a')");
          test_case
            "a Char compared with a String is told the quotes of a String"
            `Quick
            (hints "a String is written between double quotes: `\"a\"`"
               "fun f(text : String) = text == 'a'\nmain = f(\"a\")");
          test_case "a comparison of two names gets no hint about quotes" `Quick
            (has_no_hint
               "fun f(char : Char, text : String) = char == text\n\
                main = f('a', \"a\")");
          test_case "a name of Char that tells a letter from another language"
            `Quick
            (rejects "1:13: the module `Char` has no value named `toUpper`"
               "main = Char.toUpper('a')");
          test_case "testing for letters by comparison" `Quick (fun () ->
              List.iter
                (fun written ->
                  hints
                    "for ASCII letters, compare with a range, as in `'A' <= \
                     char and char <= 'Z'` or `'a' <= char and char <= 'z'`"
                    (Printf.sprintf "fun it() = Char.%s\nmain = 1" written)
                    ())
                [
                  "isUpper";
                  "is_upper";
                  "is_uppercase";
                  "isLower";
                  "is_lower";
                  "is_lowercase";
                  "isAlpha";
                  "is_alpha";
                  "is_alphabetic";
                  "is_letter";
                ]);
          test_case "changing the case of a Char may give a longer String"
            `Quick (fun () ->
              let check_case name spellings =
                List.iter
                  (fun written ->
                    hints
                      (Printf.sprintf
                         "changing case can give more than one character; \
                          write `char |> Char.to_string() |> String.%s()`"
                         name)
                      (Printf.sprintf "fun it() = Char.%s\nmain = 1" written)
                      ())
                  spellings
              in
              check_case "to_upper"
                [
                  "toUpper";
                  "to_upper";
                  "to_uppercase";
                  "uppercase_ascii";
                  "upcase";
                ];
              check_case "to_lower"
                [
                  "toLower";
                  "to_lower";
                  "to_lowercase";
                  "lowercase_ascii";
                  "downcase";
                ]);
          test_case "a module of a program is not told that" `Quick
            (files_hint "`Shape` exposes `area`, `big` and `unit`"
               (with_shape "import Shape\nmain = Shape.toUpper"));
          test_case "a Char given to Int.to_string is told its twin" `Quick
            (hints
               "`Int.to_string` takes an Int; for a Char, use \
                `Char.to_string(…)`"
               "main = Int.to_string('a')");
          test_case "a Char given to Float.to_string is told its twin" `Quick
            (hints
               "`Float.to_string` takes a Float; for a Char, use \
                `Char.to_string(…)`"
               "main = Float.to_string('a')");
          test_case "an Int given to Char.to_string is told its twin" `Quick
            (hints
               "`Char.to_string` takes a Char; for an Int, use \
                `Int.to_string(…)`"
               "main = Char.to_string(1)");
          test_case "a Float given to Char.to_string is told its twin" `Quick
            (hints
               "`Char.to_string` takes a Char; for a Float, use \
                `Float.to_string(…)`"
               "main = Char.to_string(x)\nx : Float = 1.5");
          test_case "an Int given to Char.to_int" `Quick
            (hints "this is already an Int, so there is nothing to convert"
               "main = Char.to_int(97)");
          test_case "a Char given to Int.to_char" `Quick
            (hints "this is already a Char, so there is nothing to convert"
               "main = Int.to_char('a')");
          test_case "a String given to Int.to_char gets no hint" `Quick
            (has_no_hint {|main = Int.to_char("a")|});
          test_case "a function of Char as a method" `Quick
            (rejects "1:12: this is a Char, not a record" "main = 'a'.to_int");
          test_case "a function of Char as a method is told the call" `Quick
            (hints "write `Char.to_int('a')` or `'a' |> Char.to_int()`"
               "main = 'a'.to_int");
          test_case "not on a Char" `Quick
            (rejects "1:12: `not` needs a Bool, but this is a Char"
               "main = not 'a'");
          test_case "a Char that is called" `Quick
            (rejects
               "1:8: this is a Char, not a function, so it cannot be called"
               "main = 'f'(1)");
        ] );
      ( "lists",
        [
          test_case "a list of Ints" `Quick
            (accepts "List<Int>" "main = [1, 2, 3]");
          test_case "a list of Strings" `Quick
            (accepts "List<String>" {|main = ["a", "b"]|});
          test_case "a list of lists" `Quick
            (accepts "List<List<Rational>>" "main = [[1.5], [], [2.5, 3.5]]");
          test_case "a list of functions" `Quick
            (accepts "List<(Int) -> Int>"
               "main = [fn (x) -> x, fn (y) -> y + 1]");
          test_case "a list of a declared type" `Quick
            (accepts "List<Option<Int>>" "main = [None, Some(1)]");
          test_case "a list inside a declared type" `Quick
            (accepts "Option<List<Int>>" "main = Some([1])");
          test_case "a list in the data of a constructor" `Quick
            (accepts "Team"
               {|type Team = Team(String, List<String>)
main = Team("a", ["b", "c"])|});
          test_case "a type that holds a list of itself" `Quick
            (accepts "Rose<Int>"
               "type Rose<a> = Rose(a, List<Rose<a>>)\n\
                main = Rose(1, [Rose(2, []), Rose(3, [])])");
          test_case "an annotation settles the empty list" `Quick
            (accepts "List<Int>" "main : List<Int> = []");
          test_case "the code around it settles the empty list" `Quick
            (accepts "List<Int>" "main = [] ++ [1]");
          test_case ":: puts an element in front" `Quick
            (accepts "List<Int>" "main = 1 :: 2 :: []");
          test_case ":: in front of a list of lists" `Quick
            (accepts "List<List<Int>>" "main = [] :: [[1]]");
          test_case "++ appends" `Quick
            (accepts "List<String>" {|main = ["a"] ++ [] ++ ["b"]|});
          test_case ":: and ++ together" `Quick
            (accepts "List<Int>" "main = 1 :: [2] ++ [3]");
          test_case "a function over any list" `Quick
            (has_signature "length"
               "fun length(list : List<a>) : b where b : Numeric"
               (list_length ^ "main = length([1]) + length([\"a\"])"));
          test_case "a function that builds a list" `Quick
            (has_signature "single" "fun single(x : a) : List<a>"
               "fun single(x) = [x]\nmain = single(1)");
          test_case "a function that returns the empty list" `Quick
            (has_signature "empty" "fun empty() : List<a>"
               "fun empty() = []\nmain = empty() ++ [1]");
          test_case "a function with a local function that carries a list"
            `Quick
            (has_signature "reverse" "fun reverse(list : List<a>) : List<a>"
               "fun reverse(list) =\n\
               \  let\n\
               \    fun go(rest, done) =\n\
               \      match rest with\n\
               \      | [] -> done\n\
               \      | first :: others -> go(others, first :: done)\n\
               \      end\n\
               \  in\n\
               \  go(list, [])\n\
                main = reverse([1, 2, 3])");
          test_case "an annotated list type with a type variable" `Quick
            (has_type "append" "(List<a>, List<a>) -> List<a>"
               "fun append(xs : List<a>, ys : List<a>) : List<a> = xs ++ ys\n\
                main = append([1], [2])");
          test_case "a local empty list has one type" `Quick
            (accepts "List<Int>" "main = let empty = [] in 1 :: empty");
          test_case "an fn that puts an element in front" `Quick
            (accepts "List<Int>"
               (apply ^ "main = apply(fn (list) -> 1 :: list, [])"));
          test_case "an order inside a list is asked of its elements" `Quick
            (has_signature "largest"
               "fun largest(list : List<a>, least : a) : a where a : Comparable"
               "fun largest(list, least) =\n\
               \  match list with\n\
               \  | [] -> least\n\
               \  | first :: rest ->\n\
               \      if first > largest(rest, least) then first\n\
               \      else largest(rest, least)\n\
               \  end\n\
                main = largest([1, 2], 0)");
        ] );
      ( "list errors",
        [
          test_case "elements of two types" `Quick
            (rejects
               ~related:("1:9", "1", "this element is a number")
               "1:12: the elements of a list must have the same type, but this \
                one is a String"
               {|main = [1, "a"]|});
          test_case "the first element that differs is reported" `Quick
            (rejects
               ~related:("1:9", "1", "this element is a Rational or Float")
               "1:20: the elements of a list must have the same type, but this \
                one is a String"
               {|main = [1, 2, 3.0, "a"]|});
          test_case "a Float among Ints is told how to convert" `Quick
            (hints float_to_int_hint "i = 1\nf : Float = 2.0\nmain = [i, f]");
          test_case "an Int among Floats is told how to convert" `Quick
            (hints int_to_float_hint "i = 1\nf : Float = 2.0\nmain = [f, i]");
          test_case "lists of two types in a list" `Quick
            (rejects
               ~related:("1:9", "[1]", "this element is a List<Int>")
               "1:14: the elements of a list must have the same type, but this \
                one is a List<String>"
               {|main = [[1], ["a"]]|});
          test_case "an empty list does not decide the element type" `Quick
            (related "1:13" "[1]" "this element is a List<Int>"
               {|main = [[], [1], ["hello"]]|});
          test_case "no one element decided both halves of the pair" `Quick
            (has_no_related
               {|main = [Pair(Some(1), None), Pair(None, Some(1)), Pair(None, Some("hi"))]|});
          test_case "an element and a list of them" `Quick
            (rejects
               ~related:("1:9", "1", "this element is a number")
               "1:12: the elements of a list must have the same type, but this \
                one is a List<Int>"
               "main = [1, [2]]");
          test_case "the earlier function keeps its own requirements" `Quick
            (related "4:19" "record"
               "this element is a function of type `(Int) uses Time -> Int`"
               (clock
              ^ {|fun record(x : Int) uses Time : Int = x + now()
fun identity(x) = x
main = [identity, record, "other"]|}
               ));
          test_case "no label for a function whose requirements are still open"
            `Quick
            (has_no_related (clock ^ "fun use() = now()\nmain = [use, 1]"));
          test_case "functions of two types" `Quick
            (rejects
               ~related:
                 ( "1:9",
                   "Float.to_int",
                   "this element is a function of type `(Float) -> Option<Int>`"
                 )
               "1:23: the elements of a list must have the same type, but this \
                one is a function of type `(Int) -> Option<Float>`"
               "main = [Float.to_int, Int.to_float]");
          test_case "something that is not a list after ::" `Quick
            (rejects
               "1:13: `::` puts an element in front of a list, but this is a \
                number"
               "main = 1 :: 2");
          test_case "something that is not a list after :: is shown one" `Quick
            (hints
               "a list goes after `::`, as in `first :: [second]` or `first :: \
                []`"
               "main = 1 :: 2");
          test_case "a String after ::" `Quick
            (rejects
               "1:13: `::` puts an element in front of a list, but this is a \
                String"
               {|main = 1 :: "a"|});
          test_case "the list on the wrong side of ::" `Quick
            (rejects
               "1:15: `::` puts an element in front of a list, but this is a \
                number"
               "main = [1] :: 2");
          test_case "the list on the wrong side of :: is told about the end"
            `Quick
            (hints
               "the list goes after `::`; to add an element at the end of a \
                list, write `list ++ [element]`"
               "main = [1] :: 2");
          test_case "an element of another type in front" `Quick
            (rejects
               "1:15: `::` puts an element in front of a list of its own type, \
                but the element is a String and the list is a List<Int>"
               {|main = "a" :: [1]|});
          test_case "an Int in front of Floats" `Quick
            (rejects
               "1:13: `::` puts an element in front of a list of its own type, \
                but the element is an Int and the list is a List<Float>"
               "main = i :: [f]\ni = 1\nf : Float = 2.0");
          test_case "a list in front of a list like it" `Quick
            (rejects
               "1:15: `::` puts an element in front of a list of its own type, \
                but the element is a List<Int> and the list is a List<Int>"
               "main = [1] :: [2]");
          test_case "a list in front of a list like it is told about ++" `Quick
            (hints "to append two lists, write `++`" "main = [1] :: [2]");
          test_case "an element in front of a list of a type variable" `Quick
            (rejects
               "1:38: `::` puts an element in front of a list of its own type, \
                but the element is a number and the list is a List<a>"
               "fun f(xs : List<a>) : List<a> = 1 :: xs\nmain = f([1])");
          test_case "an element on the right of ++" `Quick
            (rejects
               "1:15: `++` needs a list on each side, but this is a number"
               "main = [1] ++ 2");
          test_case "an element on the right of ++ is told to wrap it" `Quick
            (hints
               "to add one element at the end of a list, write a list of one: \
                `list ++ [element]`"
               "main = [1] ++ 2");
          test_case "an element on the left of ++" `Quick
            (rejects "1:8: `++` needs a list on each side, but this is a number"
               "main = 1 ++ [2]");
          test_case "an element on the left of ++ is told about ::" `Quick
            (hints "to put an element in front of a list, write `::`"
               "main = 1 ++ [2]");
          test_case "two elements around ++" `Quick
            (hints "a list of one element is written `[…]`" "main = 1 ++ 2");
          test_case "lists of two types around ++" `Quick
            (rejects
               "1:15: `++` appends two lists of the same type, but the left \
                side is a List<Int> and the right side is a List<String>"
               {|main = [1] ++ ["a"]|});
          test_case "+ on lists, as in Python" `Quick
            (rejects "1:8: `+` needs a number, but this is a List<Int>"
               "main = [1] + [2]");
          test_case "+ on lists is told about ++" `Quick
            (hints "`+` works on numbers; use `++` to append lists"
               "main = [1] + [2]");
          test_case "an order between lists" `Quick
            (rejects
               "1:8: `<` needs a type that implements `Comparable`, but this \
                is a List<Int>"
               "main = [1] < [2]");
          test_case "an order between lists is told there is none" `Quick
            (hints
               "to order two lists, take them apart with `match` and compare \
                what is inside"
               "main = [1] < [2]");
          test_case "a list that is called" `Quick
            (rejects
               "1:8: this is a List<Int>, not a function, so it cannot be \
                called"
               "main = [1, 2](0)");
          test_case "a list where another is declared" `Quick
            (rejects
               "1:39: `f` is declared to return a List<Float>, but its body is \
                a List<Int>"
               "fun f(xs : List<Int>) : List<Float> = xs\nmain = 1");
          test_case "a local empty list cannot be two types" `Quick
            (rejects
               "1:46: `::` puts an element in front of a list of its own type, \
                but the element is a String and the list is a List<Int>"
               {|main = let empty = [] in [1 :: empty, "a" :: empty]|});
          test_case "a local empty list is told why" `Quick
            (hints
               "`empty` is a value, so it has one type, and an earlier use \
                made it a List<Int>; only a `fun` can work for more than one \
                type"
               {|main = let empty = [] in [1 :: empty, "a" :: empty]|});
        ] );
      ( "the empty list on its own",
        [
          test_case "a top-level value that is the empty list" `Quick
            (rejects "1:1: the empty list `empty` needs an element type"
               "empty = []\nmain = 1");
          test_case "is told to annotate it or to write it where it is needed"
            `Quick
            (hints
               "try `empty : List<Int> = []`, or write `[]` where you need it"
               "empty = []\nmain = 1");
          test_case "printing an example does not choose the element type"
            `Quick (fun () ->
              let ty = Types.list (Types.fresh (Types.supply ()) ~level:1) in
              check string "example" "List<Int>" (Types.example ~default:Int ty);
              check string "inferred" "List<a>" (Types.printer [ ty ] ty));
          test_case "a later use does not settle it" `Quick
            (rejects "1:1: the empty list `names` needs an element type"
               "names = []\nmain = \"a\" :: names");
          test_case "main that is the empty list" `Quick
            (rejects "1:1: the empty list `main` needs an element type"
               "main = []");
          test_case "a list of empty lists" `Quick
            (rejects "1:1: `main` needs a type for `a` in `List<List<a>>`"
               "main = [[]]");
          test_case "a list of empty lists is only told to annotate" `Quick
            (hints "try `main : List<List<Int>> = [[]]`" "main = [[]]");
          test_case "a call that returns an empty list is only told to annotate"
            `Quick
            (hints "try `main : List<Int> = …`"
               "fun empty() = []\nmain = empty()");
          test_case "an annotation settles it" `Quick
            (has_type "empty" "List<Int>" "empty : List<Int> = []\nmain = empty");
        ] );
      ( "list types",
        [
          test_case "List with no argument" `Quick
            (rejects
               "1:11: `List` takes 1 type argument, but none is given here"
               "fun f(x : List) = x\nmain = 1");
          test_case "List with two arguments" `Quick
            (rejects "1:11: `List` takes 1 type argument, but this gives it 2"
               "fun f(x : List<Int, Int>) = x\nmain = 1");
          test_case "String with an argument" `Quick
            (rejects
               "1:11: `String` takes no type arguments, but this gives it 1"
               "fun f(x : String<Int>) = x\nmain = 1");
          test_case "List cannot be declared again" `Quick
            (rejects "1:6: the type `List` is already defined"
               "type List<a> = Nil | Cons(a, List<a>)\nmain = 1");
          test_case "List is told to be built in" `Quick
            (hints "`List` is a built-in type"
               "type List<a> = Nil | Cons(a, List<a>)\nmain = 1");
          test_case "String cannot be declared again" `Quick
            (rejects "1:6: the type `String` is already defined"
               "type String = Text(Int)\nmain = 1");
          test_case "String is not an alias" `Quick
            (rejects
               "1:13: `String` is a type, so a constructor without data cannot \
                have its name"
               "type Name = String\nmain = 1");
        ] );
      ( "names from other languages",
        [
          test_case "Maybe is told Option" `Quick
            (hints
               "the type of a value that may not be there is `Option`, as in \
                `Option<Int>`"
               "fun f(x : Maybe<Int>) = 1\nmain = 1");
          test_case "Either is told Result" `Quick
            (hints
               "the type of a value or the reason there is none is `Result`, \
                as in `Result<Int, String>`"
               "x : Either<Int, String> = Ok(1)\nmain = 1");
          test_case "Just" `Quick
            (rejects "1:8: there is no constructor named `Just`"
               "main = Just(1)");
          test_case "Just is told Some" `Quick
            (hints "a value that is there is written `Some(…)`, as in `Some(1)`"
               "main = Just(1)");
          test_case "Just in a pattern is told Some" `Quick
            (hints "a value that is there is written `Some(…)`, as in `Some(1)`"
               "fun f(o) = match o with | Just(x) -> x | Nothing -> 0 end\n\
                main = 1");
          test_case "Nothing is told None" `Quick
            (hints "a value that is not there is written `None`"
               "main : Option<Int> = Nothing");
          test_case "Error is told Err" `Quick
            (hints "a failure is written `Err(…)`, as in `Err(\"not found\")`"
               "fun f(n) = if n == 0 then Error(\"zero\") else Ok(n)\nmain = 1");
          test_case "Error in a pattern of a Result is told Err" `Quick
            (hints "a failure is written `Err(…)`, as in `Err(\"not found\")`"
               "fun f(r : Result<Int, String>) =\n\
               \  match r with | Ok(n) -> n | Error(_) -> 0 end\n\
                main = 1");
          test_case "Just against a value of another type is told its own"
            `Quick
            (hints
               "a list has no constructors with names: it is `[]`, or it is \
                `first :: rest`"
               "main = match [1] with | Just(x) -> x | _ -> 0 end");
          test_case "a program can declare a Just of its own" `Quick
            (accepts "Maybe<Int>"
               "type Maybe<a> = Just(a) | Nothing\nmain = Just(1)");
          test_case "Character" `Quick
            (rejects "1:11: there is no type named `Character`"
               "fun f(x : Character) = x\nmain = 1");
          test_case "Character is told Char" `Quick
            (hints "the type of one character is `Char`"
               "fun f(x : Character) = x\nmain = 1");
          test_case "Rune is told Char" `Quick
            (hints "the type of one character is `Char`"
               "fun f(x : Rune) = x\nmain = 1");
          test_case "Str" `Quick
            (hints "the type of a string is `String`"
               "fun f(x : Str) = x\nmain = 1");
          test_case "Text" `Quick
            (hints "the type of a string is `String`"
               "fun f(x : Text) = x\nmain = 1");
          test_case "Array" `Quick
            (hints "the type of a list is `List`, as in `List<Int>`"
               "fun f(x : Array<Int>) = x\nmain = 1");
          test_case "Vec" `Quick
            (hints "the type of a list is `List`, as in `List<Int>`"
               "fun f(x : Vec<Int>) = x\nmain = 1");
          test_case "Nil" `Quick
            (rejects "1:8: there is no constructor named `Nil`" "main = Nil");
          test_case "Nil is told the empty list" `Quick
            (hints "the empty list is written `[]`" "main = Nil");
          test_case "Empty is told the empty list" `Quick
            (hints "the empty list is written `[]`" "main = Empty");
          test_case "Cons is told the two colons" `Quick
            (hints "a list with a first element is written `first :: rest`"
               "main = Cons(1, Nil)");
          test_case "Nil in a pattern" `Quick
            (rejects "1:25: there is no constructor named `Nil`"
               "main = match [1] with | Nil -> 0 | _ -> 1 end");
          test_case "Nil in a pattern is told the empty list" `Quick
            (hints "the empty list is written `[]`"
               "main = match [1] with | Nil -> 0 | _ -> 1 end");
          test_case "a constructor of another type against a list" `Quick
            (hints
               "a list has no constructors with names: it is `[]`, or it is \
                `first :: rest`"
               "main = match [1] with | Leaf(x) -> 0 | _ -> 1 end");
          test_case "a constructor of the standard library against a list"
            `Quick
            (rejects
               "1:25: `Some` is a constructor of `Option`, but the value \
                matched here is a List<Int>"
               "main = match [1] with | Some(x) -> 0 | _ -> 1 end");
          test_case "String as a constructor" `Quick
            (rejects "1:8: there is no constructor named `String`"
               {|main = String(1)|});
          test_case "String as a constructor is told the conversions" `Quick
            (hints
               "`String` is a type, not a constructor; `Int.to_string(…)`, \
                `Rational.to_string(…)` and `Float.to_string(…)` turn a number \
                into a String"
               {|main = String(1)|});
          test_case "List as a constructor is told the brackets" `Quick
            (hints
               "`List` is a type, not a constructor; a list is written in \
                brackets, as in `[1, 2, 3]`"
               "main = List(1, 2)");
        ] );
      ( "list patterns",
        [
          test_case "the empty list and a first element" `Quick
            (has_signature "first"
               "fun first(list : List<a>) : a where a : Numeric"
               "fun first(list) = match list with | [] -> 0 | x :: _ -> x end\n\
                main = first([1])");
          test_case "the names of a pattern have the types of the list" `Quick
            (has_signature "rest" "fun rest(list : List<a>) : List<a>"
               "fun rest(list) = match list with | [] -> [] | _ :: others -> \
                others end\n\
                main = rest([1])");
          test_case "a list of a fixed length" `Quick
            (has_signature "sum" "fun sum(list : List<a>) : a where a : Numeric"
               "fun sum(list) = match list with | [a, b] -> a + b | _ -> 0 end\n\
                main = sum([1, 2])");
          test_case "a pattern inside a list settles the element" `Quick
            (has_signature "f"
               "fun f(list : List<String>) : a where a : Numeric"
               {|fun f(list) = match list with | ["a", _] -> 1 | _ -> 0 end
main = f([])|});
          test_case "a list inside a constructor" `Quick
            (accepts "Int"
               "fun f(o) = match o with | Some(x :: _) -> x | _ -> 0 end\n\
                main = f(Some([1]))");
          test_case "a constructor inside a list" `Quick
            (accepts "Int"
               "fun f(l) = match l with | Some(x) :: _ -> x | _ -> 0 end\n\
                main = f([Some(1)])");
          test_case "a list of lists" `Quick
            (has_signature "f" "fun f(l : List<List<a>>) : a where a : Numeric"
               "fun f(l) = match l with | (a :: _) :: _ -> a | _ -> 0 end\n\
                main = f([[1]])");
          test_case "a list pattern against an Int" `Quick
            (rejects
               "1:33: this pattern is a list, but the value matched here is an \
                Int"
               "fun f(n : Int) = match n with | [] -> 0 | _ -> 2 end\n\
                main = f(1)");
          test_case "the two colons against an Int" `Quick
            (rejects
               "1:33: this pattern is a list, but the value matched here is an \
                Int"
               "fun f(n : Int) = match n with | a :: b -> 0 | _ -> 2 end\n\
                main = f(1)");
          test_case "a list pattern against a String" `Quick
            (rejects
               "1:36: this pattern is a list, but the value matched here is a \
                String"
               "fun f(n : String) = match n with | a :: b -> 0 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String is told not to be a list" `Quick
            (hints
               "a String is not a list of characters: `String.to_list(…)` \
                gives that list, and a pattern such as `\"http:\" <> rest` \
                matches the start of a String"
               "fun f(n : String) = match n with | a :: b -> 0 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a list pattern against a type variable" `Quick
            (rejects
               "1:39: this pattern is a list, but the value matched here is a \
                value of type `a`"
               "fun f(xs : a) : Int = match xs with | [] -> 0 | _ -> 1 end\n\
                main = 1");
          test_case "an element of the wrong type" `Quick
            (rejects
               "1:40: this pattern is a String, but the value matched here is \
                an Int"
               "fun f(n : List<Int>) = match n with | [\"a\"] -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "a first element of the wrong type" `Quick
            (rejects
               "1:39: this pattern is a String, but the value matched here is \
                an Int"
               "fun f(n : List<Int>) = match n with | \"a\" :: _ -> 0 | _ -> 2 \
                end\n\
                main = f([1])");
          test_case "an element where the rest belongs" `Quick
            (rejects
               "1:44: this is a numeric pattern, but the value matched here is \
                a List<Int>"
               "fun f(n : List<Int>) = match n with | a :: 1 -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "a list where an element belongs" `Quick
            (rejects
               "1:45: this pattern is a list, but the value matched here is an \
                Int"
               "fun f(n : List<Int>) = match n with | 1 :: [[]] -> 0 | _ -> 2 \
                end\n\
                main = f([1])");
          test_case "a constructor against a list" `Quick
            (rejects
               "1:39: `True` is a constructor of `Bool`, but the value matched \
                here is a List<Int>"
               "fun f(n : List<Int>) = match n with | True -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "a name twice in a list" `Quick
            (rejects "1:31: `a` is already defined"
               "fun f(n) = match n with | [a, a] -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "a name twice around the two colons" `Quick
            (rejects "1:32: `a` is already defined"
               "fun f(n) = match n with | a :: a -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "a name that is taken" `Quick
            (rejects "1:27: `n` is already defined"
               "fun f(n) = match n with | n :: _ -> 0 | _ -> 2 end\n\
                main = f([1])");
        ] );
      ( "string patterns",
        [
          test_case "a String" `Quick
            (has_signature "f" "fun f(text : String) : a where a : Numeric"
               {|fun f(text) = match text with | "a" -> 1 | "" -> 2 | _ -> 0 end
main = f("a")|});
          test_case "a String inside a constructor" `Quick
            (accepts "Int"
               {|fun f(o) = match o with | Some("a") -> 1 | _ -> 0 end
main = f(None)|});
          test_case "a String against an Int" `Quick
            (rejects
               "1:33: this pattern is a String, but the value matched here is \
                an Int"
               "fun f(n : Int) = match n with | \"a\" -> 0 | _ -> 2 end\n\
                main = f(1)");
          test_case "a String against a list" `Quick
            (rejects
               "1:39: this pattern is a String, but the value matched here is \
                a List<Int>"
               "fun f(n : List<Int>) = match n with | \"a\" -> 0 | _ -> 2 end\n\
                main = f([1])");
          test_case "an Int against a String" `Quick
            (rejects
               "1:36: this is a numeric pattern, but the value matched here is \
                a String"
               "fun f(n : String) = match n with | 1 -> 0 | _ -> 2 end\n\
                main = f(\"\")");
        ] );
      ( "patterns for the start of a String",
        [
          test_case "the value is a String, and so is the name" `Quick
            (has_signature "f" "fun f(url : String) : String"
               "fun f(url) = match url with | \"http:\" <> rest -> rest | _ -> \
                \"\" end\n\
                main = f(\"http://x\")");
          test_case "a rest that is not named" `Quick
            (has_signature "comment?" "fun comment?(line : String) : Bool"
               "fun comment?(line) = match line with | \"#\" <> _ -> True | _ \
                -> False end\n\
                main = comment?(\"# a\")");
          test_case "inside a constructor" `Quick
            (has_signature "f" "fun f(field : Option<String>) : String"
               "fun f(field) = match field with | Some(\"id:\" <> id) -> id | \
                _ -> \"\" end\n\
                main = f(None)");
          test_case "in a list" `Quick
            (has_signature "f" "fun f(words : List<String>) : String"
               "fun f(words) = match words with | [\"set\", \"x=\" <> value] \
                -> value | _ -> \"\" end\n\
                main = f([])");
          test_case "as the first element of a list" `Quick
            (has_signature "f" "fun f(arguments : List<String>) : List<String>"
               "fun f(arguments) = match arguments with | \"--\" <> flag :: \
                rest -> flag :: rest | _ -> [] end\n\
                main = f([])");
          test_case "the name is a String in the branch" `Quick
            (rejects "1:50: `+` needs a number, but this is a String"
               "fun f(url) = match url with | \"http:\" <> rest -> rest + 1 | \
                _ -> 0 end\n\
                main = f(\"\")");
          test_case "against an Int" `Quick
            (rejects
               "1:33: this pattern is the start of a String, but the value \
                matched here is an Int"
               "fun f(n : Int) = match n with | \"a\" <> rest -> 0 | _ -> 2 end\n\
                main = f(1)");
          test_case "against a Char" `Quick
            (rejects
               "1:34: this pattern is the start of a String, but the value \
                matched here is a Char"
               "fun f(c : Char) = match c with | \"a\" <> _ -> 0 | _ -> 2 end\n\
                main = f('a')");
          test_case "against a list of characters" `Quick
            (rejects
               "1:40: this pattern is the start of a String, but the value \
                matched here is a List<Char>"
               "fun f(c : List<Char>) = match c with | \"a\" <> _ -> 0 | _ -> \
                2 end\n\
                main = f(['a'])");
          test_case "a list of characters is told how one is taken apart" `Quick
            (hints
               "a list of characters is taken apart as a list, as in `first :: \
                rest`; `List.to_string(…)` makes a String of one"
               "fun f(c : List<Char>) = match c with | \"a\" <> _ -> 0 | _ -> \
                2 end\n\
                main = f(['a'])");
          test_case "against a list of Strings gets no such hint" `Quick
            (has_no_hint
               "fun f(c : List<String>) = match c with | \"a\" <> _ -> 0 | _ \
                -> 2 end\n\
                main = f([])");
          test_case "the name is new" `Quick
            (rejects "1:42: `url` is already defined"
               "fun f(url) = match url with | \"http:\" <> url -> url | _ -> \
                \"\" end\n\
                main = f(\"\")");
          test_case "what a function says a value starts with" `Quick
            (accepts "List<Int>"
               "fun step(total, command) = match command with | \"add \" <> n \
                -> total + String.length(n) | \"reset\" -> 0 | _ -> total end\n\
                main = [step(1, \"add 12\"), step(1, \"reset\")]");
        ] );
      ( "character patterns",
        [
          test_case "a Char" `Quick
            (has_signature "f" "fun f(char : Char) : a where a : Numeric"
               {|fun f(char) = match char with | 'a' -> 1 | '\n' -> 2 | _ -> 0 end
main = f('a')|});
          test_case "a Char inside a constructor" `Quick
            (accepts "Int"
               "fun f(o) = match o with | Some('a') -> 1 | _ -> 0 end\n\
                main = f(None)");
          test_case "a Char in front of a list" `Quick
            (has_signature "f" "fun f(chars : List<Char>) : a where a : Numeric"
               "fun f(chars) = match chars with | 'a' :: _ -> 1 | _ -> 0 end\n\
                main = f([])");
          test_case "a Char against an Int" `Quick
            (rejects
               "1:33: this pattern is a Char, but the value matched here is an \
                Int"
               "fun f(n : Int) = match n with | 'a' -> 0 | _ -> 2 end\n\
                main = f(1)");
          test_case "a Char against a String" `Quick
            (rejects
               "1:36: this pattern is a Char, but the value matched here is a \
                String"
               "fun f(n : String) = match n with | 'a' -> 0 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a Char against a String is told the quotes of a String"
            `Quick
            (hints "a String is written between double quotes: `\"a\"`"
               "fun f(n : String) = match n with | 'a' -> 0 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String against a Char" `Quick
            (rejects
               "1:34: this pattern is a String, but the value matched here is \
                a Char"
               "fun f(n : Char) = match n with | \"a\" -> 0 | _ -> 2 end\n\
                main = f('a')");
          test_case "a String against a Char is told the quotes of a Char"
            `Quick
            (hints "a Char is written between single quotes: `'a'`"
               "fun f(n : Char) = match n with | \"a\" -> 0 | _ -> 2 end\n\
                main = f('a')");
          test_case "a String of several against a Char is told how many" `Quick
            (hints "a Char is exactly one character, and this String holds 2"
               "fun f(n : Char) = match n with | \"ab\" -> 0 | _ -> 2 end\n\
                main = f('a')");
          test_case "the empty String against a Char is told it holds none"
            `Quick
            (hints "a Char is exactly one character, and this String holds none"
               "fun f(n : Char) = match n with | \"\" -> 0 | _ -> 2 end\n\
                main = f('a')");
          test_case "an Int against a Char" `Quick
            (rejects
               "1:34: this is a numeric pattern, but the value matched here is \
                a Char"
               "fun f(n : Char) = match n with | 1 -> 0 | _ -> 2 end\n\
                main = f('a')");
        ] );
      ( "coverage of lists",
        [
          test_case "the empty list and the two colons cover a list" `Quick
            (accepts "Int"
               "main = match [1] with | [] -> 0 | first :: _ -> first end");
          test_case "lists of every length up to a rest" `Quick
            (accepts "Int"
               "main = match [1] with | [] -> 0 | [a] -> a | a :: _ :: _ -> a \
                end");
          test_case "a name covers a list" `Quick
            (accepts "Int" "main = match [1] with | [1] -> 0 | _ -> 1 end");
          test_case "lists of lists" `Quick
            (accepts "Int"
               "main = match [[1]] with | [] -> 0 | [] :: _ -> 1 | (a :: _) :: \
                _ -> a end");
          test_case "Bools in a list" `Quick
            (accepts "Int"
               "main = match [True] with | [] -> 0 | True :: _ -> 1 | False :: \
                _ -> 2 end");
          test_case "no branch for a first element" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `_ :: _`"
               "fun f(n) = match n with | [] -> 0 end\nmain = f([1])");
          test_case "no branch for a first element is told what to add" `Quick
            (hints
               "add a branch for it, or finish with `| _ -> …` to match \
                whatever is left"
               "fun f(n) = match n with | [] -> 0 end\nmain = f([1])");
          test_case "no branch for the empty list" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `[]`"
               "fun f(n) = match n with | _ :: _ -> 0 end\nmain = f([1])");
          test_case "no branch for a longer list" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `_ :: _ :: _`"
               "fun f(n) = match n with | [] -> 0 | [_] -> 1 end\nmain = f([1])");
          test_case "brackets alone never cover a list" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `_ :: _ :: _ :: _`"
               "fun f(n) = match n with | [] -> 0 | [_] -> 1 | [_, _] -> 2 end\n\
                main = f([1])");
          test_case "a list of a fixed length that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `[_]`"
               "fun f(n) = match n with | [] -> 0 | _ :: _ :: _ -> 2 end\n\
                main = f([1])");
          test_case "an Int in a list that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `[0]`"
               "fun f(n) = match n with | [] -> 0 | [1] -> 1 | _ :: _ :: _ -> \
                2 end\n\
                main = f([1])");
          test_case "a list in a list that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `[_ :: _]`"
               "fun f(n) = match n with | [] -> 0 | [[]] -> 1 | _ :: _ :: _ -> \
                2 end\n\
                main = f([[1]])");
          test_case "a first element that is a list is written in parentheses"
            `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `(_ :: _) :: _ :: _`"
               "fun f(n) = match n with | [] -> 0 | [_] -> 1 | [] :: _ -> 2 end\n\
                main = f([[1]])");
          test_case "a constructor in a list that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `None :: _`"
               "fun f(n) = match n with | [] -> 0 | Some(_) :: _ -> 1 end\n\
                main = f([Some(1)])");
          test_case "a list in a constructor that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `Some(_ :: _)`"
               "fun f(n) = match n with | None -> 0 | Some([]) -> 1 end\n\
                main = f(Some([1]))");
          test_case "a branch after the two colons" `Quick
            (rejects "1:51: this branch can never be chosen"
               "fun f(n) = match n with | [] -> 0 | _ :: _ -> 1 | [_] -> 2 end\n\
                main = f([1])");
          test_case "a branch after the two colons is told which comes first"
            `Quick
            (related "1:37" "_ :: _"
               "already matches everything this pattern matches"
               "fun f(n) = match n with | [] -> 0 | _ :: _ -> 1 | [_] -> 2 end\n\
                main = f([1])");
          test_case "the empty list twice" `Quick
            (rejects "1:37: this branch can never be chosen"
               "fun f(n) = match n with | [] -> 0 | [] -> 1 | _ -> 2 end\n\
                main = f([1])");
          test_case "the empty list twice is told which comes first" `Quick
            (related "1:27" "[]" "matches exactly the same values"
               "fun f(n) = match n with | [] -> 0 | [] -> 1 | _ -> 2 end\n\
                main = f([1])");
        ] );
      ( "coverage of strings",
        [
          test_case "a name covers every String" `Quick
            (accepts "Int" {|main = match "a" with | "a" -> 1 | other -> 0 end|});
          test_case "no String on its own covers them all" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"\"`"
               "fun f(n) = match n with | \"a\" -> 0 end\nmain = f(\"\")");
          test_case "the example is a String that no branch names" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"a\"`"
               "fun f(n) = match n with | \"\" -> 0 end\nmain = f(\"\")");
          test_case "the example grows until no branch names it" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"aa\"`"
               "fun f(n) = match n with | \"a\" -> 0 | \"\" -> 1 end\n\
                main = f(\"\")");
          test_case "Strings are told that no list of them is enough" `Quick
            (hints
               "no list of strings covers every String; match the rest with a \
                name or with `_`, as in `| _ -> …`"
               "fun f(n) = match n with | \"a\" -> 0 end\nmain = f(\"\")");
          test_case "a String in a list that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `[\"\"]`"
               "fun f(n) = match n with | [\"a\"] -> 0 | [] -> 1 | _ :: _ :: _ \
                -> 2 end\n\
                main = f([\"\"])");
          test_case "a String twice" `Quick
            (rejects "1:38: this branch can never be chosen"
               "fun f(n) = match n with | \"a\" -> 0 | \"a\" -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String twice is told which comes first" `Quick
            (related "1:27" "\"a\"" "matches exactly the same values"
               "fun f(n) = match n with | \"a\" -> 0 | \"a\" -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "the same String written with an escape" `Quick
            (rejects "1:38: this branch can never be chosen"
               "fun f(n) = match n with | \"a\" -> 0 | \"\\u{61}\" -> 1 | _ -> \
                2 end\n\
                main = f(\"\")");
        ] );
      ( "coverage of the starts of Strings",
        [
          test_case "a start and a name cover every String" `Quick
            (accepts "Int"
               {|main = match "ab" with | "a" <> _ -> 1 | other -> 0 end|});
          test_case "no start on its own covers them all" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"\"`"
               "fun f(n) = match n with | \"a\" <> _ -> 0 end\nmain = f(\"\")");
          test_case "nor do several" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"\"`"
               "fun f(n) = match n with | \"a\" <> _ -> 0 | \"b\" <> _ -> 1 end\n\
                main = f(\"\")");
          test_case "starts are told that no list of strings is enough" `Quick
            (hints
               "no list of strings covers every String; match the rest with a \
                name or with `_`, as in `| _ -> …`"
               "fun f(n) = match n with | \"a\" <> _ -> 0 end\nmain = f(\"\")");
          test_case "the example starts with none of them" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"b\"`"
               "fun f(n) = match n with | \"a\" <> _ -> 0 | \"\" -> 1 end\n\
                main = f(\"\")");
          test_case "the example is one that no branch names either" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `\"cc\"`"
               "fun f(n) = match n with | \"a\" <> _ -> 0 | \"b\" <> _ -> 0 | \
                \"\" -> 1 | \"c\" -> 2 end\n\
                main = f(\"\")");
          test_case "a start inside a constructor that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `Some(\"\")`"
               "fun f(n) = match n with | Some(\"a\" <> _) -> 0 | None -> 1 end\n\
                main = f(None)");
          test_case "a longer start under a shorter one" `Quick
            (rejects "1:46: this branch can never be chosen"
               "fun f(n) = match n with | \"http\" <> _ -> 0 | \"https:\" <> \
                rest -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a longer start is told which comes first" `Quick
            (related "1:27" "\"http\" <> _"
               "already matches everything this pattern matches"
               "fun f(n) = match n with | \"http\" <> _ -> 0 | \"https:\" <> \
                rest -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "the longer start first" `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"https:\" <> _ -> 0 | \"http\" <> _ \
                -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "the same start twice" `Quick
            (rejects "1:43: this branch can never be chosen"
               "fun f(n) = match n with | \"a\" <> _ -> 0 | \"a\" <> rest -> 1 \
                | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String under a start that it has" `Quick
            (rejects "1:46: this branch can never be chosen"
               "fun f(n) = match n with | \"http\" <> _ -> 0 | \"http://x\" -> \
                1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "the start itself under it" `Quick
            (rejects "1:46: this branch can never be chosen"
               "fun f(n) = match n with | \"http\" <> _ -> 0 | \"http\" -> 1 | \
                _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String above a start that it has" `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"http\" -> 0 | \"http\" <> _ -> 1 | \
                _ -> 2 end\n\
                main = f(\"\")");
          test_case "a String under a start that it does not have" `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"http\" <> _ -> 0 | \"htt\" -> 1 | \
                \"ftp\" -> 2 | _ -> 3 end\n\
                main = f(\"\")");
          test_case "two starts that neither hides" `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"add \" <> _ -> 0 | \"sub \" <> _ \
                -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a start that only several shorter ones would cover" `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"aa\" <> _ -> 0 | \"ab\" <> _ -> 1 \
                | \"a\" <> _ -> 2 | _ -> 3 end\n\
                main = f(\"\")");
          test_case "a start that is cut inside a character hides nothing"
            `Quick
            (accepts "Int"
               "fun f(n) = match n with | \"\\u{E9}\" <> _ -> 0 | \"\\u{E8}x\" \
                -> 1 | _ -> 2 end\n\
                main = f(\"\")");
          test_case "a name above a start" `Quick
            (rejects "1:40: this branch can never be chosen"
               "fun f(n) = match n with | other -> 0 | \"a\" <> _ -> 1 end\n\
                main = f(\"\")");
          test_case "a start in a pair under a shorter one" `Quick
            (rejects "1:52: this branch can never be chosen"
               "fun f(n) = match n with | Pair(\"a\" <> _, 1) -> 0 | \
                Pair(\"ab\" <> _, 1) -> 1 | _ -> 2 end\n\
                main = f(Pair(\"\", 1))");
          test_case "a start in a pair beside another number" `Quick
            (accepts "Int"
               "fun f(n) = match n with | Pair(\"a\" <> _, 1) -> 0 | \
                Pair(\"ab\" <> _, 2) -> 1 | _ -> 2 end\n\
                main = f(Pair(\"\", 1))");
          test_case "a start in a binding of a let" `Quick
            (rejects
               "1:19: this pattern does not match every value: it leaves out \
                `Pair(\"\", _)`"
               "fun f(pair) = let Pair(\"id:\" <> id, other) = pair in id <> \
                other\n\
                main = f(Pair(\"\", \"\"))");
          test_case "a start in a binding is told to use a match" `Quick
            (hints
               "a binding takes a value apart only where one pattern matches \
                whatever the value is; use a `match`, which has a branch for \
                each case"
               "fun f(pair) = let Pair(\"id:\" <> id, other) = pair in id <> \
                other\n\
                main = f(Pair(\"\", \"\"))");
        ] );
      ( "coverage of characters",
        [
          test_case "a name covers every Char" `Quick
            (accepts "Int" "main = match 'a' with | 'a' -> 1 | other -> 0 end");
          test_case "no Char on its own covers them all" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `'a'`"
               "fun f(n) = match n with | 'b' -> 0 end\nmain = f('b')");
          test_case "the example is a Char that no branch names" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `'c'`"
               "fun f(n) = match n with | 'a' -> 0 | 'b' -> 1 end\n\
                main = f('b')");
          test_case "Chars are told that no list of them is enough" `Quick
            (hints
               "no list of characters covers every Char; match the rest with a \
                name or with `_`, as in `| _ -> …`"
               "fun f(n) = match n with | 'a' -> 0 end\nmain = f('b')");
          test_case "a Char in a list that is missing" `Quick
            (rejects
               "1:12: this `match` does not cover every case: nothing matches \
                `['b']`"
               "fun f(n) = match n with | ['a'] -> 0 | [] -> 1 | _ :: _ :: _ \
                -> 2 end\n\
                main = f([])");
          test_case "a Char twice" `Quick
            (rejects "1:38: this branch can never be chosen"
               "fun f(n) = match n with | 'a' -> 0 | 'a' -> 1 | _ -> 2 end\n\
                main = f('a')");
          test_case "a Char twice is told which comes first" `Quick
            (related "1:27" "'a'" "matches exactly the same values"
               "fun f(n) = match n with | 'a' -> 0 | 'a' -> 1 | _ -> 2 end\n\
                main = f('a')");
          test_case "the same Char written with an escape" `Quick
            (rejects "1:38: this branch can never be chosen"
               "fun f(n) = match n with | 'a' -> 0 | '\\u{61}' -> 1 | _ -> 2 end\n\
                main = f('a')");
          test_case "a Char in a binding of a let leaves the others out" `Quick
            (rejects
               "1:12: this pattern does not match every value: it leaves out \
                `Pair('b', _)`"
               "main = let Pair('a', x) = Pair('a', 1) in x");
        ] );
      ( "comparing lists",
        [
          test_case "two lists can be tested for being equal" `Quick
            (accepts "Bool" "main = [1, 2] == [1, 2] and [1] /= []");
          test_case "an equality of lists" `Quick
            (comparisons [ "== List<Int>" ] "main = [1] == [1]");
          test_case "the empty list takes the type of the other side" `Quick
            (accepts "Bool" {|main = [] == ["a"]|});
          test_case "a list meets Eq when its elements do" `Quick
            (accepts "Bool" (generic_same ^ {|main = same(["a"], [])|}));
          test_case "an equality of lists asks Eq of the elements" `Quick
            (has_signature "is_empty"
               "fun is_empty(list : List<a>) : Bool where a : Eq"
               "fun is_empty(list) = list == []\nmain = is_empty([1])");
          test_case "lists of two types" `Quick
            (rejects
               "1:17: `==` compares two values of the same type, but the left \
                side is a List<String> and the right side is a List<Int>"
               {|main = ["a"] == [1]|});
          test_case "a list of functions" `Quick
            (rejects "1:8: `==` can't compare values of type `List<(a) -> a>`"
               "main = [fn (x) -> x] == []");
          test_case "a list of functions is told why" `Quick
            (hints
               "functions don't support equality; compare their results instead"
               "main = [fn (x) -> x] == []");
          test_case "a list of functions does not meet Eq" `Quick
            (rejects
               "2:13: argument 1 of `same` must be a value that `==` can \
                compare, but this is a List<(a) -> a>"
               (generic_same ^ "main = same([fn (x) -> x], [])"));
          test_case "two empty lists that nothing settles" `Quick
            (rejects "1:8: `==` needs a type for `a` in `List<a>`"
               "main = [] == []");
          test_case "a list does not meet Comparable" `Quick
            (rejects
               "2:12: argument 1 of `max` must be a value whose type \
                implements `Comparable`, but this is a List<Int>"
               (generic_max ^ "main = max([1], [2])"));
          test_case "a Bool in a list does not meet Comparable" `Quick
            (hints
               "`a` needs `Comparable`; there is no implementation of \
                `Comparable` for `Bool`"
               "fun largest(list, least) =\n\
               \  match list with\n\
               \  | [] -> least\n\
               \  | first :: rest ->\n\
               \      if first > largest(rest, least) then first\n\
               \      else largest(rest, least)\n\
               \  end\n\
                main = largest([True], False)");
          test_case "a String in a list meets Comparable" `Quick
            (accepts "String"
               "fun largest(list, least) =\n\
               \  match list with\n\
               \  | [] -> least\n\
               \  | first :: rest ->\n\
               \      if first > largest(rest, least) then first\n\
               \      else largest(rest, least)\n\
               \  end\n\
                main = largest([\"a\"], \"\")");
        ] );
      ( "the greetings program",
        [
          test_case "has a String for main" `Quick (accepts "String" greetings);
          test_case "its declarations" `Quick
            (signatures
               [
                 "fun length(list : List<a>) : b where b : Numeric";
                 "fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>";
                 "fun contains?(list : List<a>, wanted : a) : Bool where a : Eq";
                 "fun join(words : List<String>, separator : String) : String";
                 "fun greeting(name : String) : String";
                 "main : String";
               ]
               greetings);
          test_case "its one comparison of a type left open" `Quick
            (comparisons [ "== a" ] greetings);
        ] );
      ( "main",
        [
          test_case "is required" `Quick
            (rejects "1:18: this file has no `main`" "fun f() : Int = 1");
          test_case "is required even in an empty file" `Quick
            (rejects "1:1: this file has no `main`" "");
          test_case "must be a value" `Quick
            (rejects "1:5: `main` must be a value, not a function"
               "fun main() : Int = 1");
          test_case "declared with fun gets the value to write" `Quick
            (hints "write `main : Int = …` instead of `fun main() …`"
               "fun main() : Int = 1");
          test_case "cannot be a function that was passed along" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               "fun f() : Int = 1\nmain = f");
          test_case "cannot be a returned function" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               (adder ^ "main : (Int) -> Int = adder(1)"));
          test_case "cannot be a function of the library" `Quick
            (rejects "1:1: `main` must be a value, not a function"
               "main = Float.round");
          test_case "that is a function is told to call it" `Quick
            (hints
               "this `main` is a function of type `() -> Int`; call the \
                function, so that `main` is what it returns"
               "fun f() : Int = 1\nmain = f");
          test_case "needs no annotation" `Quick
            (accepts "Float" "fun half(x) = x /. 2.0\nmain = half(3.0)");
          test_case "cannot be a generic function" `Quick
            (rejects "2:1: `main` must be a value, not a function"
               (identity ^ "main = identity"));
          test_case "that is a generic function is told to call it" `Quick
            (hints
               "this `main` is a function of type `(a) -> a`; call the \
                function, so that `main` is what it returns"
               (identity ^ "main = identity"));
          test_case "cannot be declared with fun, annotated or not" `Quick
            (rejects "1:5: `main` must be a value, not a function"
               "fun main(x) = x");
          test_case "of a type that nothing settles" `Quick
            (rejects "2:1: Midnite can't tell what type `main` should have"
               (loop ^ "main = loop()"));
          test_case "of a type that nothing settles is told to annotate" `Quick
            (hints "try `main : Int = …`" (loop ^ "main = loop()"));
        ] );
      ( "modules",
        [
          test_case "a name with its module" `Quick
            (files_have_signatures [ "main : Float" ]
               (with_shape "import Shape\nmain = Shape.area(Shape.unit)"));
          test_case "a name that the import lists" `Quick
            (files_have_signatures [ "main : Float" ]
               (with_shape
                  "import Shape exposing (area, unit)\nmain = area(unit)"));
          test_case "a listed name can still have its module" `Quick
            (files_have_signatures [ "main : Float" ]
               (with_shape
                  "import Shape exposing (area)\nmain = Shape.area(Shape.unit)"));
          test_case "constructors with their module" `Quick
            (files_have_signatures
               [ "shapes : List<Shape.Shape>"; "main : Int" ]
               (with_shape
                  "import Shape\n\
                   shapes = [Shape.unit, Shape.Rectangle(2.0, 3.0)]\n\
                   main = 1"));
          test_case "constructors that the import lists" `Quick
            (files_have_signatures
               [ "shapes : List<Shape>"; "main : Int" ]
               (with_shape
                  "import Shape exposing (Shape(..))\n\
                   shapes = [Circle(1.0), Shape.Rectangle(2.0, 3.0)]\n\
                   main = 1"));
          test_case "a type that the import lists, without its constructors"
            `Quick
            (files_have_signatures
               [ "fun same(shape : Shape) : Shape"; "main : Shape" ]
               (with_shape
                  "import Shape exposing (Shape)\n\
                   fun same(shape : Shape) = shape\n\
                   main = same(Shape.Circle(1.0))"));
          test_case "a type with its module" `Quick
            (files_have_signatures
               [ "fun same(shape : Shape.Shape) : Shape.Shape"; "main : Int" ]
               (with_shape
                  "import Shape\n\
                   fun same(shape : Shape.Shape) : Shape.Shape = shape\n\
                   main = 1"));
          test_case "a type with its module in a type declaration" `Quick
            (files_have_signatures
               [
                 "type Drawing = Drawing(List<Shape.Shape>)\n# derives Eq";
                 "main : Int";
               ]
               (with_shape
                  "import Shape\n\
                   type Drawing = Drawing(List<Shape.Shape>)\n\
                   main = 1"));
          test_case "a pattern with its module" `Quick
            (files_have_signatures
               [ "fun name(shape : Shape.Shape) : String"; "main : String" ]
               (with_shape
                  "import Shape\n\
                   fun name(shape) =\n\
                  \  match shape with\n\
                  \  | Shape.Circle(_) -> \"circle\"\n\
                  \  | Shape.Rectangle(_, _) -> \"rectangle\"\n\
                  \  end\n\
                   main = name(Shape.unit)"));
          test_case "one constructor written both ways covers a match" `Quick
            (files_have_signatures [ "main : Int" ]
               (with_shape
                  "import Shape exposing (Shape(..))\n\
                   main = match Shape.unit with\n\
                  \  | Shape.Circle(_) -> 1\n\
                  \  | Rectangle(_, _) -> 2\n\
                  \  end"));
          test_case "a module's own names need no import" `Quick
            (files_have_signatures
               [
                 "type Shape =\n\
                 \  | Circle(Float)\n\
                 \  | Rectangle(Float, Float)\n\
                  # derives Eq";
                 "type Size =\n  | Small\n  | Big";
                 "type Hidden = Hidden(Int)\n# derives Eq";
                 "unit : Shape";
                 "big : Size";
                 "secret : Int";
                 "fun area(shape : Shape) : Float";
               ]
               [ shape ]);
          test_case "a module shows its private declarations too" `Quick
            (files_have_signatures
               [
                 "get : T";
                 "fun wrap(t : T) : List<T>";
                 "fun other(t : T) : List<T>";
               ]
               [
                 boxed;
                 ( "B.nite",
                   "module B exposing (get)\n\
                    import A exposing (T)\n\
                    get = A.make(3)\n\
                    fun wrap(t : T) = [t]\n\
                    fun other(t : A.T) = [t]" );
               ]);
          test_case "a generic function of another module" `Quick
            (files_have_signatures
               [ "main : List<Box<Int>>" ]
               [
                 ( "A.nite",
                   "module A exposing (Box(..), map, largest)\n\
                    type Box<a> = Box(a)\n\
                    fun map(box, f) = match box with | Box(x) -> Box(f(x)) end\n\
                    fun largest(a, b) = if a > b then a else b" );
                 ( "main.nite",
                   "import A exposing (Box(..))\n\
                    main = [A.map(Box(1), fn (x) -> x + 1), Box(A.largest(3, \
                    4))]" );
               ]);
          test_case "a generic function is generic at every use" `Quick
            (files_have_signatures [ "main : Bool" ]
               [
                 ("A.nite", "module A exposing (same)\nfun same(x) = x");
                 ("main.nite", "import A\nmain = A.same(A.same(1) == 1)");
               ]);
          test_case "a constraint of another module's function" `Quick
            (files_reject
               "main.nite:2:18: argument 1 of `A.largest` must be a value \
                whose type implements `Comparable`, but this is a Bool"
               [
                 ( "A.nite",
                   "module A exposing (largest)\n\
                    fun largest(a, b) = if a > b then a else b" );
                 ("main.nite", "import A\nmain = A.largest(True, False)");
               ]);
          test_case "an import that is not used" `Quick
            (files_have_signatures [ "main : Int" ]
               (with_shape "import Shape\nmain = 1"));
          test_case "a name of a module is free in a file that qualifies it"
            `Quick
            (files_have_signatures
               [
                 "type Shape = Circle\n# derives Eq";
                 "fun area(x : a) : a";
                 "main : Shape";
               ]
               (with_shape
                  "import Shape\n\
                   type Shape = Circle\n\
                   fun area(x) = x\n\
                   main = area(Circle)"));
          test_case "two modules with a constructor of one name" `Quick
            (files_have_signatures [ "main : List<Bool>" ]
               [
                 ("A.nite", "module A exposing (T(..))\ntype T = Zero | A1");
                 ("B.nite", "module B exposing (U(..))\ntype U = Zero | B1");
                 ( "main.nite",
                   "import A exposing (T(..))\n\
                    import B\n\
                    main = [Zero == A1, B.Zero == B.B1]" );
               ]);
          test_case "what a file imports" `Quick test_what_a_file_imports;
          test_case "what a module exposes" `Quick test_what_a_module_exposes;
          test_case "the types of a program as its entry writes them" `Quick
            test_printed_types;
        ] );
      ( "test suites",
        [
          test_case "register tests by the identity of Test.Check" `Quick
            test_suite;
          test_case "types, groups and constraints in a suite" `Quick
            test_suite_interface;
          test_case "a suite still needs a test" `Quick
            (files_reject
               "test/SizeTest.nite:1:8: the test suite `SizeTest` does not \
                list any tests"
               (test_entry ~exposing:"Size(..)" "type Size = Size(Int)"));
          test_case "an omitted test when only the type is listed" `Quick
            (files_reject
               "test/SizeTest.nite:4:5: this looks like a test, but `it` is \
                not listed in the header"
               (test_entry ~exposing:"Size(..)"
                  "type Size = Size(Int)\n\
                   fun it() = Test.equal(Size(1), ~expected = Size(1))"));
          test_case "a test signature cannot mention a private type" `Quick
            (files_reject
               "test/SizeTest.nite:1:27: `it` is exposed, but its type \
                mentions `Size`, which is private"
               (test_entry
                  "type Size = Size(Int)\n\
                   fun it() = Test.equal(Size(1), ~expected = Size(1))"));
          test_case "parameters" `Quick
            (files_reject
               "test/SizeTest.nite:3:5: the test `it` must take no arguments"
               (test_entry "fun it(n) = Test.equal(n, ~expected = 1)"));
          test_case "an eager check is not a test" `Quick
            (files_reject "test/SizeTest.nite:1:27: `it` is not a test function"
               (test_entry "it = Test.equal(1, ~expected = 1)"));
          test_case "a Boolean alone is not a check" `Quick
            (files_reject
               "test/SizeTest.nite:3:12: a test must return a `Test.Check`, \
                but `it` returns `Bool`"
               (test_entry "fun it() = True"));
          test_case "another type also called Check" `Quick
            (files_reject
               "test/SizeTest.nite:3:12: a test must return a `Test.Check`, \
                but `it` returns `Other.Check<a>`"
               [
                 ( "src/Other.nite",
                   "module Other exposing (Check(..))\ntype Check<a> = Pass(a)"
                 );
                 ( "test/SizeTest.nite",
                   "module SizeTest exposing (it)\n\
                    import Other\n\
                    fun it() = Other.Pass(1)" );
               ]);
          test_case "an unbound payload" `Quick
            (files_reject
               "test/SizeTest.nite:3:5: the result of the test `it` is still \
                generic: `Test.Check<a>`"
               (test_entry "fun it() = Test.Pass"));
          test_case "a generic argument of the payload" `Quick
            (files_reject
               "test/SizeTest.nite:3:5: the result of the test `it` is still \
                generic: `Test.Check<Option<a>>`"
               (test_entry "fun it() = Test.equal(None, ~expected = None)"));
          test_case "a generic effect in the payload" `Quick
            (files_reject
               "test/SizeTest.nite:3:5: the result of the test `it` is still \
                generic: `Test.Check<() uses e -> Int>`"
               (test_entry "fun it() : Test.Check<() uses e -> Int> = Test.Pass"));
          test_case "an omitted test" `Quick
            (files_reject
               "test/SizeTest.nite:4:5: this looks like a test, but `extra` is \
                not listed in the header"
               (test_entry
                  "fun it() = Test.equal(1, ~expected = 1)\n\
                   fun extra() = Test.equal(2, ~expected = 2)"));
          test_case "the caller supplies no clock" `Quick
            (files_reject "test/SizeTest.nite:4:5: the test `it` needs `C.Read`"
               (test_entry
                  "import Clock as C\n\
                   fun it() = Test.equal(C.now(), ~expected = 0)"));
          test_case "an outstanding scheduler requirement gets a hint" `Quick
            (files_hint "run the job with `Jobs.simulate` inside the test"
               (test_entry
                  "import Task as Jobs\n\
                   fun it() = Test.equal(Jobs.yield(), ~expected = Unit)"));
        ] );
      ( "names of other modules",
        [
          test_case "a module that is not imported" `Quick
            (files_reject "main.nite:1:8: the module `Shape` is not imported"
               (with_shape "main = Shape.area(1.0)"));
          test_case "a module that is not imported gets a hint" `Quick
            (files_hint
               "a name of another module needs an import: write `import Shape` \
                above the first declaration of this file"
               (with_shape "main = Shape.area(1.0)"));
          test_case "a type of a module that is not imported" `Quick
            (files_reject "main.nite:1:5: the module `Shape` is not imported"
               (with_shape "x : Shape.Shape = 1\nmain = 1"));
          test_case "a pattern of a module that is not imported" `Quick
            (files_reject "main.nite:1:23: the module `Shape` is not imported"
               (with_shape "main = match 1 with | Shape.Circle(_) -> 1 end"));
          test_case "a module that another file imports" `Quick
            (files_reject "main.nite:2:27: the module `A` is not imported"
               [
                 boxed;
                 ("B.nite", "module B exposing (get)\nimport A\nget = A.make(3)");
                 ( "main.nite",
                   "import B\nmain = match B.get with | A.T(n) -> n end" );
               ]);
          test_case "a value the module does not have" `Quick
            (files_reject
               "main.nite:2:14: the module `Shape` has no value named \
                `perimeter`"
               (with_shape "import Shape\nmain = Shape.perimeter(Shape.unit)"));
          test_case "a value the module does not have gets a hint" `Quick
            (files_hint "`Shape` exposes `area`, `big` and `unit`"
               (with_shape "import Shape\nmain = Shape.perimeter(Shape.unit)"));
          test_case "a module that exposes no values says so" `Quick
            (files_hint "`A` exposes no values or functions"
               [
                 ("A.nite", "module A exposing (T)\ntype T = T");
                 ("main.nite", "import A\nmain = A.make");
               ]);
          test_case "a value the module keeps private" `Quick
            (files_reject "main.nite:2:14: `Shape` does not expose `secret`"
               (with_shape "import Shape\nmain = Shape.secret"));
          test_case "a value the module keeps private gets a hint" `Quick
            (files_hint
               "`secret` is private to `Shape`; to use it in another file, add \
                it to the list in `module Shape exposing (…)`"
               (with_shape "import Shape\nmain = Shape.secret"));
          test_case "a type the module keeps private" `Quick
            (files_reject "main.nite:2:11: `Shape` does not expose `Hidden`"
               (with_shape "import Shape\nx : Shape.Hidden = 1\nmain = 1"));
          test_case "a type the module keeps private gets a hint" `Quick
            (files_hint
               "the type `Hidden` is private to `Shape`; to use it in another \
                file, add it to the list in `module Shape exposing (…)`"
               (with_shape "import Shape\nx : Shape.Hidden = 1\nmain = 1"));
          test_case "a type the module does not have" `Quick
            (files_reject
               "main.nite:2:11: the module `Shape` has no type named `Colour`"
               (with_shape "import Shape\nx : Shape.Colour = 1\nmain = 1"));
          test_case "a type the module does not have gets a hint" `Quick
            (files_hint "`Shape` exposes the types `Shape` and `Size`"
               (with_shape "import Shape\nx : Shape.Colour = 1\nmain = 1"));
          test_case "a constructor where a type belongs" `Quick
            (files_reject
               "main.nite:2:11: the module `Shape` has no type named `Circle`"
               (with_shape "import Shape\nx : Shape.Circle = 1\nmain = 1"));
          test_case "a constructor where a type belongs gets a hint" `Quick
            (files_hint
               "`Shape.Circle` is a constructor, not a type; the type it \
                belongs to is `Shape.Shape`"
               (with_shape "import Shape\nx : Shape.Circle = 1\nmain = 1"));
          test_case "a constructor the module does not have" `Quick
            (files_reject
               "main.nite:2:14: the module `Shape` has no constructor named \
                `Triangle`"
               (with_shape "import Shape\nmain = Shape.Triangle"));
          test_case "a constructor the module does not have gets a hint" `Quick
            (files_hint
               "`Shape` exposes the constructors `Circle` and `Rectangle`"
               (with_shape "import Shape\nmain = Shape.Triangle"));
          test_case "a type where a constructor belongs" `Quick
            (files_hint "`Size` is a type of `Shape`, not a constructor"
               (with_shape "import Shape\nmain = Shape.Size"));
          test_case "a constructor of a type the module keeps private" `Quick
            (files_reject
               "main.nite:2:14: the constructor `Hidden` is private to `Shape`"
               (with_shape "import Shape\nmain = Shape.Hidden(1)"));
          test_case "a constructor of a private type gets a hint" `Quick
            (files_hint
               "its type, `Hidden`, is private to `Shape` too; to use it in \
                another file, add `Hidden(..)` to the list in `module Shape \
                exposing (…)`"
               (with_shape "import Shape\nmain = Shape.Hidden(1)"));
          test_case "a name that needs its module" `Quick
            (files_reject
               "main.nite:2:8: there is no function named `area` in scope"
               (with_shape "import Shape\nmain = area(Shape.unit)"));
          test_case "a name that needs its module gets a hint" `Quick
            (files_hint
               "`Shape` exposes `area`: write `Shape.area`, or list it in the \
                import, as in `import Shape exposing (area)`"
               (with_shape "import Shape\nmain = area(Shape.unit)"));
          test_case "a value that needs its module gets a hint" `Quick
            (files_hint
               "`Shape` exposes `unit`: write `Shape.unit`, or list it in the \
                import, as in `import Shape exposing (unit)`"
               (with_shape "import Shape\nmain = unit"));
          test_case "a constructor that needs its module" `Quick
            (files_reject
               "main.nite:2:8: there is no constructor named `Circle`"
               (with_shape "import Shape\nmain = Circle(1.0)"));
          test_case "a constructor that needs its module gets a hint" `Quick
            (files_hint
               "`Shape` exposes the constructor `Circle`: write \
                `Shape.Circle`, or import its type with its constructors, as \
                in `import Shape exposing (Shape(..))`"
               (with_shape "import Shape\nmain = Circle(1.0)"));
          test_case "a constructor in a pattern that needs its module" `Quick
            (files_hint
               "`Shape` exposes the constructor `Circle`: write \
                `Shape.Circle`, or import its type with its constructors, as \
                in `import Shape exposing (Shape(..))`"
               (with_shape
                  "import Shape\n\
                   main = match Shape.unit with | Circle(_) -> 1 end"));
          test_case "a type that needs its module" `Quick
            (files_reject "main.nite:2:5: there is no type named `Size`"
               (with_shape "import Shape\nx : Size = Shape.big\nmain = 1"));
          test_case "a type that needs its module gets a hint" `Quick
            (files_hint
               "`Shape` exposes the type `Size`: write `Shape.Size`, or list \
                it in the import, as in `import Shape exposing (Size)`"
               (with_shape "import Shape\nx : Size = Shape.big\nmain = 1"));
          test_case "a module qualifies its own value" `Quick
            (files_reject "A.nite:3:5: a module does not qualify its own names"
               [ ("A.nite", "module A exposing (f, g)\nf = 1\ng = A.f") ]);
          test_case "a module qualifies its own value gets a hint" `Quick
            (files_hint
               "write `f`: this file is the module `A`, and its own names \
                stand without it"
               [ ("A.nite", "module A exposing (f, g)\nf = 1\ng = A.f") ]);
          test_case "a module qualifies its own type" `Quick
            (files_reject "A.nite:3:5: a module does not qualify its own names"
               [
                 ("A.nite", "module A exposing (T, g)\ntype T = T\ng : A.T = T");
               ]);
          test_case "a standard module without functions" `Quick
            (rejects "1:13: the module `Unit` has no value named `unit`"
               "main = Unit.unit");
          test_case "a standard module without functions gets a hint" `Quick
            (hints "`Unit` exposes no values or functions" "main = Unit.unit");
          test_case "a standard module that is there" `Quick
            (accepts "Float"
               "main = Float.round(1.5, ~mode = Rounding.Truncate)");
          test_case "a value that a standard module does not have" `Quick
            (rejects "1:12: the module `Int` has no value named `max`"
               "main = Int.max");
          test_case "a value that a standard module does not have gets a hint"
            `Quick
            (hints "write `import Order` and use `Order.max`" "main = Int.max");
          test_case "a type of a standard module by its whole name" `Quick
            (accepts "Option<Int>" "main : Option.Option<Int> = Some(1)");
          test_case "a constructor of a standard module by its whole name"
            `Quick
            (accepts "Bool"
               "main = Option.Some(1) == Some(1) and Option.None /= Some(2)");
          test_case "a type that a standard module does not have" `Quick
            (rejects "1:11: the module `Float` has no type named `Float`"
               "x : Float.Float = 1.5\nmain = 1");
          test_case "a type in front of a dot" `Quick
            (rejects "2:8: `Colour` is a type, not a module"
               "type Colour = Red | Green\nmain = Colour.Red");
          test_case "a type in front of its constructor gets a hint" `Quick
            (hints
               "`Red` is a constructor of `Colour`, and a constructor is \
                written on its own: `Red`"
               "type Colour = Red | Green\nmain = Colour.Red");
          test_case "a type in front of another name gets a hint" `Quick
            (files_hint
               "only a module goes in front of a dot, as in `Shape.area` after \
                `import Shape`"
               (with_shape "import Shape exposing (Size)\nmain = Size.big"));
          test_case "a built-in type that is no module" `Quick
            (rejects "1:8: the module `Bool` does not exist yet"
               "main = Bool.negate(True)");
          test_case "a built-in type that is no module gets a hint" `Quick
            (hints
               "the name is kept for the standard library, which has no such \
                module yet"
               "main = Bool.negate(True)");
          test_case "two colons, as in Rust" `Quick
            (files_reject
               "main.nite:2:8: a name of a module is written with a dot, not \
                with `::`"
               (with_shape "import Shape\nmain = Shape::area(Shape.unit)"));
          test_case "two colons get a hint" `Quick
            (files_hint
               "write `Shape.area`; `::` puts an element in front of a list"
               (with_shape "import Shape\nmain = Shape::area(Shape.unit)"));
          test_case "a module on its own" `Quick
            (files_reject "main.nite:2:8: there is no constructor named `Shape`"
               (with_shape "import Shape\nmain = Shape"));
          test_case "a module on its own gets a hint" `Quick
            (files_hint
               "`Shape` is a module, not a constructor; a name of a module is \
                written with a dot, as in `Shape.name`"
               (with_shape "import Shape\nmain = Shape"));
          test_case "an import of a module that was not checked" `Quick
            (rejects "1:8: there is no module named `Shape`"
               "import Shape\nmain = 1");
        ] );
      ( "import lists",
        [
          test_case "a value the module does not have" `Quick
            (files_reject
               "main.nite:1:24: the module `Shape` has no value named \
                `perimeter`"
               (with_shape "import Shape exposing (perimeter)\nmain = 1"));
          test_case "a value the module keeps private" `Quick
            (files_reject "main.nite:1:24: `Shape` does not expose `secret`"
               (with_shape "import Shape exposing (secret)\nmain = 1"));
          test_case "a type the module keeps private" `Quick
            (files_reject "main.nite:1:24: `Shape` does not expose `Hidden`"
               (with_shape "import Shape exposing (Hidden)\nmain = 1"));
          test_case "a type the module does not have" `Quick
            (files_reject
               "main.nite:1:24: the module `Shape` has no type named `Colour`"
               (with_shape "import Shape exposing (Colour)\nmain = 1"));
          test_case "the constructors of a type that keeps them" `Quick
            (files_reject
               "main.nite:1:24: `Shape` exposes the type `Size` without its \
                constructors"
               (with_shape "import Shape exposing (Size(..))\nmain = 1"));
          test_case "the constructors of a type that keeps them get a hint"
            `Quick
            (files_hint
               "write `Size` without the `(..)`: this file can name the type \
                and pass its values along, and only `Shape` can build one or \
                take one apart"
               (with_shape "import Shape exposing (Size(..))\nmain = 1"));
          test_case "a constructor on its own" `Quick
            (files_reject
               "main.nite:1:24: `Circle` is a constructor, and a constructor \
                is not listed on its own"
               (with_shape "import Shape exposing (Circle)\nmain = 1"));
          test_case "a constructor on its own gets a hint" `Quick
            (files_hint
               "a type is imported with all of its constructors or with none: \
                write `Shape(..)`"
               (with_shape "import Shape exposing (Circle)\nmain = 1"));
          test_case "a constructor of a type that keeps them, on its own" `Quick
            (files_reject
               "main.nite:1:24: the constructor `Small` is private to `Shape`"
               (with_shape "import Shape exposing (Small)\nmain = 1"));
          test_case "a name twice" `Quick
            (files_reject "main.nite:1:30: `area` is listed twice"
               (with_shape "import Shape exposing (area, area)\nmain = 1"));
          test_case "a name twice gets a hint" `Quick
            (files_hint "remove one of the two"
               (with_shape "import Shape exposing (area, area)\nmain = 1"));
          test_case "a type twice, once with its constructors" `Quick
            (files_reject "main.nite:1:31: `Shape` is listed twice"
               (with_shape "import Shape exposing (Shape, Shape(..))\nmain = 1"));
          test_case "the main of a module" `Quick
            (files_reject
               "main.nite:1:20: the `main` of a module cannot be used in \
                another module"
               [
                 ("A.nite", "module A exposing (main)\nmain = 1");
                 ("main.nite", "import A exposing (main)\nx = 1");
               ]);
        ] );
      ( "clashes with imports",
        [
          test_case "a declaration" `Quick
            (files_reject "main.nite:2:5: `area` is already defined"
               (with_shape
                  "import Shape exposing (area)\nfun area(x) = x\nmain = 1"));
          test_case "a declaration gets a hint" `Quick
            (files_hint "give this definition a different name"
               (with_shape
                  "import Shape exposing (area)\nfun area(x) = x\nmain = 1"));
          test_case "a value" `Quick
            (files_reject "main.nite:2:1: `unit` is already defined"
               (with_shape "import Shape exposing (unit)\nunit = 1\nmain = 1"));
          test_case "a parameter" `Quick
            (files_reject "main.nite:2:7: `area` is already defined"
               (with_shape
                  "import Shape exposing (area)\nfun f(area) = area\nmain = 1"));
          test_case "a parameter of an fn" `Quick
            (files_reject "main.nite:2:14: `area` is already defined"
               (with_shape
                  "import Shape exposing (area)\n\
                   main = f(fn (area) -> area)\n\
                   fun f(g) = 1"));
          test_case "a local value" `Quick
            (files_reject "main.nite:2:12: `area` is already defined"
               (with_shape
                  "import Shape exposing (area)\nmain = let area = 1 in area"));
          test_case "a name in a pattern" `Quick
            (files_reject "main.nite:2:23: `area` is already defined"
               (with_shape
                  "import Shape exposing (area)\n\
                   main = match 1 with | area -> area end"));
          test_case "a name in a pattern gets a hint" `Quick
            (files_hint
               "to test for equality with `area`, match another name and \
                compare the two in the branch"
               (with_shape
                  "import Shape exposing (area)\n\
                   main = match 1 with | area -> area end"));
          test_case "a type" `Quick
            (files_reject "main.nite:2:6: the type `Shape` is already defined"
               (with_shape
                  "import Shape exposing (Shape)\ntype Shape = A\nmain = 1"));
          test_case "a type gets a hint" `Quick
            (files_hint
               "leave `Shape` out of the import and write `Shape.Shape` for \
                the imported type"
               (with_shape
                  "import Shape exposing (Shape)\ntype Shape = A\nmain = 1"));
          test_case "a constructor" `Quick
            (files_reject
               "main.nite:2:10: the constructor `Circle` is already defined"
               (with_shape
                  "import Shape exposing (Shape(..))\ntype T = Circle\nmain = 1"));
          test_case "a constructor gets a hint" `Quick
            (files_hint
               "import `Shape` without its `(..)` and write `Shape.Circle` for \
                the imported constructor"
               (with_shape
                  "import Shape exposing (Shape(..))\ntype T = Circle\nmain = 1"));
          test_case "a constructor of a type listed without them is free" `Quick
            (files_have_signatures
               [ "type T = Circle\n# derives Eq"; "main : T" ]
               (with_shape
                  "import Shape exposing (Shape)\n\
                   type T = Circle\n\
                   main = Circle"));
          test_case "a value that two imports list" `Quick
            (files_reject "main.nite:2:20: `f` is already imported"
               [
                 ("A.nite", "module A exposing (f)\nf = 1");
                 ("B.nite", "module B exposing (f)\nf = 2");
                 ( "main.nite",
                   "import A exposing (f)\nimport B exposing (f)\nmain = f" );
               ]);
          test_case "a value that two imports list gets a hint" `Quick
            (files_hint "leave it out of this list and write `B.f` for this one"
               [
                 ("A.nite", "module A exposing (f)\nf = 1");
                 ("B.nite", "module B exposing (f)\nf = 2");
                 ( "main.nite",
                   "import A exposing (f)\nimport B exposing (f)\nmain = f" );
               ]);
          test_case "a type that two imports list" `Quick
            (files_reject "main.nite:2:20: the type `T` is already imported"
               [
                 ("A.nite", "module A exposing (T)\ntype T = A1");
                 ("B.nite", "module B exposing (T)\ntype T = B1");
                 ( "main.nite",
                   "import A exposing (T)\nimport B exposing (T)\nmain = 1" );
               ]);
          test_case "a constructor that two imports bring" `Quick
            (files_reject
               "main.nite:2:20: the constructor `Zero` is already imported"
               [
                 ("A.nite", "module A exposing (T(..))\ntype T = Zero | A1");
                 ("B.nite", "module B exposing (U(..))\ntype U = Zero | B1");
                 ( "main.nite",
                   "import A exposing (T(..))\n\
                    import B exposing (U(..))\n\
                    main = 1" );
               ]);
          test_case "a constructor that two imports bring gets a hint" `Quick
            (files_hint
               "write `U` without the `(..)` here and write `B.Zero` for this \
                one"
               [
                 ("A.nite", "module A exposing (T(..))\ntype T = Zero | A1");
                 ("B.nite", "module B exposing (U(..))\ntype U = Zero | B1");
                 ( "main.nite",
                   "import A exposing (T(..))\n\
                    import B exposing (U(..))\n\
                    main = 1" );
               ]);
          test_case "a value of two modules, each with its module" `Quick
            (files_have_signatures
               [ "f : Int"; "main : Int" ]
               [
                 ("A.nite", "module A exposing (f)\nf = 1");
                 ("B.nite", "module B exposing (f)\nf = 2");
                 ("main.nite", "import A\nimport B\nf = 3\nmain = A.f + B.f + f");
               ]);
        ] );
      ( "what a module exposes",
        [
          test_case "a value it does not declare" `Quick
            (files_reject "A.nite:1:20: `f` is not declared in this file"
               [ ("A.nite", "module A exposing (f)\nx = 1") ]);
          test_case "a value it does not declare gets a hint" `Quick
            (files_hint
               "a module exposes what it declares: declare `f` in this file, \
                or take it out of the list"
               [ ("A.nite", "module A exposing (f)\nx = 1") ]);
          test_case "a type it does not declare" `Quick
            (files_reject
               "A.nite:1:20: the type `T` is not declared in this file"
               [ ("A.nite", "module A exposing (T)\nx = 1") ]);
          test_case "a type it does not declare gets a hint" `Quick
            (files_hint
               "a module exposes what it declares: declare `type T = …` in \
                this file, or take it out of the list"
               [ ("A.nite", "module A exposing (T)\nx = 1") ]);
          test_case "a name twice" `Quick
            (files_reject "A.nite:1:23: `x` is listed twice"
               [ ("A.nite", "module A exposing (x, x)\nx = 1") ]);
          test_case "a type twice" `Quick
            (files_reject "A.nite:1:23: `T` is listed twice"
               [ ("A.nite", "module A exposing (T, T(..))\ntype T = T") ]);
          test_case "a constructor on its own" `Quick
            (files_reject
               "A.nite:1:20: `Circle` is a constructor, and a constructor is \
                not listed on its own"
               [
                 ( "A.nite",
                   "module A exposing (Circle)\ntype Shape = Circle | Square" );
               ]);
          test_case "a constructor on its own gets a hint" `Quick
            (files_hint
               "a type is exposed with all of its constructors or with none: \
                write `Shape(..)`, or `Shape` to keep them private"
               [
                 ( "A.nite",
                   "module A exposing (Circle)\ntype Shape = Circle | Square" );
               ]);
          test_case "a type and its constructor of the same name" `Quick
            (files_have_signatures
               [ "type T = T(Int)"; "x : T" ]
               [
                 ( "A.nite",
                   "module A exposing (T, x)\ntype T = T(Int)\nx = T(1)" );
               ]);
          test_case "a function of the standard library" `Quick
            (files_reject "A.nite:1:20: `round` is not declared in this file"
               [ ("A.nite", "module A exposing (round)\nx = 1") ]);
          test_case "a function of the standard library that it lists" `Quick
            (files_hint
               "it is imported from `Float`, and a module exposes only what it \
                declares; a file that needs it imports `Float` too"
               [
                 ( "A.nite",
                   "module A exposing (round)\n\
                    import Float exposing (round)\n\
                    x = 1" );
               ]);
          test_case "a type of the standard library" `Quick
            (files_reject
               "A.nite:1:20: the type `Option` is not declared in this file"
               [ ("A.nite", "module A exposing (Option)\nx = 1") ]);
          test_case "a type of the standard library gets a hint" `Quick
            (files_hint
               "`Option` is a type of the standard library, which every file \
                has without an import"
               [ ("A.nite", "module A exposing (Option)\nx = 1") ]);
          test_case "a type of the standard library with its constructors"
            `Quick
            (files_hint
               "`Result` is a type of the standard library, which every file \
                has without an import"
               [ ("A.nite", "module A exposing (Result(..), x)\nx = Ok(1)") ]);
          test_case "a constructor of the standard library" `Quick
            (files_reject
               "A.nite:1:20: `Some` is a constructor, and a constructor is not \
                listed on its own"
               [ ("A.nite", "module A exposing (Some)\nx = 1") ]);
          test_case "a constructor of the standard library gets a hint" `Quick
            (files_hint
               "`Some` is a constructor of `Option`, a type of the standard \
                library, which every file has without an import"
               [ ("A.nite", "module A exposing (Some)\nx = 1") ]);
          test_case "a constructor it imports" `Quick
            (files_reject
               "B.nite:1:20: `Circle` is a constructor, and a constructor is \
                not listed on its own"
               (with_shape
                  "module B exposing (Circle)\n\
                   import Shape exposing (Shape(..))\n\
                   x = 1"
               |> List.map (fun (path, source) ->
                   ((if path = "main.nite" then "B.nite" else path), source))));
          test_case "a constructor it imports gets a hint" `Quick
            (files_hint
               "it is imported from `Shape`, and a module exposes only what it \
                declares; a file that needs it imports `Shape` too"
               (with_shape
                  "module B exposing (Circle)\n\
                   import Shape exposing (Shape(..))\n\
                   x = 1"
               |> List.map (fun (path, source) ->
                   ((if path = "main.nite" then "B.nite" else path), source))));
          test_case "a value of a type of the standard library" `Quick
            (files_have_signatures [ "main : Option<Int>" ]
               [
                 ("A.nite", "module A exposing (x)\nx : Option<Int> = None");
                 ("main.nite", "import A\nmain = A.x");
               ]);
          test_case "a built-in type" `Quick
            (files_hint
               "`Int` is a built-in type, which every file has without an \
                import"
               [ ("A.nite", "module A exposing (Int)\nx = 1") ]);
          test_case "Bool" `Quick
            (files_hint
               "`Bool` is a built-in type, which every file has without an \
                import"
               [ ("A.nite", "module A exposing (Bool(..))\nx = 1") ]);
          test_case "a value it imports" `Quick
            (files_reject "B.nite:1:20: `make` is not declared in this file"
               [
                 boxed;
                 ( "B.nite",
                   "module B exposing (make)\nimport A exposing (make)\nx = 1"
                 );
               ]);
          test_case "a value it imports gets a hint" `Quick
            (files_hint
               "it is imported from `A`, and a module exposes only what it \
                declares; a file that needs it imports `A` too"
               [
                 boxed;
                 ( "B.nite",
                   "module B exposing (make)\nimport A exposing (make)\nx = 1"
                 );
               ]);
          test_case "a type it imports" `Quick
            (files_reject
               "B.nite:1:20: the type `T` is not declared in this file"
               [
                 boxed;
                 ( "B.nite",
                   "module B exposing (T)\nimport A exposing (T)\nx = 1" );
               ]);
          test_case "a list error comes before a type error" `Quick
            (files_reject "A.nite:1:20: `f` is not declared in this file"
               [ ("A.nite", "module A exposing (f)\nx = 1 + \"a\"") ]);
        ] );
      ( "exposed types",
        [
          test_case "a function that returns a private type" `Quick
            (files_reject
               "A.nite:1:20: `f` is exposed, but its type mentions `Size`, \
                which is private"
               [
                 ( "A.nite",
                   "module A exposing (f)\n\
                    type Size = Small | Big\n\
                    fun f(x) = if x then Small else Big" );
               ]);
          test_case "a function that returns a private type gets a hint" `Quick
            (files_hint
               "the type of `f` is `(Bool) -> Size`; add `Size` to the list, \
                which exposes the type and keeps its constructors private"
               [
                 ( "A.nite",
                   "module A exposing (f)\n\
                    type Size = Small | Big\n\
                    fun f(x) = if x then Small else Big" );
               ]);
          test_case "a function that takes a private type" `Quick
            (files_reject
               "A.nite:1:20: `f` is exposed, but its type mentions `Size`, \
                which is private"
               [
                 ( "A.nite",
                   "module A exposing (f)\n\
                    type Size = Small | Big\n\
                    fun f(size : Size) = 1" );
               ]);
          test_case "a value that holds one" `Quick
            (files_hint
               "the type of `xs` is `List<Size>`; add `Size` to the list, \
                which exposes the type and keeps its constructors private"
               [
                 ( "A.nite",
                   "module A exposing (xs)\n\
                    type Size = Small | Big\n\
                    xs = [Small]" );
               ]);
          test_case "a constructor that carries one" `Quick
            (files_reject
               "A.nite:1:20: `Shape(..)` exposes the constructor `Sized`, and \
                its data mentions `Size`, which is private"
               [
                 ( "A.nite",
                   "module A exposing (Shape(..))\n\
                    type Size = Small | Big\n\
                    type Shape = Sized(List<Size>) | Dot" );
               ]);
          test_case "a constructor that carries one gets a hint" `Quick
            (files_hint
               "add `Size` to the list, which exposes the type and keeps its \
                constructors private; or write `Shape` without the `(..)`, \
                which keeps `Sized` private too"
               [
                 ( "A.nite",
                   "module A exposing (Shape(..))\n\
                    type Size = Small | Big\n\
                    type Shape = Sized(List<Size>) | Dot" );
               ]);
          test_case "a type without its constructors can carry one" `Quick
            (files_have_signatures
               [
                 "type Size =\n  | Small\n  | Big\n# derives Eq";
                 "type Shape =\n  | Sized(Size)\n  | Dot";
               ]
               [
                 ( "A.nite",
                   "module A exposing (Shape)\n\
                    type Size = Small | Big\n\
                    type Shape = Sized(Size) | Dot" );
               ]);
          test_case "the type alone is enough" `Quick
            (files_have_signatures
               [ "type Size =\n  | Small\n  | Big"; "fun f(x : Bool) : Size" ]
               [
                 ( "A.nite",
                   "module A exposing (f, Size)\n\
                    type Size = Small | Big\n\
                    fun f(x) = if x then Small else Big" );
               ]);
          test_case "a type of another module needs no listing" `Quick
            (files_have_signatures [ "fun f(n : Int) : A.T" ]
               [
                 boxed;
                 ( "B.nite",
                   "module B exposing (f)\nimport A\nfun f(n) = A.make(n)" );
               ]);
          test_case "a private function can use a private type" `Quick
            (files_have_signatures
               [
                 "type Size =\n  | Small\n  | Big\n# derives Eq";
                 "fun f(x : Bool) : Size";
                 "y : Int";
               ]
               [
                 ( "A.nite",
                   "module A exposing (y)\n\
                    type Size = Small | Big\n\
                    fun f(x) = if x then Small else Big\n\
                    y = 1" );
               ]);
          test_case "main follows the rule" `Quick
            (files_reject
               "A.nite:1:20: `main` is exposed, but its type mentions `R`, \
                which is private"
               [ ("A.nite", "module A exposing (main)\ntype R = R\nmain = R") ]);
        ] );
      ( "opaque types",
        [
          test_case "a constructor in an expression" `Quick
            (files_reject
               "main.nite:2:14: the constructor `Small` is private to `Shape`"
               (with_shape "import Shape\nmain = Shape.Small"));
          test_case "a constructor in an expression gets a hint" `Quick
            (files_hint
               "`Shape` exposes the type `Size` without its constructors, so \
                only `Shape` can build a value of it or take one apart; use \
                the functions that `Shape` exposes for that"
               (with_shape "import Shape\nmain = Shape.Small"));
          test_case "a constructor in a pattern" `Quick
            (files_reject
               "main.nite:2:37: the constructor `Small` is private to `Shape`"
               (with_shape
                  "import Shape\n\
                   main = match Shape.big with | Shape.Small -> 1 | _ -> 2 end"));
          test_case "a constructor without its module" `Quick
            (files_reject "main.nite:2:8: there is no constructor named `Small`"
               (with_shape "import Shape exposing (Size)\nmain = Small"));
          test_case "a constructor without its module has the usual hint" `Quick
            (files_hint
               "a constructor is declared by a `type`, as in `type Shape = \
                Circle(Float)`; `True` and `False` are built in"
               (with_shape "import Shape exposing (Size)\nmain = Small"));
          test_case "a match with a name" `Quick
            (files_have_signatures [ "main : Int" ]
               (with_shape
                  "import Shape\nmain = match Shape.big with | size -> 1 end"));
          test_case "a match with an underscore" `Quick
            (files_have_signatures [ "main : Int" ]
               (with_shape
                  "import Shape\nmain = match Shape.big with | _ -> 1 end"));
          test_case "a match with a number" `Quick
            (files_reject
               "main.nite:2:31: this is a numeric pattern, but the value \
                matched here is a Shape.Size"
               (with_shape
                  "import Shape\nmain = match Shape.big with | 1 -> 1 end"));
          test_case "no default equality through a hidden constructor" `Quick
            (files_hint
               "`Shape.Size` is opaque and `Shape` doesn't implement `Eq` for \
                it; compare what its public functions return instead"
               (with_shape "import Shape\nmain = Shape.big == Shape.big"));
          test_case "listing only the type on import doesn't hide its equality"
            `Quick
            (files_have_signatures [ "main : Bool" ]
               (with_shape
                  "import Shape exposing (Shape)\n\
                   main = Shape.unit == Shape.unit"));
          test_case "no private route to structural equality" `Quick
            (files_hint
               "`Tag` is opaque; define equality with `implement Eq for Tag<a> \
                = equal?`, or compare the parts you need"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag)\n" ^ tagged
                   ^ "main = [Tag(value = 1)] == [Tag(value = 1)]" );
               ]);
          test_case "a blocked prerequisite follows aliases across imports"
            `Quick
            (files_hint
               "`Eq` for `List<a>` needs `a : Eq`; `Eq` for `T.Tag<a>` needs \
                `a : T.Label`; there is no implementation of `T.Label` for \
                `Bool`"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Label(..), Tag, Line(..))\n"
                   ^ label_constraint ^ tagged
                   ^ "implement Eq for Tag<a> where a : Label = same?\n\
                      fun same?(_, _) = True\n\
                      type Line = Empty | Next(List<Tag<Bool>>)" );
                 ("main.nite", "import Tags as T\nmain = T.Empty == T.Empty");
               ]);
          test_case "a blocked field keeps its cause across imports" `Quick
            (files_hint
               "`T.Tag` is opaque and `Tags` doesn't implement `Eq` for it; \
                compare what its public functions return instead"
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag, Line(..))\n" ^ tagged
                   ^ "type Line = Empty | Next(List<Tag<Int>>)" );
                 ( "main.nite",
                   "import Tags as T\n\
                    type Lines = Lines(T.Line)\n\
                    main = Lines(T.Empty) == Lines(T.Empty)" );
               ]);
          test_case
            "the public rule needn't expose its provider or representation"
            `Quick
            (files_have_reference
               (Some
                  [
                    "type Tag<a>\nimplement Eq for Tag<a> where a : Comparable";
                  ])
               [
                 ( "Tags.nite",
                   "module Tags exposing (Tag)\n" ^ tagged
                   ^ "implement Eq for Tag<a> where a : Comparable = same?\n\
                      fun same?(x,y) = x.value == y.value" );
               ]);
          test_case "an annotation" `Quick
            (files_have_signatures
               [ "fun keep(size : Size) : Size"; "main : Size" ]
               (with_shape
                  "import Shape exposing (Size)\n\
                   fun keep(size : Size) = size\n\
                   main = keep(Shape.big)"));
          test_case "its constructors are not listed in a hint" `Quick
            (files_hint
               "`Size` is a type, not a constructor; the constructors of \
                `Size` are private to `Shape`"
               (with_shape "import Shape exposing (Size)\nmain = Size"));
          test_case "one that holds a function" `Quick
            (files_reject
               "main.nite:2:8: `==` can't compare values of type `A.H`"
               [
                 ( "A.nite",
                   "module A exposing (H, h)\n\
                    type H = H((Int) -> Int)\n\
                    h = H(fn (x) -> x)" );
                 ("main.nite", "import A\nmain = A.h == A.h");
               ]);
          test_case
            "an opaque comparison hint doesn't disclose function storage" `Quick
            (files_hint
               "`A.H` is opaque and `A` doesn't implement `Eq` for it; compare \
                what its public functions return instead"
               [
                 ( "A.nite",
                   "module A exposing (H, h)\n\
                    type H = H((Int) -> Int)\n\
                    h = H(fn (x) -> x)" );
                 ("main.nite", "import A\nmain = A.h == A.h");
               ]);
        ] );
      ( "types across modules",
        [
          test_case "a type is written with its module" `Quick
            (files_reject
               "main.nite:2:19: argument 1 of `Shape.area` must be a \
                Shape.Shape, but this is a number"
               (with_shape "import Shape\nmain = Shape.area(1)"));
          test_case "a type that the import lists is written alone" `Quick
            (files_reject
               "main.nite:2:19: argument 1 of `Shape.area` must be a Shape, \
                but this is a number"
               (with_shape "import Shape exposing (Shape)\nmain = Shape.area(1)"));
          test_case "a constructor in a coverage message has its module" `Quick
            (files_reject
               "main.nite:2:8: this `match` does not cover every case: nothing \
                matches `Shape.Rectangle(_, _)`"
               (with_shape
                  "import Shape\n\
                   main = match Shape.unit with | Shape.Circle(_) -> 1 end"));
          test_case "a listed constructor in a coverage message stands alone"
            `Quick
            (files_reject
               "main.nite:2:8: this `match` does not cover every case: nothing \
                matches `Rectangle(_, _)`"
               (with_shape
                  "import Shape exposing (Shape(..))\n\
                   main = match Shape.unit with | Circle(_) -> 1 end"));
          test_case "a branch that repeats a constructor written another way"
            `Quick
            (files_reject "main.nite:4:5: this branch can never be chosen"
               (with_shape
                  "import Shape exposing (Shape(..))\n\
                   main = match Shape.unit with\n\
                  \  | Shape.Circle(_) -> 1\n\
                  \  | Circle(_) -> 2\n\
                  \  | _ -> 3\n\
                  \  end"));
          test_case "a type of a module the file does not import" `Quick
            (files_have_signatures
               [ "fun same(x : A.T) : Bool"; "main : A.T" ]
               [
                 boxed;
                 ("B.nite", "module B exposing (get)\nimport A\nget = A.make(3)");
                 ( "main.nite",
                   "import B\nfun same(x) = x == B.get\nmain = B.get" );
               ]);
          test_case "such a type in a message" `Quick
            (files_reject
               "main.nite:2:8: `+` needs a number, but this is an A.T"
               [
                 boxed;
                 ("B.nite", "module B exposing (get)\nimport A\nget = A.make(3)");
                 ("main.nite", "import B\nmain = B.get + 1");
               ]);
          test_case "two types of one name are not the same type" `Quick
            (files_reject
               "main.nite:4:17: argument 1 of `A.make_a` must be an A.T, but \
                this is a T"
               [
                 ( "A.nite",
                   "module A exposing (T, make_a)\n\
                    type T = T\n\
                    fun make_a(t : T) = t" );
                 ("main.nite", "import A\ntype T = T\nx = 1\nmain = A.make_a(T)");
               ]);
          test_case "a type that holds a function, with its constructors" `Quick
            (files_hint
               "the `A.H` constructor can hold functions; compare their \
                results instead"
               [
                 ( "A.nite",
                   "module A exposing (H(..), h)\n\
                    type H = H((Int) -> Int)\n\
                    h = H(fn (x) -> x)" );
                 ("main.nite", "import A\nmain = A.h == A.h");
               ]);
          test_case "a type that holds one of another module" `Quick
            (files_hint
               "the `W` constructor can contain a value of type `A.H`, which \
                can hold a function"
               [
                 ( "A.nite",
                   "module A exposing (H(..), h)\n\
                    type H = H((Int) -> Int)\n\
                    h = H(fn (x) -> x)" );
                 ( "main.nite",
                   "import A\ntype W = W(A.H)\nmain = W(A.h) == W(A.h)" );
               ]);
          test_case "an error in a module names its file" `Quick
            (files_reject "A.nite:2:9: `+` needs a number, but this is a String"
               [
                 ("A.nite", "module A exposing (f)\nf = 1 + \"a\"");
                 ("main.nite", "import A\nmain = A.f + True");
               ]);
        ] );
      ( "modules in directories",
        [
          test_case "a name of one has the whole name in front" `Quick
            (files_have_signatures
               [ "fun same(x : Geometry.Shape.Shape) : Bool"; "main : Float" ]
               (with_geometry
                  "import Geometry.Shape\n\
                   fun same(x) = x == Geometry.Shape.unit\n\
                   main = Geometry.Shape.area(Geometry.Shape.Circle(1.0))"));
          test_case "an import lists names as any other does" `Quick
            (files_have_signatures
               [ "fun grow(shape : Shape) : Shape"; "main : Float" ]
               (with_geometry
                  "import Geometry.Shape exposing (Shape(..), area)\n\
                   fun grow(shape : Shape) = shape\n\
                   main = area(grow(Circle(1.0)))"));
          test_case "a type is written with the whole name" `Quick
            (files_reject
               "main.nite:2:28: argument 1 of `Geometry.Shape.area` must be a \
                Geometry.Shape.Shape, but this is a number"
               (with_geometry
                  "import Geometry.Shape\nmain = Geometry.Shape.area(1)"));
          test_case "a pattern has the whole name in front" `Quick
            (files_reject
               "main.nite:2:8: this `match` does not cover every case: nothing \
                matches `Geometry.Shape.Rectangle(_, _)`"
               (with_geometry
                  "import Geometry.Shape\n\
                   main = match Geometry.Shape.unit with\n\
                  \  | Geometry.Shape.Circle(_) -> 1\n\
                  \  end"));
          test_case "two modules can end in one name" `Quick
            (files_reject
               "main.nite:3:28: argument 1 of `Geometry.Shape.area` must be a \
                Geometry.Shape.Shape, but this is a Drawing.Shape.Shape"
               (with_geometry
                  "import Geometry.Shape\n\
                   import Drawing.Shape\n\
                   main = Geometry.Shape.area(Drawing.Shape.unit)"));
          test_case "a module that is not imported" `Quick
            (files_reject
               "main.nite:1:8: the module `Geometry.Shape` is not imported"
               [ ("main.nite", "main = Geometry.Shape.area(1)") ]);
          test_case "a module that is not imported gets a hint" `Quick
            (files_hint
               "a name of another module needs an import: write `import \
                Geometry.Shape` above the first declaration of this file"
               [ ("main.nite", "main = Geometry.Shape.area(1)") ]);
          test_case "the last name alone is not the module" `Quick
            (files_reject "main.nite:2:8: the module `Shape` is not imported"
               (with_geometry
                  "import Geometry.Shape\n\
                   main = Shape.area(Geometry.Shape.unit)"));
          test_case "the last name alone gets a hint" `Quick
            (files_hint
               "this file imports `Geometry.Shape` under its whole name: write \
                `Geometry.Shape.area`, or call the module `Shape` with `import \
                Geometry.Shape as Shape`"
               (with_geometry
                  "import Geometry.Shape\n\
                   main = Shape.area(Geometry.Shape.unit)"));
          test_case "the last names of a longer one get a hint" `Quick
            (files_hint
               "this file imports `Geometry.Solid.Cube` under its whole name: \
                write `Geometry.Solid.Cube.side`, or call the module `Cube` \
                with `import Geometry.Solid.Cube as Cube`"
               [
                 ( "Geometry/Solid/Cube.nite",
                   "module Geometry.Solid.Cube exposing (side)\nside = 2" );
                 ( "main.nite",
                   "import Geometry.Solid.Cube\nmain = Solid.Cube.side" );
               ]);
          test_case "the last name of two modules gets a hint" `Quick
            (files_hint
               "`Shape` could be `Drawing.Shape` or `Geometry.Shape`, which \
                this file imports: write `Drawing.Shape.area` or \
                `Geometry.Shape.area`"
               (with_geometry
                  "import Geometry.Shape\n\
                   import Drawing.Shape\n\
                   main = Shape.area(1)"));
          test_case "the last name where it is a type" `Quick
            (files_reject "main.nite:2:8: `Shape` is a type, not a module"
               (with_geometry
                  "import Geometry.Shape exposing (Shape(..))\n\
                   main = Shape.area(Circle(1.0))"));
          test_case "the last name where it is a type gets a hint" `Quick
            (files_hint
               "this file imports `Geometry.Shape` under its whole name: write \
                `Geometry.Shape.area`, or call the module `Shape` with `import \
                Geometry.Shape as Shape`"
               (with_geometry
                  "import Geometry.Shape exposing (Shape(..))\n\
                   main = Shape.area(Circle(1.0))"));
          test_case "a constructor behind its type still says so" `Quick
            (files_hint
               "`Circle` is a constructor of `Shape`, and a constructor is \
                written on its own: `Circle`"
               (with_geometry
                  "import Geometry.Shape exposing (Shape(..))\n\
                   main = Shape.Circle(1.0)"));
          test_case "a module does not qualify its own names" `Quick
            (files_reject
               "Geometry/Shape.nite:3:9: a module does not qualify its own \
                names"
               [
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (side, twice)\n\
                    side = 2\n\
                    twice = Geometry.Shape.side * 2" );
                 ("main.nite", "import Geometry.Shape\nmain = 1");
               ]);
          test_case "nor by its last name" `Quick
            (files_reject
               "Geometry/Shape.nite:3:9: a module does not qualify its own \
                names"
               [
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (side, twice)\n\
                    side = 2\n\
                    twice = Shape.side * 2" );
                 ("main.nite", "import Geometry.Shape\nmain = 1");
               ]);
          test_case "its own names stand without it" `Quick
            (files_hint
               "write `side`: this file is the module `Geometry.Shape`, and \
                its own names stand without it"
               [
                 ( "Geometry/Shape.nite",
                   "module Geometry.Shape exposing (side, twice)\n\
                    side = 2\n\
                    twice = Shape.side * 2" );
                 ("main.nite", "import Geometry.Shape\nmain = 1");
               ]);
          test_case "a private name is private to the whole name" `Quick
            (files_reject
               "main.nite:2:23: `Geometry.Shape` does not expose `secret`"
               (with_geometry
                  "import Geometry.Shape\nmain = Geometry.Shape.secret"));
          test_case "an entry in a directory can be run" `Quick
            (files_have_signatures ~runs:true [ "main : Float" ]
               [
                 geometry;
                 ( "Geometry/Demo.nite",
                   "module Geometry.Demo exposing (main)\n\
                    import Geometry.Shape as Shape\n\
                    main = Shape.area(Shape.unit)" );
               ]);
        ] );
      ( "another name for a module",
        [
          test_case "it goes in front of the module's names" `Quick
            (files_have_signatures
               [ "fun same(x : Shape.Shape) : Bool"; "main : Shape.Size" ]
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   fun same(x) = x == Shape.unit\n\
                   main = Shape.big"));
          test_case "a module that has no dots can have one too" `Quick
            (files_have_signatures [ "main : S.Shape" ]
               (with_shape "import Shape as S\nmain = S.Circle(1.0)"));
          test_case "the import lists names as any other does" `Quick
            (files_have_signatures
               [ "fun grow(shape : Shape) : Shape"; "main : Float" ]
               (with_geometry
                  "import Geometry.Shape as Shape exposing (Shape(..), area)\n\
                   fun grow(shape : Shape) = shape\n\
                   main = area(grow(Circle(1.0))) + Shape.area(Shape.unit)"));
          test_case "types, constructors and patterns take it" `Quick
            (files_have_signatures
               [ "fun round(shape : G.Shape) : Bool"; "main : Bool" ]
               (with_geometry
                  "import Geometry.Shape as G\n\
                   fun round(shape : G.Shape) =\n\
                  \  match shape with\n\
                  \  | G.Circle(_) -> True\n\
                  \  | G.Rectangle(_, _) -> False\n\
                  \  end\n\
                   main = round(G.Circle(1.0))"));
          test_case "it is the module's only name" `Quick
            (files_reject
               "main.nite:2:8: `Geometry.Shape` is called `Shape` in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   main = Geometry.Shape.area(Shape.unit)"));
          test_case "it is the module's only name, with a hint" `Quick
            (files_hint
               "write `Shape.area`: the import gives the module that name, and \
                it is its only name in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   main = Geometry.Shape.area(Shape.unit)"));
          test_case "also for a module without dots" `Quick
            (files_reject "main.nite:2:8: `Shape` is called `S` in this file"
               (with_shape "import Shape as S\nmain = Shape.area(S.unit)"));
          test_case "also in a type" `Quick
            (files_reject
               "main.nite:2:11: `Geometry.Shape` is called `Shape` in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   fun f(s : Geometry.Shape.Shape) = 1\n\
                   main = 1"));
          test_case "also in a type, with a hint" `Quick
            (files_hint
               "write `Shape.Shape`: the import gives the module that name, \
                and it is its only name in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   fun f(s : Geometry.Shape.Shape) = 1\n\
                   main = 1"));
          test_case "also for a constructor" `Quick
            (files_reject
               "main.nite:2:8: `Geometry.Shape` is called `Shape` in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   main = Geometry.Shape.Circle(1.0)"));
          test_case "also in a pattern" `Quick
            (files_reject
               "main.nite:3:5: `Geometry.Shape` is called `Shape` in this file"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   main = match Shape.unit with\n\
                  \  | Geometry.Shape.Circle(_) -> 1\n\
                  \  | _ -> 2\n\
                  \  end"));
          test_case "the last name is not it" `Quick
            (files_hint
               "`Geometry.Shape` is called `S` in this file: write `S.area`"
               (with_geometry
                  "import Geometry.Shape as S\nmain = Shape.area(S.unit)"));
          test_case "a type is written with it" `Quick
            (files_reject
               "main.nite:2:19: argument 1 of `Shape.area` must be a \
                Shape.Shape, but this is a number"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = Shape.area(1)"));
          test_case "a type that the import lists is written alone" `Quick
            (files_reject
               "main.nite:2:19: argument 1 of `Shape.area` must be a Shape, \
                but this is a number"
               (with_geometry
                  "import Geometry.Shape as Shape exposing (Shape)\n\
                   main = Shape.area(1)"));
          test_case "a constructor in a coverage message has it" `Quick
            (files_reject
               "main.nite:2:8: this `match` does not cover every case: nothing \
                matches `Form.Rectangle(_, _)`"
               (with_geometry
                  "import Geometry.Shape as Form\n\
                   main = match Form.unit with | Form.Circle(_) -> 1 end"));
          test_case "two modules that end in one name, apart" `Quick
            (files_reject
               "main.nite:3:19: argument 1 of `Shape.area` must be a \
                Shape.Shape, but this is a Sketch.Shape"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   import Drawing.Shape as Sketch\n\
                   main = Shape.area(Sketch.unit)"));
          test_case "a type of the file with the same name is another type"
            `Quick
            (files_reject
               "main.nite:4:16: argument 2 of `f` must be a Shape.Shape, but \
                this is a Shape"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   type Shape = Mine\n\
                   fun f(a : Shape, b : Shape.Shape) = 1\n\
                   main = f(Mine, Mine)"));
          test_case "a type of a module the file does not import" `Quick
            (files_reject
               "main.nite:2:8: `+` needs a number, but this is a \
                Geometry.Shape.Shape"
               [
                 geometry;
                 ( "Pen.nite",
                   "module Pen exposing (favourite)\n\
                    import Geometry.Shape as Shape\n\
                    favourite = Shape.unit" );
                 ("main.nite", "import Pen\nmain = Pen.favourite + 1");
               ]);
          test_case "the same type where the file imports the module" `Quick
            (files_reject
               "main.nite:3:8: `+` needs a number, but this is a Form.Shape"
               [
                 geometry;
                 ( "Pen.nite",
                   "module Pen exposing (favourite)\n\
                    import Geometry.Shape as Shape\n\
                    favourite = Shape.unit" );
                 ( "main.nite",
                   "import Pen\n\
                    import Geometry.Shape as Form\n\
                    main = Pen.favourite + 1" );
               ]);
          test_case "a message about the module has its own name" `Quick
            (files_reject
               "main.nite:2:14: `Geometry.Shape` does not expose `secret`"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = Shape.secret"));
          test_case "and so has the hint" `Quick
            (files_hint
               "`secret` is private to `Geometry.Shape`; to use it in another \
                file, add it to the list in `module Geometry.Shape exposing \
                (…)`"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = Shape.secret"));
          test_case "a name that the module does not have" `Quick
            (files_reject
               "main.nite:2:14: the module `Geometry.Shape` has no value named \
                `missing`"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = Shape.missing"));
          test_case "a private name in the list of the import" `Quick
            (files_reject
               "main.nite:1:42: `Geometry.Shape` does not expose `secret`"
               (with_geometry
                  "import Geometry.Shape as Shape exposing (secret)\nmain = 1"));
          test_case "a value that needs it in front" `Quick
            (files_hint
               "`Geometry.Shape` exposes `area`: write `Shape.area`, or list \
                it in the import, as in `import Geometry.Shape as Shape \
                exposing (area)`"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = area(Shape.unit)"));
          test_case "a constructor that needs it in front" `Quick
            (files_hint
               "`Geometry.Shape` exposes the constructor `Circle`: write \
                `Shape.Circle`, or import its type with its constructors, as \
                in `import Geometry.Shape as Shape exposing (Shape(..))`"
               (with_geometry
                  "import Geometry.Shape as Shape\nmain = Circle(1.0)"));
          test_case "a type that needs it in front" `Quick
            (files_hint
               "`Geometry.Shape` exposes the type `Size`: write `Shape.Size`, \
                or list it in the import, as in `import Geometry.Shape as \
                Shape exposing (Size)`"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   fun f(s : Size) = 1\n\
                   main = 1"));
          test_case "a value that two modules expose" `Quick
            (files_hint
               "`Geometry.Shape` and `Drawing.Shape` each expose a `unit`: \
                write `Shape.unit` or `Sketch.unit`"
               (with_geometry
                  "import Geometry.Shape as Shape\n\
                   import Drawing.Shape as Sketch\n\
                   main = unit"));
          test_case "a name that two imports list" `Quick
            (files_reject "main.nite:2:37: `area` is already imported"
               (with_geometry
                  "import Geometry.Shape as S exposing (area)\n\
                   import Drawing.Shape as D exposing (area)\n\
                   main = 1"));
          test_case "a name that two imports list gets a hint" `Quick
            (files_hint
               "leave it out of this list and write `D.area` for this one"
               (with_geometry
                  "import Geometry.Shape as S exposing (area)\n\
                   import Drawing.Shape as D exposing (area)\n\
                   main = 1"));
          test_case "a type that two imports list gets a hint" `Quick
            (files_hint
               "leave it out of this list and write `D.Shape` for this one"
               (with_geometry
                  "import Geometry.Shape as S exposing (Shape)\n\
                   import Drawing.Shape as D exposing (Shape)\n\
                   main = 1"));
        ] );
      ( "names that every file has",
        [
          test_case "no synthetic location for a default import" `Quick
            (has_no_related "type Other = None\nmain = 1");
          test_case "Option" `Quick (accepts "Option<Int>" "main = Some(1)");
          test_case "Result" `Quick
            (accepts "Result<Int, String>" "main : Result<Int, String> = Ok(1)");
          test_case "Result has the value first and the error second" `Quick
            (has_signature "divide"
               "fun divide(a : Int, b : Int) : Result<Int, String>"
               "fun divide(a, b) =\n\
               \  if b == 0 then Err(\"division by zero\") else Ok(a div b)\n\
                main = 1");
          test_case "a Result that only one constructor settles" `Quick
            (rejects "1:1: `main` needs a type for `a` in `Result<Int, a>`"
               "main = Ok(1)");
          test_case "a match covers both constructors of a Result" `Quick
            (rejects
               "2:3: this `match` does not cover every case: nothing matches \
                `Err(_)`"
               "fun value(result) =\n\
               \  match result with\n\
               \  | Ok(n) -> n + 1\n\
               \  end\n\
                main = value(Ok(1))");
          test_case "a type is printed the way the file writes it" `Quick
            (rejects
               "1:11: `x` is annotated as an Int, but its definition is an \
                Option<Int>"
               "x : Int = Some(1)\nmain = 1");
          test_case "in a module of a program too" `Quick
            (files_have_signatures [ "main : Option<Int>" ]
               [
                 ( "A.nite",
                   "module A exposing (first)\n\
                    fun first(list) =\n\
                   \  match list with | [] -> None | x :: _ -> Some(x) end" );
                 ("main.nite", "import A\nmain = A.first([1, 2])");
               ]);
          test_case "a type named Option" `Quick
            (rejects "1:6: the type `Option` is already defined"
               "type Option<a> = Some(a) | None\nmain = 1");
          test_case "a type named Option gets a hint" `Quick
            (hints
               "`Option` is a type of the standard library, and every file has \
                it without an import; give this one another name"
               "type Option<a> = Some(a) | None\nmain = 1");
          test_case "a type named Result" `Quick
            (rejects "1:6: the type `Result` is already defined"
               "type Result = Won | Lost\nmain = 1");
          test_case "a constructor named as one of Option" `Quick
            (rejects "1:26: the constructor `None` is already defined"
               "type Answer = Yes | No | None\nmain = 1");
          test_case "a constructor named as one of Result" `Quick
            (rejects "1:19: the constructor `Ok` is already defined"
               "type Validation = Ok | Invalid(String)\nmain = 1");
          test_case "a constructor named as one of Result gets a hint" `Quick
            (hints
               "`Ok` is a constructor of `Result`, a type of the standard \
                library that every file has without an import; give this one \
                another name"
               "type Validation = Ok | Invalid(String)\nmain = 1");
          test_case "a constructor of that name in a module of a program" `Quick
            (files_reject
               "A.nite:2:10: the constructor `None` is already defined"
               [
                 ("A.nite", "module A exposing (T(..))\ntype T = None | A1");
                 ("main.nite", "import A\nmain = 1");
               ]);
          test_case "a value can have the name of a module" `Quick
            (accepts "Int" "fun option(n) = n\nmain = option(1)");
          test_case "no value comes without its module" `Quick
            (rejects "1:8: there is no function named `to_float` in scope"
               "main = to_float(1)");
          test_case "an import adds a name to the ones a file has" `Quick
            (accepts "Float"
               "import Float exposing (round)\n\
                main = round(2.5, ~mode = Rounding.Floor) + \
                Float.approximate(2)");
          test_case "an import of one module leaves the others as they are"
            `Quick
            (accepts "Option<Float>"
               "import Int exposing (to_float)\n\
                main = Some(1) |> Option.and_then(to_float)");
          test_case "a type that an import lists and every file has" `Quick
            (files_reject ~library:lookalikes
               "main.nite:1:23: the type `Option` is already imported"
               [ ("main.nite", "import Bool exposing (Option)\nmain = 1") ]);
          test_case "a type that an import lists and every file has gets a hint"
            `Quick
            (files_hint ~library:lookalikes
               "every file has the `Option` of the standard library without an \
                import; leave it out of this list, and write `Bool.Option` for \
                this one"
               [ ("main.nite", "import Bool exposing (Option)\nmain = 1") ]);
          test_case "that type by the name of its module" `Quick
            (files_have_signatures ~library:lookalikes
               [ "x : Bool.Option"; "main : Option<Bool.Option>" ]
               [
                 ( "main.nite",
                   "import Bool\nx : Bool.Option = Bool.chosen\nmain = Some(x)"
                 );
               ]);
          test_case "a constructor that an import brings and every file has"
            `Quick
            (files_reject ~library:lookalikes
               "main.nite:1:23: the constructor `None` is already imported"
               [ ("main.nite", "import Bool exposing (Choice(..))\nmain = 1") ]);
          test_case
            "a constructor that an import brings and every file has gets a hint"
            `Quick
            (files_hint ~library:lookalikes
               "`None` is also a constructor of `Option`, a type of the \
                standard library that every file has without an import; write \
                `Choice` without the `(..)` here, and `Bool.None` for this one"
               [ ("main.nite", "import Bool exposing (Choice(..))\nmain = 1") ]);
          test_case "that constructor by the name of its module" `Quick
            (files_have_signatures ~library:lookalikes [ "main : List<Bool>" ]
               [
                 ( "main.nite",
                   "import Bool exposing (Choice)\n\
                    main = [Bool.None == Bool.Other, None == Some(1)]" );
               ]);
          test_case "a file of the library has only what it imports" `Quick
            (files_reject
               ~library:(with_bool "module Bool exposing (x)\nx = Some(1)")
               "midnite/Bool.nite:2:5: there is no constructor named `Some`"
               [ ("main.nite", "import Bool\nmain = Bool.x") ]);
          test_case "a file of the library names a module it does not import"
            `Quick
            (files_reject
               ~library:
                 (with_bool "module Bool exposing (x)\nx = Float.round(1.5)")
               "midnite/Bool.nite:2:5: the module `Float` is not imported"
               [ ("main.nite", "import Bool\nmain = Bool.x") ]);
          test_case "a module of the library that a file does not import" `Quick
            (files_reject
               ~library:(with_bool "module Bool exposing (one)\none = 1")
               "main.nite:1:8: the module `Bool` is not imported"
               [ ("main.nite", "main = Bool.one") ]);
          test_case "a module of the library that is not imported gets a hint"
            `Quick
            (files_hint
               ~library:(with_bool "module Bool exposing (one)\none = 1")
               "a name of another module needs an import: write `import Bool` \
                above the first declaration of this file"
               [ ("main.nite", "main = Bool.one") ]);
          test_case "a file of the library imports what it uses" `Quick
            (files_have_signatures
               ~library:
                 (with_bool
                    "module Bool exposing (x)\n\
                     import Option exposing (Option(..))\n\
                     x = Some(1)")
               [ "main : Option<Int>" ]
               [ ("main.nite", "import Bool\nmain = Bool.x") ]);
        ] );
      ( "foreign functions",
        [
          test_case "its type is its signature" `Quick
            (files_have_signatures ~library:foreign [ "main : Int" ]
               [ ("main.nite", "import Bool\nmain = Bool.twice(2)") ]);
          test_case "an argument of the wrong type" `Quick
            (files_reject ~library:foreign
               "main.nite:2:19: argument 1 of `Bool.twice` must be an Int, but \
                this is a Rational or Float"
               [ ("main.nite", "import Bool\nmain = Bool.twice(2.5)") ]);
          test_case "listed in an import" `Quick
            (files_have_signatures ~library:foreign [ "main : Int" ]
               [
                 ("main.nite", "import Bool exposing (twice)\nmain = twice(2)");
               ]);
          test_case "passed as a value" `Quick
            (files_have_signatures ~library:foreign
               [ "main : List<(Int) -> Int>" ]
               [
                 ( "main.nite",
                   "import Bool\nmain = [Bool.twice, Bool.four_times]" );
               ]
               ~runs:false);
          test_case "a function of its file calls it" `Quick
            (files_have_signatures ~library:foreign [ "main : Int" ]
               [ ("main.nite", "import Bool\nmain = Bool.four_times(2)") ]);
          test_case "generic in what its signature leaves open" `Quick
            (files_have_signatures ~library:foreign [ "main : List<Bool>" ]
               [
                 ( "main.nite",
                   "import Bool\n\
                    main = [Bool.same(1, 2), Bool.same(\"a\", \"b\")]" );
               ]);
          test_case "its constraint is asked of the arguments" `Quick
            (files_reject ~library:foreign
               "main.nite:2:18: argument 1 of `Bool.same` must be a value that \
                `==` can compare, but this is a function of type `(a) -> a`"
               [
                 ( "main.nite",
                   "import Bool\nmain = Bool.same(fn (x) -> x, fn (x) -> x + 1)"
                 );
               ]);
          test_case "an ordering constraint" `Quick
            (files_have_signatures ~library:foreign [ "main : Rational" ]
               [ ("main.nite", "import Bool\nmain = Bool.largest(1.5, 2.5)") ]);
          test_case "a foreign function that the module keeps to itself" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (four_times)\n\
                     foreign fun twice(n : Int) : Int\n\
                     fun four_times(n) = twice(twice(n))")
               "main.nite:2:13: the module `Bool` has no value named `twice`"
               [ ("main.nite", "import Bool\nmain = Bool.twice(2)") ]);
          test_case "a type that a module of the library keeps to itself" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (one)\ntype Hidden = Hidden\none = 1")
               "main.nite:2:16: the module `Bool` has no type named `Hidden`"
               [
                 ( "main.nite",
                   "import Bool\nfun f(x : Bool.Hidden) = 1\nmain = 1" );
               ]);
          test_case "a constructor that a module of the library keeps to itself"
            `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (one)\ntype Hidden = Secret\none = 1")
               "main.nite:2:13: the module `Bool` has no constructor named \
                `Secret`"
               [ ("main.nite", "import Bool\nmain = Bool.Secret") ]);
          test_case "a constructor of a private type where a type is expected"
            `Quick
            (files_hint "`A` exposes no types"
               [
                 ( "A.nite",
                   "module A exposing (one)\ntype Hidden = Secret\none = 1" );
                 ("main.nite", "import A\nfun f(x : A.Secret) = 1\nmain = 1");
               ]);
          test_case "a module of the library is told what it exposes" `Quick
            (files_hint
               ~library:
                 (with_bool
                    "module Bool exposing (one)\ntype Hidden = Hidden\none = 1")
               "`Bool` exposes no types"
               [
                 ( "main.nite",
                   "import Bool\nfun f(x : Bool.Hidden) = 1\nmain = 1" );
               ]);
          test_case "a name that is declared twice" `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (twice)\n\
                     foreign fun twice(n : Int) : Int\n\
                     fun twice(n) = n + n")
               "midnite/Bool.nite:3:5: `twice` is already defined"
               [ ("main.nite", "import Bool\nmain = Bool.twice(2)") ]);
          test_case "a type that its signature names and nothing declares"
            `Quick
            (files_reject
               ~library:
                 (with_bool
                    "module Bool exposing (twice)\n\
                     foreign fun twice(n : Number) : Int")
               "midnite/Bool.nite:2:23: there is no type named `Number`"
               [ ("main.nite", "import Bool\nmain = Bool.twice(2)") ]);
          test_case "the ones of the standard library" `Quick
            (signatures
               [
                 "int_to_float : (Int) -> Option<Float>";
                 "int_to_string : (Int) -> String";
                 "int_to_rational : (Int) -> Rational";
                 "pow : (Float, Float) -> Float";
                 "float_to_string : (Float) -> String";
                 "main : Int";
               ]
               "int_to_float = Int.to_float\n\
                int_to_string = Int.to_string\n\
                int_to_rational = Int.to_rational\n\
                pow = Float.pow\n\
                float_to_string = Float.to_string\n\
                main = 1");
        ] );
      ( "structured concurrency",
        [
          test_case "Task needs an import" `Quick
            (rejects "1:8: the module `Task` is not imported"
               "main = Task.yield()");
          test_case "a race between pure jobs is not pure" `Quick
            (rejects
               "2:8: this needs `Task.Concurrent`, but computing the top-level \
                value `main` must be pure"
               "import Task\nmain = Task.race(fn () -> True, fn () -> False)");
          test_case "a scheduler has no operation to handle" `Quick
            (hints
               "use `T.simulate(fn () -> …)` for a pure simulation, or run the \
                jobs inside the action of a command-line program"
               "import Task as T exposing (Concurrent)\nmain = T.yield()");
          test_case "handling time does not supply a scheduler" `Quick
            (rejects
               "2:15: this needs `Task.Concurrent`, but computing the \
                top-level value `main` must be pure"
               "import Task\n\
                main = handle Task.timeout(fn () -> 0, ~milliseconds = 1) with \
                | Task.sleep(_) -> Unit end");
          test_case "a simulation cannot read a file, even over an empty list"
            `Quick
            (rejects "3:44: this needs `File.Read`"
               "import Task\n\
                import File\n\
                main = Task.simulate(fn () -> Task.map([], File.read, ~limit = \
                1))");
          test_case "a wait names its unit" `Quick
            (hints "write `~milliseconds = …`"
               "import Task\nfun wait() = Task.sleep(5)\nmain = 0");
          test_case "cleanup isn't a second peer job" `Quick
            (hints "write `~cleanup = …`"
               "import Task\n\
                fun run() = Task.ensure(Task.yield, Task.yield)\n\
                main = 0");
          test_case "cleanup contributes requirements too" `Quick
            (rejects "3:83: this call needs `File.Read`"
               "import Task\n\
                import File\n\
                main = Task.simulate(fn () -> Task.ensure(Task.yield, ~cleanup \
                = fn () -> let x = File.read(\"x\") in Unit))");
          test_case "jobs share an allowance unless one also escapes" `Quick
            (signatures
               [
                 "fun later(x : () uses e -> a, y : () uses e -> b) : () uses \
                  T.Concurrent, e -> Pair<a, b>";
                 "fun split(x : () uses e -> a, y : () uses h -> b) uses \
                  T.Concurrent, e, h : Pair<Pair<a, b>, () uses e -> a>";
                 "fun union() uses C.Read, F.Read, T.Concurrent : \
                  Pair<Result<String, F.Error>, Result<String, C.Error>>";
                 "fun limited(paths : List<String>) uses F.Read, T.Concurrent \
                  : List<Result<String, F.Error>>";
                 "fun delay() uses T.Wait : Unit";
                 "fun timed() uses C.Read, T.Concurrent, T.Wait : \
                  Option<Result<String, C.Error>>";
                 "fun release(job : () uses e -> a, cleanup : () uses e -> \
                  Unit) uses e : a";
                 "fun saved() : Pair<(String) uses F.Read -> Result<String, \
                  F.Error>, () uses C.Read -> Result<String, C.Error>>";
                 "fun restricted(job : () uses e -> a) uses T.Concurrent, e : \
                  Pair<a, a> where e fits (F.Read)";
                 "fun borrow() uses T.Concurrent : Pair<a, a> where a : Numeric";
                 "main : Int";
               ]
               {|import Task as T
import Console as C
import File as F
fun later(x, y) = fn () -> T.both(x, y)
fun split(x, y) = Pair(T.both(x, y), x)
fun union() = T.both(fn () -> F.read("x"), C.read_line)
fun limited(paths) = paths |> T.map(F.read, ~limit = 4)
fun delay() = T.sleep(~milliseconds = 4)
fun timed() = T.timeout(C.read_line, ~milliseconds = 20)
fun release(job, cleanup) = T.ensure(job, ~cleanup)
fun saved() = T.simulate(fn () -> T.both(fn () -> F.read, fn () -> C.read_line))
fun restricted(job : () uses e -> a) uses T.Concurrent, e : Pair<a, a> where e fits (F.Read) = T.both(job, job)
fun borrow() = restricted(fn () -> 0)
main = 0|});
          test_case "the action needs the scheduler by its defining name" `Quick
            (action_needs
               (Some
                  [
                    ("Task.Concurrent", "T.Concurrent"); ("Task.Wait", "T.Wait");
                  ])
               [
                 ( "test.nite",
                   {|import Cli
import Task as T
fun start() = let result = T.timeout(T.yield, ~milliseconds = 10) in Cli.Success
main = Cli.program(start)|}
                 );
               ]);
        ] );
      ( "command-line programs",
        [
          test_case "Cli needs an import" `Quick
            (rejects "1:8: the module `Cli` is not imported"
               "main = Cli.program(fn () -> Cli.Success)");
          test_case "Console needs an import" `Quick
            (rejects "1:8: the module `Console` is not imported"
               "main = Console.write_line(\"hi\")");
          test_case "File needs an import" `Quick
            (rejects "1:8: the module `File` is not imported"
               "main = File.read(\"config\")");
          test_case "arguments are not an initialization constant" `Quick
            (rejects
               "2:8: this needs `Cli.Arguments`, but computing the top-level \
                value `main` must be pure"
               "import Cli\nmain = Cli.arguments()");
          test_case "clock reads need a handler" `Quick
            (rejects
               "2:8: this needs `Clock.Read`, but computing the top-level \
                value `main` must be pure"
               "import Clock\nmain = Clock.now()");
          test_case "environment reads need a handler" `Quick
            (rejects
               "2:8: this needs `Env.Read`, but computing the top-level value \
                `main` must be pure"
               "import Env\nmain = Env.get(\"PATH\")");
          test_case "a read cannot happen in an initializer" `Quick
            (rejects
               "2:8: this needs `File.Read`, but computing the top-level value \
                `main` must be pure"
               "import File\nmain = File.list(\".\")");
          test_case "File.Read does not supply File.Inspect" `Quick
            (rejects "3:3: this call needs `File.Inspect`"
               "import File\n\
                fun inspect() uses File.Read : Result<File.Kind, File.Error> =\n\
               \  File.kind(\"a\")\n\
                main = 1");
          test_case "a file write names the contents" `Quick
            (rejects
               "2:30: the argument `contents` of `File.write` is passed by name"
               "import File\nfun save() = File.write(\"a\", \"b\")\nmain = 1");
          test_case "a file creation names the contents" `Quick
            (rejects
               "2:31: the argument `contents` of `File.create` is passed by \
                name"
               "import File\nfun save() = File.create(\"a\", \"b\")\nmain = 1");
          test_case "a file publication names the contents" `Quick
            (rejects
               "2:32: the argument `contents` of `File.publish` is passed by \
                name"
               "import File\nfun save() = File.publish(\"a\", \"b\")\nmain = 1");
          test_case "a publish-only signature excludes ordinary creation" `Quick
            (rejects "3:3: this call needs `File.Create`"
               "import File\n\
                fun save() uses File.Publish : Result<Unit, File.CreateError> =\n\
               \  File.create(\"a\", ~contents = \"b\")\n\
                main = 1");
          test_case "a create-only signature excludes replacement" `Quick
            (rejects "3:3: this call needs `File.Write`"
               "import File\n\
                fun save() uses File.Create : Result<Unit, File.Error> =\n\
               \  File.write(\"a\", ~contents = \"b\")\n\
                main = 1");
          test_case "a read handler must also answer list" `Quick
            (rejects
               "2:8: this `handle` does not answer `File.list` of `File.Read`"
               "import File\n\
                main = handle File.read(\"a\") with | File.read(_) -> \
                Ok(\"a\") end");
          test_case "a file writer passed on through a read-only plan" `Quick
            (has_signature "plan"
               "fun plan(path : String) uses F.Read : () uses F.Write -> \
                Result<Unit, F.Error>"
               "import File as F\n\
                fun plan(path) =\n\
               \  let contents = F.read(path) |> Result.with_default(~fallback \
                = \"\") in\n\
               \  fn () -> F.write(path, ~contents)\n\
                main = 0");
          test_case "output cannot happen in an initializer" `Quick
            (rejects
               "2:8: this needs `Console.Write`, but computing the top-level \
                value `main` must be pure"
               "import Console\nmain = Console.write_line(\"hi\")");
          test_case "the host sees a group by the name the library gives it"
            `Quick
            (action_needs
               (Some [ ("Console.Write", "Out.Write") ])
               [
                 ( "test.nite",
                   {|import Cli
import Console as Out
fun start() = let sent = Out.write_line("hi") in Cli.Success
main = handle Cli.program(start) with | Out.write_line(_) -> Ok(Unit) end|}
                 );
               ]);
          test_case "the constructor is private" `Quick
            (rejects "2:12: the constructor `Program` is private to `Cli`"
               "import Cli\nmain = Cli.Program(fn () -> 1)");
          test_case "a program records the requirements of its action" `Quick
            (signatures
               [
                 "fun save(job : () uses e -> Cli.Exit) : Cli.Program<() uses \
                  e -> Cli.Exit>";
                 "fun call(app : Cli.Program<() uses e -> Cli.Exit>) uses e : \
                  Cli.Exit";
                 "main : Cli.Program<() -> Cli.Exit>";
               ]
               "import Cli\n\
                fun save(job) = Cli.program(job)\n\
                fun call(app) = Cli.run(app)\n\
                main = save(fn () -> Cli.Success)");
          test_case "a pure action" `Quick
            (action_needs (Some [])
               [
                 ( "test.nite",
                   "import Cli as C exposing (Program, Exit(..), program)\n\
                    main : Program<() -> Exit> = program(fn () -> Success)" );
               ]);
          test_case "the names of the group in the host and the entry" `Quick
            (action_needs
               (Some [ ("Device.Clock.Time", "C.Time") ])
               [ device_clock; timed_command ]);
          test_case "a group an import lists" `Quick
            (action_needs
               (Some [ ("Device.Clock.Time", "Time") ])
               [
                 device_clock;
                 timed_command;
                 ( "test.nite",
                   "import Device.Clock exposing (Time)\n\
                    import Timer\n\
                    main = Timer.app" );
               ]);
          test_case "neither module imported by the entry" `Quick
            (action_needs
               (Some [ ("Device.Clock.Time", "Device.Clock.Time") ])
               [
                 device_clock;
                 timed_command;
                 ("test.nite", "import Timer\nmain = Timer.app");
               ]);
          test_case "an imported main never requests invocation" `Quick
            (action_needs None
               [
                 device_clock;
                 timed_command;
                 ("test.nite", "import Timer\nmain = [Timer.app]");
               ]);
          test_case "the declared upper bound counts even if unused" `Quick
            (action_needs
               (Some [ ("A.Time", "Time") ])
               [
                 ( "A.nite",
                   "module A exposing (Time(..), main)\nimport Cli\n" ^ clock
                   ^ "main : Cli.Program<() uses Time -> Cli.Exit> = \
                      Cli.program(fn () -> Cli.Success)" );
               ]);
          test_case "the standard Exit is still data" `Quick
            (action_needs None
               [ ("test.nite", {|import Cli
main = Cli.Failure("no")|}) ]);
          test_case "a local Program is still data" `Quick
            (action_needs None
               [
                 ( "test.nite",
                   "import Cli\n\
                    type Program<a> = Program(a)\n\
                    main = Program(fn () -> Cli.Success)" );
               ]);
          test_case "the action takes no arguments" `Quick
            (rejects
               "2:20: this function takes 1 parameter, but a function of type \
                `() -> Cli.Exit` is expected here"
               "import Cli\nmain = Cli.program(fn (_) -> Cli.Success)");
          test_case "the action returns the standard Exit" `Quick
            (rejects
               "3:20: argument 1 of `Cli.program` must be a function of type \
                `() -> Cli.Exit`, but this is a function of type `() -> Exit`"
               "import Cli\n\
                type Exit = Success | Failure(String)\n\
                main = Cli.program(fn () -> Success)");
          test_case "an ordinary result is not an exit" `Quick
            (rejects
               "2:20: argument 1 of `Cli.program` must be a function of type \
                `() -> Cli.Exit`, but this is a function of type `() -> \
                Result<Unit, a>`"
               "import Cli\nmain = Cli.program(fn () -> Ok(Unit))");
          test_case "calling the action is not pure initialization" `Quick
            (rejects
               "4:28: this needs `Time`, but computing the top-level value \
                `main` must be pure"
               ("import Cli\n" ^ clock
              ^ "fun start() = Cli.Failure(Int.to_string(now()))\n\
                 main = Cli.run(Cli.program(start))"));
          test_case "the requirements cannot be hidden by an annotation" `Quick
            (rejects "4:50: this needs `Time`"
               ("import Cli\n" ^ clock
              ^ "fun start() = Cli.Failure(Int.to_string(now()))\n\
                 main : Cli.Program<() -> Cli.Exit> = Cli.program(start)"));
          test_case "even an uninhabited program type must describe an action"
            `Quick
            (files_reject ~runs:true
               "test.nite:3:1: the action in `main` must take no arguments and \
                return a `Cli.Exit`"
               [
                 ( "test.nite",
                   "import Cli\n\
                    fun loop() : Cli.Program<Int> = loop()\n\
                    main = loop()" );
               ]);
        ] );
      ( "main in a module",
        [
          test_case "a module needs none" `Quick
            (files_have_signatures [ "x : Int" ]
               [ ("A.nite", "module A exposing (x)\nx = 1") ]);
          test_case "a script needs one, also with imports" `Quick
            (files_reject "main.nite:2:6: this file has no `main`"
               [ boxed; ("main.nite", "import A\nx = 1") ]);
          test_case "it is never a function" `Quick
            (files_reject "A.nite:3:5: `main` must be a value, not a function"
               [ ("A.nite", "module A exposing (x)\nx = 1\nfun main() = 1") ]);
          test_case "a module that is run needs one" `Quick
            (files_reject ~runs:true "A.nite:2:6: this file has no `main`"
               [ ("A.nite", "module A exposing (x)\nx = 1") ]);
          test_case "a module that is run needs one, and gets a hint" `Quick
            (files_hint ~runs:true
               "add an entry point, for example `main : Int = 42`, and list \
                `main` in the header: `midnite run` uses the `main` that a \
                module exposes"
               [ ("A.nite", "module A exposing (x)\nx = 1") ]);
          test_case "a module that is run lists its main" `Quick
            (files_reject ~runs:true
               "A.nite:1:8: `A` does not expose its `main`"
               [ ("A.nite", "module A exposing (x)\nx = 1\nmain = x") ]);
          test_case "a module that is run lists its main, and gets a hint"
            `Quick
            (files_hint ~runs:true
               "`midnite run` uses the `main` that a module exposes: add \
                `main` to the list in `module A exposing (…)`"
               [ ("A.nite", "module A exposing (x)\nx = 1\nmain = x") ]);
          test_case "a module that lists its main can be run" `Quick
            (files_have_signatures ~runs:true
               [ "x : Int"; "main : Int" ]
               [ ("A.nite", "module A exposing (x, main)\nx = 1\nmain = x") ]);
          test_case "only the entry has to have one to run" `Quick
            (files_have_signatures ~runs:true [ "main : Int" ]
               [ boxed; ("main.nite", "import A\nmain = 1") ]);
          test_case "the main of another module with its module" `Quick
            (files_reject
               "main.nite:2:10: the `main` of a module cannot be used in \
                another module"
               [
                 ("A.nite", "module A exposing (main)\nmain = 1");
                 ("main.nite", "import A\nmain = A.main");
               ]);
          test_case "the main of another module gets a hint" `Quick
            (files_hint
               "`main` is what a program runs, and it belongs to its own file; \
                for a value that other files use too, declare it in `A` under \
                another name and expose that"
               [
                 ("A.nite", "module A exposing (main)\nmain = 1");
                 ("main.nite", "import A\nmain = A.main");
               ]);
          test_case "a private main is a private value" `Quick
            (files_reject
               "main.nite:2:10: the `main` of a module cannot be used in \
                another module"
               [
                 ("A.nite", "module A exposing (x)\nx = 1\nmain = 2");
                 ("main.nite", "import A\nmain = A.main");
               ]);
          test_case "a hint is left out where there is none" `Quick
            (files_have_no_hint
               [
                 ("A.nite", "module A exposing (f)\nf = 1");
                 ("main.nite", "import A\nmain = A.f + True");
               ]);
        ] );
      ( "doc comments",
        [
          test_case "of a module and of what it declares, in source order"
            `Quick
            (files_have_docs
               [
                 ( "Shape",
                   Some "Shapes and their sizes.",
                   [
                     ("unit", "The smallest shape.");
                     ("Shape", "A shape.");
                     ("area", "The area of a shape.");
                     ("double", "Private, and documented all the same.");
                   ] );
               ]
               [
                 ( "Shape.nite",
                   "## Shapes and their sizes.\n\
                    module Shape exposing (Shape(..), area, unit)\n\n\
                    ## The smallest shape.\n\
                    unit = Square(1)\n\n\
                    ## A shape.\n\
                    type Shape = Square(Int)\n\n\
                    ## The area\n\
                    ## of a shape.\n\
                    ##\n\
                    ## It is a whole number.\n\
                    fun area(shape) =\n\
                   \  match shape with\n\
                   \  | Square(side) -> double(side) div 2 * side\n\
                   \  end\n\n\
                    ## Private, and documented all the same.\n\
                    fun double(n) = n * 2\n\n\
                    fun undocumented(n) = n" );
               ]);
          test_case "of a file without a header" `Quick
            (files_have_docs
               [ ("(no header)", None, [ ("main", "What this prints.") ]) ]
               [ ("main.nite", "## What this prints.\nmain = 1") ]);
          test_case "of a module that the entry imports" `Quick
            (files_have_docs
               [
                 ("Geometry.Shape", Some "Shapes.", [ ("side", "One side.") ]);
                 ("(no header)", None, [ ("main", "Twice a side.") ]);
               ]
               [
                 ( "Geometry/Shape.nite",
                   "## Shapes.\n\
                    module Geometry.Shape exposing (side)\n\
                    ## One side.\n\
                    side = 2" );
                 ( "main.nite",
                   "import Geometry.Shape as Shape\n\
                    ## Twice a side.\n\
                    main = Shape.side * 2" );
               ]);
          test_case "of a module of the library, a foreign fun included" `Quick
            (files_have_docs
               ~library:
                 (with_bool
                    "## One thing.\n\
                     module Bool exposing (twice, four_times)\n\
                     ## Twice a number.\n\
                     foreign fun twice(n : Int) : Int\n\
                     ## Four times a number.\n\
                     fun four_times(n) = twice(twice(n))")
               [
                 ( "Bool",
                   Some "One thing.",
                   [
                     ("twice", "Twice a number.");
                     ("four_times", "Four times a number.");
                   ] );
               ]
               [ ("main.nite", "import Bool\nmain = Bool.four_times(1)") ]);
          test_case "a program without any" `Quick
            (files_have_docs []
               [
                 ("A.nite", "# Not a doc.\nmodule A exposing (one)\none = 1");
                 ("main.nite", "import A\n# Nor this.\nmain = A.one");
               ]);
          test_case "a doc comment changes no type" `Quick
            (files_have_signatures
               [ "fun inc(n : a) : a where a : Numeric"; "main : Int" ]
               [
                 ( "main.nite",
                   "## One more.\n\
                    ##\n\
                    ## ```\n\
                    ## inc(1) == \"two\"\n\
                    ## ```\n\
                    fun inc(n) = n + 1\n\
                    ## Two.\n\
                    main = inc(1)" );
               ]);
          test_case "a reference has what the header lists, in its order" `Quick
            (files_have_reference
               (Some
                  [
                    "fun area(shape : Shape) : Int";
                    "type Shape =\n\
                    \  | Square(side : Int)\n\
                    \  | Dot\n\
                     # derives Eq";
                    "main : Int";
                    "type Id";
                    "type Box<a>";
                    "unit : Shape";
                    "fun same?(one : a, other : a) : Bool where a : Eq";
                  ])
               [
                 ( "Shape.nite",
                   "module Shape exposing (area, Shape(..), main, Id, Box, \
                    unit, same?)\n\
                    type Id = Id(Int)\n\
                    type Box<a> = Box(a)\n\
                    unit = Square(side = 1)\n\
                    fun same?(one, other) = one == other\n\
                    type Shape = Square(side : Int) | Dot\n\
                    fun hidden(n) = n * 2\n\
                    main = hidden(area(unit))\n\
                    fun area(shape) =\n\
                   \  match shape with\n\
                   \  | Square(side) -> side * side\n\
                   \  | Dot -> 0\n\
                   \  end" );
               ]);
          test_case "a reference writes a type as the file writes it" `Quick
            (files_have_reference
               (Some
                  [
                    "fun first(shapes : List<Shape.Shape>) : \
                     Option<Shape.Shape>";
                  ])
               [
                 ( "Shape.nite",
                   "module Shape exposing (Shape(..))\ntype Shape = Dot" );
                 ( "Drawing.nite",
                   "module Drawing exposing (first)\n\
                    import Shape\n\
                    fun first(shapes) =\n\
                   \  match shapes with\n\
                   \  | [] -> None\n\
                   \  | Shape.Dot :: _ -> Some(Shape.Dot)\n\
                   \  end" );
               ]);
          test_case "a file without a header has no reference" `Quick
            (files_have_reference None [ ("main.nite", "main = 1") ]);
          test_case "a foreign function has its type, and a reference has it"
            `Quick test_foreign_functions_are_typed;
          test_case "a doc comment in the wrong place stops the program" `Quick
            (files_reject
               "A.nite:2:1: this doc comment is not directly above a \
                declaration"
               [
                 ("A.nite", "module A exposing (one)\n## One.\n\none = 1");
                 ("main.nite", "import A\nmain = A.one");
               ]);
        ] );
      ( "long programs",
        [
          test_case "many declarations" `Slow (checks_in_time many_declarations);
          test_case "many generic uses" `Slow (checks_in_time many_instances);
          test_case "literals beside one capture" `Slow
            (checks_in_time captured_literals);
          test_case "siblings comparing a capture" `Slow
            (checks_in_time capturing_siblings);
          test_case "many numeric parameters" `Slow
            (checks_in_time many_parameters);
          test_case "a large recursive group" `Slow
            (checks_in_time many_recursive);
          test_case "numeric leaves of nested pairs" `Slow
            (checks_in_time nested_pairs);
          test_case "constraints on repeated pairs" `Slow many_needs;
          test_case "only the last parameter varies" `Slow
            (checks_in_time wide_instances);
          test_case "types that hold a function through one another" `Slow
            (checks_in_time chain_of_types);
        ] );
    ]
