open Common
open Semantics
open Representation

let stack_megabytes = 256

(* A [Cli.Failure] is an answer, not a runtime error. Use a distinct status
   between the launcher and the command so that only the former becomes
   status 1 without a second message. *)
let application_failure = 2

(* What is said of a stack that is full. *)
let too_deep = "the recursion went too deep for the JavaScript stack"

(* The launcher is a module of its own, so it shares no name with the program
   and can call Node.js by its usual names.

   The program runs on a second thread because that is the only stack whose
   size Node.js lets a program choose: its [--stack-size] flag moves the mark
   that V8 stops at and not the stack under it, so a larger value crashes the
   process where the real stack ends. A thread also parses the program on its
   own stack, which an expression nested a few thousand levels deep needs.

   A failure reaches the launcher as an [error] event, whether the program
   threw it or Node.js could not load the program at all, and running out of
   memory ends a thread with one as well, where it would abort the main
   thread with a dump. *)
let launch_worker =
  Printf.sprintf
    {|import process from "node:process";
import { Worker } from "node:worker_threads";

function launch(workerData) {
  const program = new Worker(process.argv[2], {
    workerData,
    resourceLimits: { stackSizeMb: %d },
  });
  program.on("error", failure);
  program.on("exit", (status) => {
    if (status && !process.exitCode) {
      console.error("runtime error: the program stopped before returning an answer");
      process.exitCode = 1;
    }
  });
  return program;
}

function failure(error) {
  let message = error.message;
  if (error instanceof RangeError && /call stack/.test(message)) {
    message = "%s";
  } else if (error.code === "ERR_WORKER_OUT_OF_MEMORY") {
    message = "the program ran out of memory";
  }
  console.error("runtime error: " + message);
  process.exitCode = 1;
}
|}
    stack_megabytes too_deep

let command_launcher ~listens =
  launch_worker
  ^ Printf.sprintf
      {|
// node <this file> <program> <channel or -1> [args...]
const listens = %b;
let ready = false, request = "ready";
// A process-group signal can also be forwarded by the command. Latch a
// stop during startup and allow an interrupt to supersede a drain.
function stop(message) {
  if (request === "cancel" || request === message) return;
  request = message;
  if (ready) program.postMessage(message);
}
function interrupt() {
  process.exitCode = 130;
  stop("cancel");
}
if (listens) {
  process.on("SIGINT", interrupt);
  process.on("SIGTERM", () => stop("drain"));
}
const program = launch({ channel: Number(process.argv[3]), args: process.argv.slice(4) });
program.on("message", (message) => {
  if (message === null) {
    if (!listens) process.on("SIGINT", interrupt);
    ready = true;
    program.postMessage(request);
  } else if (message.listening) {
    console.error("Listening on http://" + message.listening);
  } else {
    console.error(message);
    process.exitCode = %d;
  }
});
|}
      listens application_failure

(* A type as [$show] reads it: a string for a type that is built in, a list of
   the name and the arguments for a declared type or for a list, and for a
   parameter of the type being declared, its place among [parameters]. *)
let rec described ?(example = false) ~parameters (ty : Checked.ty) : Js.expr =
  match ty with
  | Int -> Js.String "Int"
  | Dec -> Js.String "Dec"
  | Float -> Js.String "Float"
  | String -> Js.String "String"
  | Char -> Js.String "Char"
  | Bytes -> Js.String "Bytes"
  | Named ("Bool", []) -> Js.String "Bool"
  | Function _ -> Js.String "Function"
  | Named (identifier, arguments) ->
      Js.Array
        (Js.String identifier
        :: List.map (described ~example ~parameters) arguments)
  | Variable identifier -> (
      match List.find_index (String.equal identifier) parameters with
      | Some index -> Js.Number (string_of_int index)
      | None when example ->
          (* An example has type Bool, but the equality of its operands can
             leave a parameter open. Don't invent a concrete type for it. *)
          Js.String "Unknown"
      | None -> invalid_arg "Runner: a type variable that is not a parameter")

(* The declared types that a value of one of [types] can hold, as [$show]
   reads them, by the names that [printed] writes them with. *)
let shown_types ?(for_test = false) (printed : Checked.printed_type list)
    (types : Checked.ty list) : Js.expr =
  let hidden (ty : Checked.printed_type) =
    for_test && ty.test_display = By_name
  in
  let reached = Hashtbl.create 16 in
  let rec reach (ty : Checked.ty) =
    match ty with
    | Int | Dec | Float | String | Char | Bytes | Variable _ -> ()
    | Function (parameters, _, result) ->
        List.iter reach parameters;
        reach result
    | Named (identifier, arguments) ->
        List.iter reach arguments;
        if not (Hashtbl.mem reached identifier) then begin
          Hashtbl.replace reached identifier ();
          List.iter
            (fun (printed : Checked.printed_type) ->
              if printed.written = identifier && not (hidden printed) then
                List.iter
                  (fun (constructor : Checked.printed_constructor) ->
                    List.iter reach constructor.arguments)
                  printed.built_by)
            printed
        end
  in
  List.iter reach types;
  let constructor parameters (c : Checked.printed_constructor) =
    let parts = Js.Array (List.map (described ~parameters) c.arguments) in
    let names =
      match c.fields with
      | [] -> []
      | fields -> [ Js.Array (List.map (fun field -> Js.String field) fields) ]
    in
    (c.carried, Js.Array (Js.String c.written :: parts :: names))
  in
  let describe (ty : Checked.printed_type) =
    if not (Hashtbl.mem reached ty.written) then None
    else if hidden ty then Some (ty.written, Js.String ("<" ^ ty.written ^ ">"))
    else
      let flags =
        if for_test && ty.test_display = As_a_whole then
          [ ("$whole", Js.Bool true) ]
        else []
      in
      let constructors =
        List.map (constructor ty.type_parameters) ty.built_by
      in
      Some (ty.written, Js.Object (flags @ constructors))
  in
  Js.Object (List.filter_map describe printed)

(* What the runner calls the ES module of the entry. *)
let entry_namespace = "$entry"

let print_main ~entry (checked : Checked.program) =
  let main_type =
    match Checked.main_type checked.entry with
    | Some main_type -> main_type
    | None -> invalid_arg "Runner: the entry has no main to print"
  in
  let main = Js.Member (Js.Ident entry_namespace, "main") in
  let runtime = Runtime.create [] in
  let formatted printer = Js.Call (Runtime.use runtime printer, [ main ]) in
  (* A [main] that is a [String] is what the program has to say, so the text
     itself is printed. Anything else is printed the way it is written, a
     string inside it included, and a [Char] on its own as well. Printing a
     [Dec] or [Float], alone or nested, uses its [to_string] helper. *)
  let printed =
    match main_type with
    | Int -> Js.Call (Js.Ident "String", [ main ])
    | Named ("Bool", []) ->
        Js.Conditional (main, Js.String "True", Js.String "False")
    | Dec -> formatted Dec_to_string
    | Float -> formatted Float_to_string
    | String -> main
    | (Named _ | Char | Bytes) as ty ->
        Js.Call
          ( Runtime.use runtime Show,
            [
              main;
              described ~parameters:[] ty;
              shown_types checked.printed [ ty ];
            ] )
    | Function _ -> invalid_arg "Runner: main cannot be a function"
    | Variable _ -> invalid_arg "Runner: the type of main is not known"
  in
  Js.to_string
    ([
       Js.Comment
         "Prints the `main` of a program that the Midnite compiler made.";
       Js.Import [ (entry_namespace, "./" ^ entry) ];
     ]
    @ Runtime.declarations runtime
    @ [
        Js.Evaluate
          (Js.Call (Js.Member (Js.Ident "console", "log"), [ printed ]));
      ])

(* A host handler, like any other, answers a whole group. A test compares
   the order here with the order of the operations in the library. *)
type provider = {
  library : string list;
  answers : (string * Runtime.helper) list;
}

let providers =
  [
    ("Task.Concurrent", { library = []; answers = [] });
    ( "Http.Server.Listen",
      {
        library = [ "Http"; "Http.Server"; "Option"; "Pair"; "Result"; "Unit" ];
        answers = [];
      } );
    ( "Task.Wait",
      { library = [ "Unit" ]; answers = [ ("sleep", Runtime.Sleep) ] } );
    ( "Cli.Arguments",
      { library = []; answers = [ ("arguments", Runtime.Arguments) ] } );
    ("Clock.Read", { library = []; answers = [ ("now", Runtime.Now) ] });
    ( "Console.Read",
      {
        library = [ "Console"; "Result" ];
        answers = [ ("read_line", Runtime.Line_reader) ];
      } );
    ( "Console.Write",
      {
        library = [ "Console"; "Result"; "Unit" ];
        answers = [ ("write_line", Runtime.Write_line) ];
      } );
    ( "Env.Read",
      { library = [ "Env"; "Result" ]; answers = [ ("get", Runtime.Env_get) ] }
    );
    ( "File.Inspect",
      {
        library = [ "File"; "Result" ];
        answers = [ ("kind", Runtime.File_kind) ];
      } );
    ( "File.Read",
      {
        library = [ "File"; "Result" ];
        answers = [ ("list", Runtime.File_list); ("read", Runtime.File_read) ];
      } );
    ( "File.Write",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("write", Runtime.File_write) ];
      } );
    ( "File.Create",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("create", Runtime.File_create) ];
      } );
    ( "File.Publish",
      {
        library = [ "File"; "Result"; "Unit" ];
        answers = [ ("publish", Runtime.File_publish) ];
      } );
  ]

let provided =
  List.map
    (fun (name, provider) -> (name, List.map fst provider.answers))
    providers

(* Invoke through the library, not by looking inside its private [Program].
   The runner signals when it can take an interrupt. The launcher reports
   bound endpoints and the text of a [Cli.Failure]. *)
let run_main ~entry (action : Checked.action) =
  let supply (group, written) =
    match List.assoc_opt group providers with
    | Some provider -> (group, provider)
    | None ->
        Diagnostics.fail action.main_at
          ~hint:
            (Printf.sprintf
               "answer the operations of `%s` with a `handle` inside the action"
               written)
          (Printf.sprintf
             "the action in `main` needs `%s`, which `midnite run` does not \
              provide"
             written)
  in
  let selected = List.map supply action.requires in
  let roots =
    "Cli"
    :: (List.concat_map (fun (_, provider) -> provider.library) selected
       |> List.sort_uniq String.compare)
  in
  (* Listen exposes no operations. Its one host slot can only be called by
     the library's [prepare], which receives no application callback. *)
  let slots (name, provider) =
    if name = "Http.Server.Listen" then [ Runtime.Listen ]
    else List.map snd provider.answers
  in
  let runtime = Runtime.create [] in
  let frame =
    let group (name, provider) =
      let answer helper =
        let value = Runtime.use runtime helper in
        (* A fresh input buffer for this handler, not for each read. *)
        match helper with
        | Runtime.Line_reader -> Js.Call (value, [])
        | _ -> value
      in
      (name, Js.Array (List.map answer (slots (name, provider))))
    in
    match selected with
    | [] -> []
    | _ -> [ Js.Object [ ("groups", Js.Object (List.map group selected)) ] ]
  in
  let main = Js.Member (Js.Ident entry_namespace, "main") in
  let run = Js.Member (Js.Ident (namespace "Cli"), "run") in
  let call = Js.Call (run, main :: frame) in
  let listens = Runtime.includes runtime Listen in
  let answer =
    if selected = [] then call
    else
      Js.Await
        (Js.Call
           ( Runtime.use runtime Run,
             Js.Arrow ([], Js.Expression call)
             :: (if listens then [ Js.Ident "$manageListeners" ] else []) ))
  in
  let imports =
    let needs = Runtime.includes runtime in
    let input = needs Runtime.Line_reader in
    (if input || needs Runtime.Write_line then [ ("$fs", "node:fs") ] else [])
    @ (if input then [ ("$tty", "node:tty") ] else [])
    @ (if input || needs Runtime.Host_request then [ ("$net", "node:net") ]
       else [])
    @ List.map (fun name -> (namespace name, "./" ^ standard_file name)) roots
  in
  let exit = Js.Ident "$exit" in
  let port = Js.Member (Js.Ident "$worker", "parentPort") in
  let report = Js.Member (port, "postMessage") in
  ( roots,
    listens,
    Js.to_string
      ([
         Js.Comment "Runs the command-line program in `main`.";
         Js.Import
           ((entry_namespace, "./" ^ entry)
           :: ("$worker", "node:worker_threads")
           :: imports);
       ]
      @ Runtime.declarations runtime
      @ [
          Js.Const ("$exit", answer);
          Js.If
            ( built_by exit "Failure",
              [
                Js.Evaluate (Js.Call (report, [ Js.Member (exit, field_at 0) ]));
              ],
              [] );
        ]) )

type runnable = {
  launcher : string;
  worker : string;
  files : (string * string) list;
  listens : bool;
}

let generate_run (checked : Checked.program) =
  (* The dash keeps the entry distinct from every imported module. *)
  let entry = "midnite-entry.mjs" in
  Diagnostics.catch (fun () ->
      let roots, listens, worker =
        match checked.action with
        | None -> ([], false, print_main ~entry checked)
        | Some action -> run_main ~entry action
      in
      let compiled = Codegen.generate_program ~locations:true ~roots checked in
      {
        launcher = command_launcher ~listens;
        worker;
        files = (entry, compiled.entry) :: compiled.modules;
        listens;
      })

type checks = { runner : string; modules : (string * string) list }

(* No commands or host requests here. A worker can ask for its module cache
   to be released by sending the index of the first entry it hasn't run. *)
let checks_launcher =
  launch_worker
  ^ {|
let next = 0;
while (next !== null && !process.exitCode) {
  const worker = launch(next);
  next = null;
  worker.once("message", index => { next = index; });
  await new Promise(resolve => worker.once("exit", resolve));
}
|}

(* Node caches modules by URL. Give every entry its own directory, even
   when the generated sources happen to agree. Import each runner only
   after the previous one finishes: a later initialiser must not run first. *)
let sequence (batches : checks list) =
  let entry = "midnite-checks.mjs" in
  let files index batch =
    let prefix = string_of_int index ^ "/" in
    List.map
      (fun (name, source) -> (prefix ^ name, source))
      ((entry, batch.runner) :: batch.modules)
  in
  let worker =
    Printf.sprintf
      {|// Run independent entries in order, each with its own module graph.
import { memoryUsage, stdout } from "node:process";
import { parentPort, workerData as first } from "node:worker_threads";

// Cached modules retain top-level fixtures. Give a growing heap back
// before loading another entry, never in the middle of a report.
const limit = memoryUsage().heapUsed + 16 * 1024 * 1024;
for (let index = first; index < %d; index++) {
  if (index > first && memoryUsage().heapUsed > limit) {
    parentPort.postMessage(index);
    break;
  }
  console.log("batch\t" + index);
  await import(`./${index}/%s`);
  // The next entry might never yield. Drain the worker's output first.
  await new Promise(resolve => stdout.write("\n", resolve));
}
|}
      (List.length batches) entry
  in
  {
    launcher = checks_launcher;
    worker;
    files = List.concat (List.mapi files batches);
    listens = false;
  }

(* Report even a pass: a missing line must never count as a success. Catch
   failures of the case, not errors in the runner's own reporting. Render
   even a test's message as a literal, so no tab or newline can introduce a
   field or a record. *)
let run_checks =
  Printf.sprintf
    {|function $run_checks(cases, evaluate, report) {
  for (const [index, item] of cases.entries()) {
    let answer;
    try {
      answer = evaluate(item);
    } catch (error) {
      const why = error instanceof RangeError && /call stack/.test(error.message)
        ? "%s"
        : String(error instanceof Error ? error.message : error).replace(/\s+/g, " ");
      console.log([index, "stopped", why].join("\t"));
      continue;
    }
    console.log([index, ...report(answer, item)].join("\t"));
  }
}
|}
    too_deep

let run_tests =
  {|$run_checks($tests, ([test]) => test(), (check, [, type]) => {
  switch (check.$) {
    case "Pass": return ["pass"];
    case "Fail": return ["fail", $excerpt(check.$0)];
    case "Different": return ["different", ...$difference(check.$0, check.$1, type, $types)];
  }
  throw new Error("invalid Test.Check");
});
|}

let generate_tests (checked : Checked.program) (tests : Checked.test list) =
  let entry = module_file checked.entry in
  let compiled = Codegen.generate_program ~entry_in_place:true checked in
  let payloads = List.map (fun (test : Checked.test) -> test.payload) tests in
  let case (test : Checked.test) =
    Js.Array
      [
        Js.Member (Js.Ident entry_namespace, exported test.runs);
        described ~parameters:[] test.payload;
      ]
  in
  let runner =
    Js.to_string
      ([
         Js.Comment "Runs a test suite that the Midnite compiler made.";
         Js.Import [ (entry_namespace, "./" ^ entry) ];
       ]
      @ Runtime.declarations (Runtime.create [ Difference ])
      @ [
          Js.Raw run_checks;
          Js.Const
            ("$types", shown_types ~for_test:true checked.printed payloads);
          Js.Const ("$tests", Js.Array (List.map case tests));
          Js.Raw run_tests;
        ])
  in
  { runner; modules = (entry, compiled.entry) :: compiled.modules }

let run_examples =
  {|$run_checks($examples, ([first, second, equal]) => {
  const left = first();
  if (!second) return left;
  const right = second();
  return equal(left, right) ? true : [left, right];
}, (answer, [, , , type, types]) => {
  if (answer === true) return ["pass"];
  if (answer === false) return ["false"];
  return ["different", ...$difference(answer[0], answer[1], type, types)];
});
|}

let examples_runner (examples : Checked.examples list) =
  let numbered =
    List.mapi
      (fun index (examples : Checked.examples) ->
        ( Printf.sprintf "$examples%d" (index + 1),
          Printf.sprintf "$types%d" (index + 1),
          examples ))
      examples
  in
  let compared (examples : Checked.examples) =
    List.filter_map
      (fun (example : Checked.example) ->
        match example.check with
        | Is_true _ -> None
        | Are_equal { compared; _ } -> Some compared)
      examples.each
  in
  Js.to_string
    ([
       Js.Comment
         "Runs the examples of a program that the Midnite compiler made.";
       Js.Import
         (List.map
            (fun (namespace, _, (examples : Checked.examples)) ->
              (namespace, "./" ^ examples_file examples.of_module))
            numbered);
     ]
    @ Runtime.declarations (Runtime.create [ Difference ])
    @ [ Js.Raw run_checks ]
    (* The types that the sides of the examples of a module are made of, by
       the names that those examples write them with. *)
    @ List.filter_map
        (fun (_, types, (examples : Checked.examples)) ->
          match compared examples with
          | [] -> None
          | compared ->
              Some
                (Js.Const
                   (types, shown_types ~for_test:true examples.printed compared)))
        numbered
    @ [
        Js.Const
          ( "$examples",
            Js.Array
              (List.concat_map
                 (fun (namespace, types, (examples : Checked.examples)) ->
                   let from name = Js.Member (Js.Ident namespace, name) in
                   List.map
                     (fun (example : Checked.example) ->
                       match example.check with
                       | Is_true name -> Js.Array [ from name ]
                       | Are_equal { left; right; equal; compared } ->
                           Js.Array
                             [
                               from left;
                               from right;
                               from equal;
                               described ~example:true ~parameters:[] compared;
                               Js.Ident types;
                             ])
                     examples.each)
                 numbered) );
        Js.Raw run_examples;
      ])

let generate_examples checked examples =
  {
    runner = examples_runner examples;
    modules = Codegen.generate_examples checked examples;
  }
