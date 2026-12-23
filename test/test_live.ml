open Alcotest
open Lsp.Types
open Editor
open Language_server

let main = "/work/src/Main.nite"
let shape = "/work/src/Geometry/Shape.nite"
let other = "/work/src/Other.nite"
let caller = "import Geometry.Shape as Shape\nmain = 1 + Shape.area"
let area value = "module Geometry.Shape exposing (area)\narea = " ^ value
let client = ClientCapabilities.create ()

let files : Frontend.Loader.files =
  { read = (fun _ -> Error "not found"); list = (fun _ -> []) }

(* Deliver notifications, expire a debounce and complete a check independently.
   In particular the next input can arrive before a worker result is accepted. *)
type session = { mutable documents : Documents.t; mutable checks : Checks.t }

let session ?sources () =
  { documents = Documents.empty; checks = Checks.create ?sources () }

let send s notification =
  let message = Lsp.Client_notification.to_jsonrpc notification in
  let documents, event = Documents.notify s.documents message in
  s.documents <- documents;
  Option.iter
    (fun event -> s.checks <- Checks.document ~documents event s.checks)
    event

let open_ s path text =
  let textDocument =
    TextDocumentItem.create ~uri:(Lsp.Uri.of_path path)
      ~languageId:(Other "midnite") ~version:1 ~text
  in
  send s (TextDocumentDidOpen { textDocument })

let edit s path version text =
  let textDocument =
    VersionedTextDocumentIdentifier.create ~uri:(Lsp.Uri.of_path path) ~version
  in
  let contentChanges : TextDocumentContentChangeEvent.t list =
    [ `TextDocumentContentChangeWholeDocument { text } ]
  in
  send s (TextDocumentDidChange { textDocument; contentChanges })

let close s path =
  let textDocument =
    TextDocumentIdentifier.create ~uri:(Lsp.Uri.of_path path)
  in
  send s (TextDocumentDidClose { textDocument })

let job ?(delayed = false) s =
  match Checks.next s.checks with
  | Ready job when not delayed -> job
  | Debounce job when delayed -> job
  | Idle -> fail "nothing scheduled"
  | Ready _ -> fail "expected a pause before checking"
  | Debounce _ -> fail "expected an immediate check"

let run ?(library = Standard_library.modules) ?(files = files) job =
  match Checks.run ~library ~files ~client ~cancelled:(fun () -> false) job with
  | Some result -> result
  | None -> fail "unexpected cancellation"

let finish s result =
  let checks, notifications = Checks.finish ~client s.checks result in
  s.checks <- checks;
  List.map
    (fun n ->
      match Lsp.Server_notification.of_jsonrpc n with
      | Ok (PublishDiagnostics p) ->
          (Lsp.Uri.to_path p.uri, List.length p.diagnostics)
      | _ -> fail "expected diagnostics")
    notifications

let publications = check (list (pair string int))
let settle s = finish s (run (job s))

let test_stale_import () =
  let s = session () in
  open_ s shape (area "41");
  open_ s main caller;
  publications "clean" [] (settle s);
  edit s shape 2 (area "\"bad\"");
  let first = job ~delayed:true s in
  let stale = run first in
  edit s shape 3 (area "42");
  check bool "cancelled by import, not entry" false
    (Checks.current s.checks first);
  publications "reject a completed error" [] (finish s stale);
  let latest = job ~delayed:true s in
  edit s shape 2 (area "\"old\"");
  check bool "stale edit didn't reschedule" true
    (Checks.current s.checks latest);
  publications "new job survived" [] (finish s (run latest));
  edit s shape 4 (area "\"bad\"");
  publications "one error" [ (main, 1) ] (finish s (run (job ~delayed:true s)));
  edit s shape 5 (area "0");
  let clear = run (job ~delayed:true s) in
  close s shape;
  open_ s shape (area "\"bad\"");
  publications "can't clear across close/reopen" [] (finish s clear);
  publications "keep previously published error" [] (settle s);
  close s main;
  publications "last caller closed" [ (main, 0) ] (settle s)

let test_resolution () =
  let s = session () in
  let resolve offset = Checks.resolve s.checks ~path:main ~offset in
  let use = String.length "import Geometry.Shape\nmain = Geometry.Shape." in
  let pending () =
    check bool "no answer from an earlier check" true
      (resolve 22 = `Pending && resolve use = `Pending)
  in
  let answer line expected =
    (match resolve 22 with
    | `Resolved (Some h) ->
        check string "checked signature" expected h.occurrence.declaration
    | _ -> fail "missing hover");
    match resolve use with
    | `Resolved (Some { target = Some { uri; range }; _ }) ->
        check string "actual module" shape (Lsp.Uri.to_path uri);
        check int "current declaration line" line range.start.line
    | _ -> fail "missing definition"
  in
  open_ s shape (area "1");
  open_ s main "import Geometry.Shape\nmain = Geometry.Shape.area";
  pending ();
  publications "initial check" [] (settle s);
  answer 1 "main : Int";
  edit s shape 2 ("\n" ^ area "True");
  pending ();
  let obsolete = run (job ~delayed:true s) in
  edit s shape 3 ("\n\n" ^ area "\"new\"");
  publications "no stale results" [] (finish s obsolete);
  pending ();
  publications "new generation" [] (finish s (run (job ~delayed:true s)));
  answer 3 "main : String";
  open_ s other "main = 0";
  publications "other file" [] (settle s);
  edit s other 2 "main = 1";
  answer 3 "main : String";
  close s main;
  publications "closed" [] (settle s);
  check bool "closed text forgotten" true (resolve use = `Resolved None)

let test_warning_selection () =
  let s = session () in
  let needed col =
    let point = Position.create ~line:0 ~character:col in
    Checks.may_fix s.checks ~path:main
      ~range:(Range.create ~start:point ~end_:point)
  in
  open_ s main "fun keep(x, y) = x\nmain = 0";
  check bool "no current result yet" true (needed 12);
  publications "warning" [ (main, 1) ] (settle s);
  check bool "unused" true (needed 12);
  check bool "used" false (needed 9);
  edit s main 2 "fun keep(x, y) = y\nmain = 0";
  check bool "don't reject an edit using the old check" true (needed 9);
  ignore (finish s (run (job ~delayed:true s)));
  check bool "updated" false (needed 12);
  check bool "new warning" true (needed 9);
  edit s main 3 "fun keep(x, y) = x + y\nmain = 0";
  ignore (finish s (run (job ~delayed:true s)));
  check bool "clean" false (needed 9)

let test_affected_entries () =
  let s = session () in
  open_ s shape (area "41");
  open_ s main caller;
  open_ s other "import Missing\nmain = Missing.value";
  publications "independent error" [ (other, 1) ] (settle s);
  edit s shape 2 (area "\"x\"");
  let listed = ref [] in
  let list path =
    listed := path :: !listed;
    []
  in
  let result = run ~files:{ files with list } (job ~delayed:true s) in
  publications "only changed findings" [ (main, 1) ] (finish s result);
  (* Loader lists each directory once per entry. Other shares the same
     directory but didn't read Shape and must not be rechecked. *)
  check int "Main and Shape only" 2
    (List.length (List.filter (( = ) "/work/src") !listed));
  close s shape;
  publications "missing module replaces type error" [ (main, 1) ] (settle s);
  open_ s shape (area "41");
  publications "new intermediate directory" [ (main, 0) ] (settle s);
  close s other;
  publications "retained independent contribution" [ (other, 0) ] (settle s)

let watched s type_ path =
  let event = FileEvent.create ~type_ ~uri:(Lsp.Uri.of_path path) in
  s.checks <- Checks.watched ~documents:s.documents [ event ] s.checks

let test_watched () =
  let s = session () in
  open_ s main caller;
  let list = function
    | "/work/src" -> [ "Geometry" ]
    | "/work/src/Geometry" -> [ "Shape.nite" ]
    | _ -> []
  in
  let unreadable = run ~files:{ files with list } (job s) in
  (* During a first check there are no previous reads to invalidate. *)
  watched s Changed shape;
  publications "stale disk result" [] (finish s unreadable);
  publications "unreadable import"
    [ (main, 1) ]
    (finish s (run ~files:{ files with list } (job s)));
  watched s Changed shape;
  let readable = { Frontend.Loader.list; read = (fun _ -> Ok (area "1")) } in
  publications "retry failed read"
    [ (main, 0) ]
    (finish s (run ~files:readable (job s)));
  watched s Changed other;
  check bool "unrelated file stays idle" true (Checks.next s.checks = Idle);
  open_ s shape (area "1");
  let pending = job s in
  watched s Deleted shape;
  check bool "open text shadows disk" true (Checks.current s.checks pending)

let test_library_entry () =
  let directory = "/work/core" in
  let list_path = directory ^ "/List.nite"
  and decode = directory ^ "/Json.Decode.nite" in
  let lists value = "module List exposing (one)\none = " ^ value in
  let decoder =
    "module Json.Decode exposing (n)\nimport List\nn = 1 + List.one"
  in
  let library = [ ("List", lists "1"); ("Json.Decode", decoder) ] in
  let listed = ref [] in
  let listing path =
    listed := path :: !listed;
    if path = directory then [ "List.nite"; "Json.Decode.nite" ] else []
  in
  let files = { files with list = listing } in
  let sources =
    match Analysis.library_sources ~library ~files ~directory with
    | Error message -> fail message
    | Ok sources -> sources
  in
  let s = session ~sources () in
  let batch ?delayed expected =
    listed := [];
    let messages = finish s (run ~library ~files (job ?delayed s)) in
    check (list string) "checks performed" expected
      (List.sort String.compare !listed);
    messages
  in
  open_ s list_path (lists "1");
  open_ s decode decoder;
  open_ s main "main = 1 + List.one";
  publications "two modules share one check" []
    (batch [ directory; "/work/src" ]);
  edit s list_path 2 (lists "\"one\"");
  publications "only the physical library sees the change"
    [ (decode, 1) ]
    (batch ~delayed:true [ directory ]);
  edit s main 2 "main = 2 + List.one";
  publications "application still uses embedded code" []
    (batch ~delayed:true [ "/work/src" ]);
  watched s Created (directory ^ "/Other.nite.inc");
  watched s Created (directory ^ "/Other.nite");
  check bool "ignore unrelated files beside modules" true
    (Checks.next s.checks = Idle);
  watched s Created (list_path ^ ".inc");
  publications "new table rechecks the library" [] (batch [ directory ]);
  (* The read of List fails before the checker can read the open decoder.
     If the client has no watcher, the next edit must still retry List. *)
  close s list_path;
  publications "disk read failed"
    [ (decode, 0); (list_path, 1) ]
    (batch [ directory ]);
  let files = { files with read = (fun _ -> Ok (lists "1")) } in
  edit s decode 2 (decoder ^ "\n");
  publications "retry all members"
    [ (list_path, 0) ]
    (finish s (run ~library ~files (job ~delayed:true s)))

let test_cancel () =
  let s = session () in
  open_ s main "main = 1";
  open_ s other "main = 2";
  let old = job s in
  let count = ref 0 in
  let list _ =
    incr count;
    if !count = 1 then edit s main 2 "main = (";
    []
  in
  let result =
    Checks.run ~library:Standard_library.modules ~files:{ files with list }
      ~client
      ~cancelled:(fun () -> not (Checks.current s.checks old))
      old
  in
  check bool "no partial results" true (Option.is_none result);
  check int "stop before the next entry" 1 !count;
  publications "latest batch"
    [ (main, 1) ]
    (finish s (run (job ~delayed:true s)))

let test_checker_failure () =
  let files : Frontend.Loader.files =
    { list = (fun _ -> [ "Bad.nite" ]); read = (fun _ -> raise Exit) }
  in
  let s = session () in
  open_ s main "import Bad\nmain = Bad.value";
  let document =
    Option.get (Documents.find s.documents (Lsp.Uri.of_path main))
  in
  let reader, writer = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () ->
      Unix.close reader;
      Unix.close writer)
  @@ fun () ->
  let on_failure = function
    | Exit -> ignore (Unix.write_substring writer "!" 0 1)
    | exn -> raise exn
  in
  Worker.with_worker ~library:[] ~files
    ~project:(fun _ -> Ok [])
    ~client ~publish:ignore ~on_failure
  @@ fun worker ->
  Worker.document worker ~documents:s.documents (Opened, document);
  (* The editor is waiting for us. There may never be another input or EOF. *)
  let ready, _, _ = Unix.select [ reader ] [] [] 3. in
  check bool "reported before joining the worker" true (ready <> [])

let test_release () =
  let s = session () in
  let texts = Weak.create 100 in
  for i = 0 to 99 do
    let text = Printf.sprintf "main = %d" i in
    if i = 0 then open_ s main text else edit s main (i + 1) text;
    Weak.set texts i (List.assoc_opt main (Documents.unsaved s.documents))
  done;
  Gc.full_major ();
  check int "only latest edit retained" 1
    (List.init (Weak.length texts) (Weak.check texts)
    |> List.filter Fun.id |> List.length);
  publications "checked" [] (finish s (run (job ~delayed:true s)));
  close s main;
  publications "closed" [] (settle s);
  Gc.full_major ();
  check bool "no closed text" false (Weak.check texts 99);
  check bool "no work" true (Checks.next s.checks = Idle)

let () =
  Alcotest.run "Live diagnostics"
    [
      ( "checks",
        [
          test_case "stale errors and clears" `Quick test_stale_import;
          test_case "hovers and definitions reject stale checks of imports"
            `Quick test_resolution;
          test_case "only skip fixes on a current check" `Quick
            test_warning_selection;
          test_case "dependencies and directory lookups" `Quick
            test_affected_entries;
          test_case "watched files and failed reads" `Quick test_watched;
          test_case "one library check, separate from applications" `Quick
            test_library_entry;
          test_case "cancel between entries" `Quick test_cancel;
          test_case "a failed checker reports immediately" `Quick
            test_checker_failure;
          test_case "release old texts" `Quick test_release;
        ] );
    ]
