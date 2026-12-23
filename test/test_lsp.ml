open Alcotest
open Lsp.Types
open Language_server

let original = "file:///work%20tree/src/%c3%a9%2b%23.nite"
let uri = Lsp.Uri.of_string original
let identifier = TextDocumentIdentifier.create ~uri
let notify documents message = fst (Documents.notify documents message)

(* Keep the exact spelling from the wire. The typed encoders used for the
   subsequent notifications will spell the same URI differently. *)
let did_open ?(uri = original) ?(version = 1) text documents =
  let item =
    `Assoc
      [
        ("uri", `String uri);
        ("languageId", `String "midnite");
        ("version", `Int version);
        ("text", `String text);
      ]
  in
  notify documents
    (Jsonrpc.Notification.create ~method_:"textDocument/didOpen"
       ~params:(`Assoc [ ("textDocument", item) ])
       ())

let send notification documents =
  notify documents (Lsp.Client_notification.to_jsonrpc notification)

let change version contentChanges =
  let textDocument = VersionedTextDocumentIdentifier.create ~uri ~version in
  send (TextDocumentDidChange { textDocument; contentChanges })

let save text = send (DidSaveTextDocument { textDocument = identifier; text })
let close = send (TextDocumentDidClose { textDocument = identifier })

let whole text : TextDocumentContentChangeEvent.t =
  `TextDocumentContentChangeWholeDocument { text }

let position (line, character) = Position.create ~line ~character

let replace start stop text =
  let range = Range.create ~start:(position start) ~end_:(position stop) in
  `TextDocumentContentChangePartial
    (TextDocumentContentChangePartial.create ~range ~text ())

let opened ?(uri = uri) documents =
  match Documents.find documents uri with
  | Some document -> document
  | None -> fail "expected the document to be open"

let check_text version text (document : Documents.document) =
  check int "version" version (Lsp.Text_document.version document.contents);
  check string "text" text (Lsp.Text_document.text document.contents)

let test_paths () =
  let other = "untitled:/work%20tree/src/%c3%a9%2b%23.nite" in
  let documents =
    Documents.empty |> did_open "first"
    |> did_open ~uri:other "second"
    |> change 2 [ whole "edited" ]
  in
  let file = opened documents in
  check_text 2 "edited" file;
  check string "client spelling" original file.uri;
  check (option string) "local path" (Some "/work tree/src/é+#.nite") file.path;
  let virtual_ = opened ~uri:(Lsp.Uri.of_string other) documents in
  check_text 1 "second" virtual_;
  check (option string) "not a local file" None virtual_.path;
  check
    (list (pair string string))
    "only local buffers"
    [ ("/work tree/src/é+#.nite", "edited") ]
    (Documents.unsaved documents);
  List.iter
    (fun uri ->
      let doc =
        opened ~uri:(Lsp.Uri.of_string uri) (did_open ~uri "" Documents.empty)
      in
      check (option string) uri None doc.path)
    [
      "/tmp/Main.nite";
      "file:relative";
      "file://remote/tmp/Main.nite";
      "file:///tmp/Main.nite?revision=1";
      "file:///tmp/Main.nite#other";
      "file:///a%00b";
    ]

let test_versions () =
  let documents =
    Documents.empty |> did_open "old"
    |> change 4 [ whole "new" ]
    |> change 4 [ whole "duplicate" ]
    |> change 2 [ whole "late" ]
    |> did_open "duplicate open" |> save None
  in
  check_text 4 "new" (opened documents);
  let saved = save (Some "saved") documents in
  check_text 4 "saved" (opened saved);
  let closed =
    saved |> close |> change 5 [ whole "late" ] |> save (Some "late")
  in
  check bool "still closed" true (Option.is_none (Documents.find closed uri));
  check_text 0 "" (opened (did_open ~version:0 "" closed))

let source = "a😀e\u{301}\r\nβx\r\n"

let test_changes () =
  let before = did_open source Documents.empty in
  let after =
    before
    |> change 2
         [
           replace (0, 1) (0, 3) "x\n";
           replace (1, 0) (1, 2) "π";
           replace (2, 0) (2, 1) "😀";
         ]
    |> change 3 [ replace (2, 2) (3, 0) "!" ]
  in
  check_text 3 "ax\nπ\r\n😀!" (opened after);
  check_text 1 source (opened before);
  let replaced = change 4 [ whole "a\n"; replace (1, 0) (1, 0) "b" ] after in
  check_text 4 "a\nb" (opened replaced)

let test_invalid_change () =
  let documents = did_open source Documents.empty in
  let edited =
    change 2
      [ replace (1, 0) (1, 1) "first"; replace (0, 2) (0, 3) "inside an emoji" ]
      documents
  in
  check_text 1 source (opened edited);
  let reversed = change 3 [ replace (0, 3) (0, 1) "backwards" ] edited in
  check_text 1 source (opened reversed);
  check_text 4 "ok" (opened (change 4 [ whole "ok" ] reversed))

let test_positions () =
  let document = opened (did_open source Documents.empty) in
  let points =
    [
      (0, (0, 0));
      (1, (0, 1));
      (5, (0, 3));
      (6, (0, 4));
      (8, (0, 5));
      (10, (1, 0));
      (12, (1, 1));
      (13, (1, 2));
      (15, (2, 0));
    ]
  in
  let coordinates (p : Position.t) = (p.line, p.character) in
  List.iter
    (fun (byte, point) ->
      check (option int) "UTF-16 to bytes" (Some byte)
        (Documents.offset document (position point));
      let span : Common.Location.span = { start = byte; stop = byte } in
      match Documents.range document span with
      | None -> failf "no range for byte %d" byte
      | Some range ->
          check (pair int int) "start" point (coordinates range.start);
          check (pair int int) "end" point (coordinates range.end_))
    points;
  let span : Common.Location.span = { start = 1; stop = 12 } in
  check (option string) "half-open multiline span" (Some "😀e\u{301}\r\nβ")
    (Option.bind
       (Documents.range document span)
       (Lsp.Text_document.substring document.contents));
  check (option int) "past the end of a line" (Some 8)
    (Documents.offset document (position (0, 10)));
  check (option int) "inside a surrogate pair" None
    (Documents.offset document (position (0, 2)));
  List.iter
    (fun start ->
      check bool "not a source boundary" true
        (Option.is_none (Documents.range document { start; stop = start })))
    [ -1; 2; 9; 16 ]

let test_many_positions () =
  let text = source ^ "x\n🙂\n\n\r\nlast" in
  let document = opened (did_open text Documents.empty) in
  let position = Documents.positions document in
  let check_at byte =
    let single = Documents.range document { start = byte; stop = byte } in
    let actual = position byte in
    check bool
      (Printf.sprintf "byte %d" byte)
      true
      (actual = Option.map (fun (r : Range.t) -> r.start) single)
  in
  (* Include non-boundaries, repeats, and a position before the last one. *)
  for byte = -1 to String.length text + 1 do
    check_at byte;
    check_at byte
  done;
  List.iter check_at [ 10; 13; 9; 0; 8; 5; 6 ]

let test_captured_locations () =
  let at filename : Common.Location.t =
    {
      filename;
      span = { start = 1; stop = 12 };
      position = { line = 1; column = 2 };
    }
  in
  let file = at "/work tree/src/é+#.nite" in
  let captured _ = Some source in
  (match Documents.location ~source:captured file with
  | None -> fail "missing location for an unopened import"
  | Some location ->
      check bool "file URI" true (Lsp.Uri.equal uri location.uri);
      check bool "range from captured bytes" true
        (location.range
        = Range.create ~start:(position (0, 1)) ~end_:(position (1, 1))));
  check bool "no range without the checked text" true
    (Option.is_none (Documents.location ~source:(fun _ -> None) file));
  check bool "no file URI for the embedded library" true
    (Option.is_none
       (Documents.location ~source:captured (at "midnite/Int.nite")))

let () =
  run "Language server"
    [
      ( "documents",
        [
          test_case "client URIs and filesystem paths" `Quick test_paths;
          test_case "versions, saves, close and reopen" `Quick test_versions;
          test_case "successive edits use the preceding text" `Quick
            test_changes;
          test_case "an invalid edit rejects the whole change" `Quick
            test_invalid_change;
          test_case "UTF-16 positions and UTF-8 spans" `Quick test_positions;
          test_case "many positions match single conversions" `Quick
            test_many_positions;
          test_case "locations in captured imports" `Quick
            test_captured_locations;
        ] );
    ]
