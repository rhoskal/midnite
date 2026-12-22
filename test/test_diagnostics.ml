open Alcotest
open Common

let at filename line column start stop : Location.t =
  { filename; position = { line; column }; span = { start; stop } }

let problem ?related ?hint location =
  match
    Diagnostics.catch (fun () ->
        Diagnostics.fail ?related ?hint location "problem")
  with
  | Error diagnostic -> diagnostic
  | Ok _ -> fail "expected a diagnostic"

let single () =
  let d = problem (at "one.nite" 1 3 2 2) in
  check int "no related locations" 0 (List.length d.related);
  check string "one caret at end of file"
    {|one.nite:1:3: error: problem

 1 | ab
   |   ^
|}
    (Diagnostics.render ~source:"ab" d)

let several () =
  let source = "é\tβb\r\n" ^ String.make 8 '\n' ^ "bad!" in
  let d =
    problem (at "one.nite" 10 1 16 19)
      ~related:
        [
          Diagnostics.related (at "one.nite" 1 3 3 16)
            "a span over several lines";
          Diagnostics.related (at "one.nite" 1 1 0 2) "on the same line";
        ]
      ~hint:"fix"
  in
  check string "primary first, labels in order, hint last"
    {|one.nite:10:1: error: problem

 10 | bad!
    | ^^^

  1 | é βb
    |   ^^ a span over several lines
    | ^ on the same line

hint: fix
|}
    (Diagnostics.render ~source d)

let other_files () =
  let d =
    problem (at "one.nite" 1 1 0 1)
      ~related:
        [
          Diagnostics.related (at "two.nite" 1 1 0 2) "other";
          Diagnostics.related (at "lost.nite" 2 4 8 12) "missing";
          Diagnostics.related (at "one.nite" 1 2 1 2) "back";
        ]
      ~hint:"fix"
  in
  let source file =
    List.assoc_opt file [ ("one.nite", "ab"); ("two.nite", "cd") ]
  in
  check string "each file has its own offsets"
    {|one.nite:1:1: error: problem

 1 | ab
   | ^

two.nite:1:1:
 1 | cd
   | ^^ other

lost.nite:2:4: missing

one.nite:1:2:
 1 | ab
   |  ^ back

hint: fix
|}
    (Diagnostics.render_with ~source d)

let unavailable () =
  let d =
    problem (at "one.nite" 1 1 0 1)
      ~related:[ Diagnostics.related (at "two.nite" 1 1 0 1) "other" ]
      ~hint:"fix"
  in
  check string "labels and hint survive without sources"
    "one.nite:1:1: error: PROBLEM\n\ntwo.nite:1:1: OTHER\n\nhint: FIX\n"
    (Diagnostics.render_with
       ~source:(fun _ -> None)
       (Diagnostics.map_messages String.uppercase_ascii d))

let () =
  run "Diagnostics"
    [
      ( "render",
        [
          test_case "one location" `Quick single;
          test_case "several locations" `Quick several;
          test_case "other files" `Quick other_files;
          test_case "unavailable sources" `Quick unavailable;
        ] );
    ]
