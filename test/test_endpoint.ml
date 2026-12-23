open Alcotest
open Host.Endpoint

let parsing () =
  List.iter
    (fun s -> check (option string) s (Some s) (Option.map to_string (parse s)))
    [ "127.0.0.1:0"; "127.0.0.1:1"; "192.0.2.25:443"; "10.20.0.1:65535" ];
  List.iter
    (fun s -> check (option string) s None (Option.map to_string (parse s)))
    [
      "";
      ":80";
      "*:80";
      "0.0.0.0:80";
      "0.0.0.1:80";
      "localhost:80";
      "224.0.0.1:80";
      "255.255.255.255:80";
      "127.0.0.1";
      "127.0.0.1:";
      "127.1:80";
      "127.0.0.1:080";
      "127.0.0.1:+80";
      "127.0.0.1:-1";
      "127.0.0.1:65536";
      "127.0.0.1:8_0";
      "127.0.0.1:80\000";
      "127.0.0.1:80\n";
      "127.0.0.1:80-90";
      "127.0.0.1:80:90";
      "127.0.0.2:0";
      "10.0.0.1:0";
      "127.00.0.1:80";
      "127.0.256.1:80";
      "127.0.0.-1:80";
      "0x7f.0.0.1:80";
      "2130706433:80";
      "[::1]:80";
      "/tmp/x:80";
    ]

let exact () =
  let grant s = Option.get (parse s) in
  let loop = grant "127.0.0.1:0" and fixed = grant "127.0.0.1:80" in
  let denied grants s = check bool s true (authorize grants s = Error Denied) in
  denied [] "127.0.0.1:0";
  denied [ loop ] "127.0.0.1:80";
  denied [ fixed ] "127.0.0.1:0";
  denied [ loop; fixed ] "127.0.0.1:81";
  denied [ fixed ] "127.0.0.2:80";
  check bool "not resolved" true
    (authorize [ fixed ] "localhost:80" = Error Invalid);
  check bool "exact" true (authorize [ loop; fixed ] "127.0.0.1:80" = Ok fixed)

let () =
  run "listen"
    [
      ( "endpoints",
        [ test_case "canonical" `Quick parsing; test_case "exact" `Quick exact ]
      );
    ]
