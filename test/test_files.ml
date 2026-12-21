open Alcotest
open Host.Files

let problem =
  let name = function
    | Denied -> "Denied"
    | Missing -> "Missing"
    | NotDirectory -> "NotDirectory"
    | IsDirectory -> "IsDirectory"
    | InvalidUtf8 -> "InvalidUtf8"
    | ReadFailed -> "ReadFailed"
    | WriteFailed -> "WriteFailed"
  in
  testable (fun out error -> Format.pp_print_string out (name error)) ( = )

let kinds =
  let show out = function
    | Regular -> Format.pp_print_string out "Regular"
    | Directory -> Format.pp_print_string out "Directory"
  in
  check (result (testable show ( = )) problem)

let reads = check (result string problem)
let lists = check (result (Alcotest.list string) problem)
let writes = check (result unit problem)

let creates =
  let show out = function
    | AlreadyExists -> Format.pp_print_string out "AlreadyExists"
    | CannotCreate error ->
        Format.fprintf out "CannotCreate(%a)" (pp problem) error
  in
  check (result unit (testable show ( = )))

let cannot_create files path error =
  List.iter
    (fun save ->
      creates path (Error (CannotCreate error)) (save files path ~contents:"no"))
    [ create; publish ]

let put path text =
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel text)

let get path = In_channel.with_open_bin path In_channel.input_all

let rec remove path =
  if (Unix.lstat path).st_kind = S_DIR then begin
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Unix.rmdir path
  end
  else Unix.unlink path

let in_directory test () =
  let before = Sys.getcwd () in
  let scratch = Unix.realpath (Filename.temp_dir "midnite-files-" "") in
  Fun.protect
    ~finally:(fun () ->
      Sys.chdir before;
      remove scratch)
    (fun () ->
      Sys.chdir scratch;
      Unix.mkdir "in" 0o700;
      put "in/one" "first";
      put "outside" "untouched";
      test ();
      check string "outside file" "untouched" (get "outside"))

let denied () =
  with_grants ~read:[] ~write:[] (fun files ->
      lists "no listing" (Error Denied) (list files "in");
      reads "existing" (Error Denied) (read files "in/one");
      reads "absent" (Error Denied) (read files "no");
      writes "no overwrite" (Error Denied) (write files "in/one" ~contents:"");
      writes "no creation" (Error Denied) (write files "new" ~contents:"");
      List.iter
        (fun path -> cannot_create files path Denied)
        [ "in/one"; "new" ]);
  check string "not truncated" "first" (get "in/one");
  check bool "not created" false (Sys.file_exists "new")

let separate () =
  Unix.mkdir "out" 0o700;
  put "out/result" "longer";
  with_grants ~read:[ "in" ] ~write:[ "out" ] (fun files ->
      lists "names" (Ok [ "one" ]) (list files "in");
      lists "again" (Ok [ "one" ]) (list files "./in/");
      reads "read" (Ok "first") (read files "in//./one");
      writes "read only" (Error Denied) (write files "in/one" ~contents:"");
      writes "write" (Ok ()) (write files "out/result" ~contents:"x");
      reads "write only" (Error Denied) (read files "out/result");
      kinds "write only" (Error Denied) (kind files "out/result");
      lists "no listing either" (Error Denied) (list files "out"));
  check string "old suffix removed" "x" (get "out/result")

let exact () =
  let all = [ "in/one"; "in/new"; "another name" ] in
  with_grants ~read:all ~write:all (fun files ->
      reads "one" (Ok "first") (read files "in/one");
      lists "not the directory" (Error Denied) (list files "in");
      kinds "not the parent" (Error Denied) (kind files "in");
      kinds "exact name" (Ok Regular) (kind files "./in/one");
      kinds "new" (Error Missing) (kind files "in/new");
      kinds "not a sibling" (Error Denied) (kind files "in/news");
      reads "new" (Error Missing) (read files "in/new");
      writes "only one name" (Error Denied) (write files "in/news" ~contents:"");
      writes "new" (Ok ()) (write files "in/new" ~contents:"");
      reads "created" (Ok "") (read files "in/new");
      check int "private file" 0 ((Unix.stat "in/new").st_perm land 0o077);
      Unix.mkdir "another name" 0o700;
      put "another name/one" "no";
      kinds "still the same name" (Ok Directory) (kind files "another name");
      kinds "no widening" (Error Denied) (kind files "another name/one");
      lists "no widening" (Error Denied) (list files "another name");
      reads "no widening" (Error Denied) (read files "another name/one");
      writes "no widening" (Error Denied)
        (write files "another name/two" ~contents:"");
      cannot_create files "another name/two" Denied)

let inspection () =
  put "in/image" "\xff";
  Unix.mkdir "in/sub" 0o700;
  with_grants ~read:[ "in" ] ~write:[] (fun files ->
      List.iter
        (fun path -> kinds path (Ok Directory) (kind files path))
        [ "in"; "in/sub"; "in/sub/"; "in/sub/.." ];
      List.iter
        (fun path -> kinds path (Error NotDirectory) (kind files path))
        [ "in/one/"; "in/one/."; "in/one/child" ];
      kinds "missing parent" (Error Missing) (kind files "in/no/child");
      kinds "binary" (Ok Regular) (kind files "in/image");
      reads "not text" (Error InvalidUtf8) (read files "in/image");
      Unix.chmod "in/image" 0;
      kinds "no content permission needed" (Ok Regular) (kind files "in/image");
      Unix.unlink "in/image";
      kinds "disappeared" (Error Missing) (kind files "in/image");
      Unix.symlink "../outside" "in/image";
      kinds "now a link" (Error Denied) (kind files "in/image");
      reads "inspect did not grant access" (Error Denied)
        (read files "in/image"));
  with_grants ~read:[ "in/no/child" ] ~write:[] (fun files ->
      kinds "cannot pin parent" (Error Denied) (kind files "in/no/child"))

let exclusive save () =
  let contents = "\xef\xbb\xbf😀\000\r\nlast" in
  Unix.mkdir "work" 0o700;
  with_grants ~workspace:"work" ~read:[] ~write:[ "in/new"; "in/taken" ]
    (fun files ->
      creates "exact name" (Error (CannotCreate Denied))
        (save files "in/news" ~contents);
      creates "write only" (Ok ()) (save files "in/new" ~contents);
      reads "no read grant" (Error Denied) (read files "in/new");
      check int "private file" 0 ((Unix.stat "in/new").st_perm land 0o077);
      creates "same name" (Error AlreadyExists)
        (save files "./in/new" ~contents:"replacement");
      check string "original bytes" contents (get "in/new");
      writes "write can still replace" (Ok ())
        (write files "in/new" ~contents:"x");
      check string "replaced" "x" (get "in/new");
      (* A different writer takes the name after the grant was pinned. *)
      put "in/taken" "\xff";
      Unix.chmod "in/taken" 0;
      creates "no access to the contents needed" (Error AlreadyExists)
        (save files "in/taken" ~contents);
      Unix.chmod "in/taken" 0o600;
      check string "other writer" "\xff" (get "in/taken"))

let competing_creators save () =
  let path = "in/race" in
  let left, right = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let attempt mine other contents =
    Unix.close other;
    let workspace = Filename.temp_dir ~temp_dir:"." "work-" "" in
    with_grants ~workspace ~read:[] ~write:[ path ] (fun files ->
        (* Each process sees EOF once the other has pinned the parent too. *)
        Unix.shutdown mine Unix.SHUTDOWN_SEND;
        ignore (Unix.read mine (Bytes.create 1) 0 1);
        Unix.close mine;
        save files path ~contents)
  in
  match Unix.fork () with
  | 0 ->
      Unix._exit
        (match attempt left right "child" with
        | Ok () -> 0
        | Error AlreadyExists -> 1
        | Error _ | (exception _) -> 2)
  | pid ->
      let result = attempt right left "parent" in
      let winner =
        match (result, snd (Unix.waitpid [] pid)) with
        | Ok (), WEXITED 1 -> "parent"
        | Error AlreadyExists, WEXITED 0 -> "child"
        | _ -> fail "expected one success and one collision"
      in
      check string "winner's bytes" winner (get path)

(* Hold publication between the initial kind check and the committing system
   call, without relying on the relative speed of a reader and a writer. *)
let with_stage test =
  Unix.mkdir "work" 0o700;
  let parent = Unix.openfile "in" [ O_RDONLY; O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close parent) @@ fun () ->
  Host.Publication.with_workspace (Some "work") @@ fun workspace ->
  test (Host.Publication.at workspace ~parent ~name:"new")

let staging () =
  with_stage @@ fun save ->
  let hidden () =
    check (array string) "no sibling or final name" [| "one" |]
      (Sys.readdir "in");
    check (array string) "no temporary name" [||] (Sys.readdir "work")
  in
  let prefix fd =
    check int "prefix" 3 (Unix.write_substring fd "abc" 0 3);
    check int "unnamed" 0 (Unix.fstat fd).st_nlink;
    hidden ()
  in
  writes "failed after three bytes" (Error WriteFailed)
    (save (fun fd ->
         prefix fd;
         Error WriteFailed));
  hidden ();
  check_raises "interrupted" Exit (fun () ->
      ignore
        (save (fun fd ->
             prefix fd;
             raise Exit)));
  hidden ();
  writes "retry" (Ok ())
    (save (fun fd ->
         prefix fd;
         check int "suffix" 3 (Unix.write_substring fd "def" 0 3);
         hidden ();
         Ok ()));
  check int "only link" 1 (Unix.stat "in/new").st_nlink;
  check string "all bytes" "abcdef" (get "in/new")

let late_names () =
  with_stage @@ fun save ->
  let insert change fd =
    check int "staged" 4 (Unix.write_substring fd "ours" 0 4);
    change ();
    Ok ()
  in
  check_raises "competing writer" Host.Publication.Occupied (fun () ->
      ignore (save (insert (fun () -> put "in/new" "theirs"))));
  check string "winner unchanged" "theirs" (get "in/new");
  List.iter
    (fun path ->
      Unix.unlink "in/new";
      (match save (insert (fun () -> Unix.symlink path "in/new")) with
      | (exception Host.Publication.Occupied)
      | (exception Unix.Unix_error (ELOOP, _, _)) ->
          ()
      | _ -> fail "the commit must refuse a late symbolic link");
      check string "link unchanged" path (Unix.readlink "in/new");
      check bool "no redirection" false
        (Sys.file_exists (Filename.concat "in" path)))
    [ "sibling"; "../ungranted" ]

let workspace () =
  (* Hosts that don't need the command's workspace can still publish. A host
     that needs it must not mistake a private collision for the target. *)
  Unix.mkdir "work" 0o700;
  put "work/.stage" "unrelated";
  with_grants ~workspace:"work" ~read:[] ~write:[ "in/new" ] (fun files ->
      match publish files "in/new" ~contents:"complete" with
      | Ok () -> check string "no workspace needed" "complete" (get "in/new")
      | Error (CannotCreate WriteFailed) ->
          check bool "no fallback" false (Sys.file_exists "in/new");
          creates "explicit creation" (Ok ())
            (create files "in/new" ~contents:"")
      | _ -> fail "a staging failure must be a write failure");
  check string "not removed" "unrelated" (get "work/.stage")

let paths () =
  Unix.mkdir "in/sub" 0o700;
  Unix.mkdir "inside" 0o700;
  put "inside/one" "no";
  let absolute = Filename.concat (Sys.getcwd ()) "in" in
  with_grants ~read:[ "in/./sub/.." ] ~write:[ absolute ] (fun files ->
      reads "absolute" (Ok "first") (read files (absolute ^ "/one"));
      writes "descendant" (Ok ()) (write files "in/sub/two" ~contents:"second");
      reads "descendant" (Ok "second") (read files "in/sub/two");
      reads "within" (Ok "first") (read files "in/sub/../one");
      List.iter
        (fun path ->
          kinds path (Error Denied) (kind files path);
          reads path (Error Denied) (read files path);
          lists path (Error Denied) (list files path);
          writes path (Error Denied) (write files path ~contents:"no");
          cannot_create files path Denied)
        [
          "";
          "in/one\000suffix";
          "in/../outside";
          "inside/one";
          absolute ^ "/../outside";
        ])

let links () =
  Unix.symlink "../outside" "in/link";
  Unix.symlink ".." "in/parent";
  Unix.symlink "../new" "in/dangling";
  Unix.link "outside" "in/hard";
  Unix.mkfifo "in/pipe" 0o600;
  let check_paths files paths =
    List.iter
      (fun path ->
        kinds path (Error Denied) (kind files path);
        reads path (Error Denied) (read files path);
        writes path (Error Denied) (write files path ~contents:"no");
        cannot_create files path Denied)
      paths
  in
  let paths =
    [ "in/link"; "in/parent/outside"; "in/dangling"; "in/hard"; "in/pipe" ]
  in
  with_grants ~read:[ "in" ] ~write:[ "in" ] (fun files ->
      lists "linked directory" (Error Denied) (list files "in/parent");
      check_paths files paths);
  with_grants ~read:paths ~write:paths (fun files -> check_paths files paths);
  check bool "dangling link not followed" false (Sys.file_exists "new")

let replacement () =
  let grants = [ "in" ] in
  Unix.mkdir "work" 0o700;
  with_grants ~workspace:"work" ~read:grants ~write:grants (fun files ->
      Unix.rename "work" "relocated";
      Unix.rename "in" "moved";
      Unix.mkdir "in" 0o700;
      put "in/one" "different";
      reads "original directory" (Ok "first") (read files "in/one");
      writes "original directory" (Ok ())
        (write files "in/one" ~contents:"updated");
      check string "pinned" "updated" (get "moved/one");
      check string "not replaced" "different" (get "in/one");
      creates "original directory" (Ok ()) (create files "in/new" ~contents:"");
      check string "created there" "" (get "moved/new");
      kinds "pinned directory" (Ok Regular) (kind files "in/new");
      check bool "not in replacement" false (Sys.file_exists "in/new");
      creates "pinned parent and workspace" (Ok ())
        (publish files "in/ready" ~contents:"");
      check string "published there" "" (get "moved/ready");
      check bool "not in replacement" false (Sys.file_exists "in/ready");
      Unix.symlink "../outside" "moved/swap";
      writes "link after grant" (Error Denied)
        (write files "in/swap" ~contents:"no");
      cannot_create files "in/swap" Denied)

let rollback () =
  let open Host.Directory in
  let start () =
    with_destination "project" @@ fun root ->
    with_new_directory root "src" @@ fun src ->
    with_new_file src "first" "ours" @@ fun () ->
    with_new_file src "second" "ours" @@ fun () ->
    (* A replacement for a file, and a link in place of its parent, while
       both are still open. Neither further writes nor cleanup may follow it. *)
    Unix.rename "project/src" "moved";
    Unix.symlink "../in" "project/src";
    Unix.unlink "moved/second";
    put "moved/second" "theirs";
    with_new_file src "one" "new" @@ fun () ->
    check string "created in the original directory" "new" (get "moved/one");
    raise Exit
  in
  check_raises "interrupted" Exit start;
  check (array string) "only the replacement remains" [| "second" |]
    (Sys.readdir "moved");
  check string "replacement unchanged" "theirs" (get "moved/second");
  check string "link unchanged" "../in" (Unix.readlink "project/src");
  check string "link target unchanged" "first" (get "in/one")

let lifetime () =
  let old = with_grants ~read:[ "in" ] ~write:[ "in" ] Fun.id in
  (* Even if a later invocation reuses the descriptor numbers. *)
  with_grants ~read:[ "." ] ~write:[ "." ] (fun _ ->
      kinds "released inspection" (Error Denied) (kind old "in");
      reads "released read" (Error Denied) (read old "in/outside");
      writes "released write" (Error Denied)
        (write old "in/outside" ~contents:"no");
      cannot_create old "in/outside" Denied)

let failures () =
  with_grants ~read:[ "in" ] ~write:[ "in" ] (fun files ->
      reads "directory" (Error IsDirectory) (read files "in");
      writes "directory" (Error IsDirectory) (write files "in" ~contents:"");
      Unix.mkdir "in/sub" 0o700;
      reads "trailing slash" (Error IsDirectory) (read files "in/sub/");
      lists "not directory" (Error NotDirectory) (list files "in/one");
      reads "not directory" (Error NotDirectory) (read files "in/one/two");
      writes "no parent" (Error Missing) (write files "in/no/two" ~contents:"");
      reads "missing" (Error Missing) (read files "in/no");
      writes "not a file name" (Error NotDirectory)
        (write files "in/one/" ~contents:"");
      List.iter
        (fun (path, error) -> cannot_create files path error)
        [
          ("in", IsDirectory);
          ("in/sub", IsDirectory);
          ("in/no/two", Missing);
          ("in/one/two", NotDirectory);
          ("in/one/", NotDirectory);
        ]);
  check string "file unchanged" "first" (get "in/one")

let utf8 () =
  let contents = "\xef\xbb\xbf" ^ String.make 8188 'x' ^ "😀\000\r\n" in
  with_grants ~read:[ "in" ] ~write:[ "in" ] (fun files ->
      writes "text" (Ok ()) (write files "in/😀" ~contents);
      reads "no translation" (Ok contents) (read files "in/😀");
      put "in/one" "bad\xff";
      reads "invalid contents" (Error InvalidUtf8) (read files "in/one");
      (* Some file systems refuse the name in the first place. *)
      match put "in/\xff" "text" with
      | () -> lists "invalid name" (Error InvalidUtf8) (list files "in")
      | exception Sys_error _ -> ())

let () =
  let case name test = test_case name `Quick (in_directory test) in
  run "File grants"
    [
      ( "host",
        [
          case "denied by default" denied;
          case "independent read and write" separate;
          case "exact files, including new ones" exact;
          case "inspect without opening the file" inspection;
          case "create without reading or replacing" (exclusive create);
          case "competing creators" (competing_creators create);
          case "publish without reading or replacing" (exclusive publish);
          case "competing publishers" (competing_creators publish);
          case "private until complete" staging;
          case "a name taken during staging" late_names;
          case "a private staging collision" workspace;
          case "whole components from the working directory" paths;
          case "links and special files" links;
          case "a grant holds its directory" replacement;
          case "rollback leaves replacements alone" rollback;
          case "grants end with their invocation" lifetime;
          case "operational failures" failures;
          case "UTF-8 contents and names" utf8;
        ] );
    ]
