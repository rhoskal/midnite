open Cmdliner
module Directory = Host.Directory

let main =
  {|module Main exposing (main)

import Cli
import Console
import Greeting

fun start() =
  let name = List.join(Cli.arguments(), ~separator = " ") in
  match Console.write_line(Greeting.hello(name)) with
  | Ok(Unit) -> Cli.Success
  | Err(_) -> Cli.Failure("Could not write the greeting.")
  end

main = Cli.program(start)
|}

let greeting =
  {|module Greeting exposing (hello)

## Greet someone by name, or the world if the name is empty.
##
## ```
## Greeting.hello("Alice") == "Hello, Alice!"
## ```
fun hello(name) =
  let who = if name == "" then "world" else name in
  "Hello, " <> who <> "!"
|}

let greeting_test =
  {|module GreetingTest exposing (empty_name)

import Greeting
import Test

fun empty_name() =
  Test.equal(Greeting.hello(""), ~expected = "Hello, world!")
|}

let printable path =
  String.is_valid_utf_8 path
  && not (String.exists (fun c -> c < ' ' || c = '\127') path)

let quote path =
  if printable path then Filename.quote path else Printf.sprintf "%S" path

(* Adding src/ would change where test looks for application modules. Don't
   merge trees or descend into an existing project to guess what's safe. *)
let conflict root name =
  match String.lowercase_ascii name with
  | "src" | "test" -> true
  | _ when name.[0] = '.' -> false
  | _ when Filename.check_suffix name Cli.extension -> true
  | _ -> (
      try Directory.is_directory_at root name
      with Unix.Unix_error ((EACCES | ELOOP), _, _) -> true)

let create path root =
  match
    Directory.names root |> List.sort String.compare
    |> List.find_opt (conflict root)
  with
  | Some name ->
      let existing = if path = "." then name else Filename.concat path name in
      Error
        (Printf.sprintf
           "%s already exists; choose a new directory with `midnite init DIR`"
           (quote existing))
  | None ->
      Directory.with_new_directory root "src" @@ fun src ->
      Directory.with_new_directory root "test" @@ fun test ->
      Directory.with_new_file src "Main.nite" main @@ fun () ->
      Directory.with_new_file src "Greeting.nite" greeting @@ fun () ->
      Directory.with_new_file test "GreetingTest.nite" greeting_test
      @@ fun () -> Ok ()

let next_steps path =
  print_endline "Created a Midnite project:";
  print_endline "  src/Main.nite";
  print_endline "  src/Greeting.nite";
  print_endline "  test/GreetingTest.nite";
  print_endline "\nTry it:";
  (if path <> "." then
     let dir = if path.[0] = '-' then "./" ^ path else path in
     Printf.printf "  cd %s\n" (Filename.quote dir));
  print_endline "  midnite run src/Main.nite -- Alice";
  print_endline "  midnite check src/Greeting.nite";
  print_endline "  midnite test"

let run path =
  match Directory.with_destination path (create path) with
  | Ok () -> Ok (next_steps path)
  | Error _ as error -> error
  | exception Unix.Unix_error (error, _, name) ->
      let reason =
        match error with
        | ENOENT -> "the parent directory must already exist"
        | ENOTDIR -> quote name ^ " is not a directory"
        | ELOOP -> quote name ^ " is a symbolic link; use a physical path"
        | EACCES | EPERM -> "permission denied; choose a writable directory"
        | _ -> Unix.error_message error
      in
      Error (Printf.sprintf "cannot initialize %s: %s" (quote path) reason)

let cmd =
  let doc =
    "Create a runnable Midnite project with a test and a documentation example"
  in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Create $(b,src/Main.nite), $(b,src/Greeting.nite) and \
         $(b,test/GreetingTest.nite). No prompts, downloads or Git changes.";
      `P
        "Use a new or empty directory. Hidden entries such as $(b,.git) and \
         ordinary files such as a README are fine. Existing $(b,src) or \
         $(b,test) entries, Midnite sources and visible subdirectories are \
         not. No symbolic links are followed.";
    ]
  in
  let info = Cmd.info "init" ~doc ~man in
  let directory =
    let doc = "Where to start the project. The parent directory must exist." in
    let parser path =
      if path = "" || not (printable path) then
        Error "expected a non-empty UTF-8 path without control characters"
      else Ok path
    in
    let destination = Arg.Conv.of_conv ~parser Arg.dirpath in
    Arg.(value & pos 0 destination "." & info [] ~docv:"DIR" ~doc)
  in
  Cmd.make info Term.(const run $ directory)
