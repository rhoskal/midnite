open Cmdliner
module Directory = Host.Directory

let main =
  {|module Main exposing
    ( main
    )

import Cli
import Console
import Greeting


fun start() =
    let
        name = List.join(Cli.arguments(), ~separator = " ")
    in
    match Console.write_line(Greeting.hello(name)) with
    | Ok(Unit) -> Cli.Success
    | Err(_) -> Cli.Failure("Could not write the greeting.")
    end


main = Cli.program(start)
|}

let greeting =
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

let greeting_test =
  {|module GreetingTest exposing
    ( empty_name
    )

import Greeting
import Test


fun empty_name() =
    Test.equal(Greeting.hello(""), ~expected = "Hello, world!")
|}

let readme =
  {|# Hello, world!

[Main](src/Main.nite) reads the name and prints the greeting. To change
what it says, edit [Greeting](src/Greeting.nite) and add a case to
[GreetingTest](test/GreetingTest.nite).

## Commands

With [Midnite](https://github.com/rhoskal/midnite) and Node.js on your
`PATH`, run these from this directory:

| Command | What it does |
|---|---|
| `midnite run src/Main.nite` | Print `Hello, world!` |
| `midnite run src/Main.nite -- Alice` | Print `Hello, Alice!` |
| `midnite check src/Main.nite` | Check the program without running it |
| `midnite check src/Greeting.nite` | Show the inferred type of `hello` |
| `midnite fmt` | Format the project in place |
| `midnite fmt --check` | Check the layout without changing any files |
| `midnite lint` | Find likely mistakes and suggest clearer code |
| `midnite test` | Run the tests and documentation examples |

## Naming conventions

- **Modules:** `PascalCase`. The filename must match exactly, including
  case: `GreetingTest` goes in `GreetingTest.nite`.
- **Module directories:** `PascalCase` below `src/` and `test/`.
  For example, `GreetingCards.Template` goes in `src/GreetingCards/Template.nite`.
- **Scripts without a module header:** `snake_case`, as in `say_hello.nite`.
- **Values, functions, parameters and fields:** `snake_case`, as in `empty_name`.

## Organising tests

- **Test suites:** Mirror the path under `src/` and add `Test` to the module
  name. For example, test `src/Greeting.nite` in `test/GreetingTest.nite`.
- **Private helpers:** If only one suite uses a helper, keep it in that suite.
- **Shared helpers:** Create `test/Support/` when suites share a helper.
  For example, import `test/Support/Fixture.nite` with
  `import Support.Fixture as Fixture`.

Application modules can't import from `test/`.
|}

let is_readme name =
  let name = String.lowercase_ascii name in
  name = "readme" || String.starts_with ~prefix:"readme." name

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
  let entries = Directory.names root |> List.sort String.compare in
  match List.find_opt (conflict root) entries with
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
      @@ fun () ->
      let sources =
        [ "src/Main.nite"; "src/Greeting.nite"; "test/GreetingTest.nite" ]
      in
      if List.exists is_readme entries then Ok sources
      else
        Directory.with_new_file root "README.md" readme @@ fun () ->
        Ok ("README.md" :: sources)

let next_steps path files =
  print_endline "Created a Midnite project:";
  List.iter (Printf.printf "  %s\n") files;
  print_endline "\nTry it:";
  (if path <> "." then
     let dir = if path.[0] = '-' then "./" ^ path else path in
     Printf.printf "  cd %s\n" (Filename.quote dir));
  print_endline "  midnite run src/Main.nite -- Alice";
  print_endline "  midnite check src/Greeting.nite";
  print_endline "  midnite test"

let run path =
  match Directory.with_destination path (create path) with
  | Ok files -> Ok (next_steps path files)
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
         $(b,test/GreetingTest.nite). Add $(b,README.md) unless there's \
         already a README. No prompts, downloads or Git changes.";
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
