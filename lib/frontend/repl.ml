(** Interactive REPL for Midnite. *)

let run () =
  print_endline "Midnite REPL (type :q or Ctrl+D to quit)\n";

  let rec loop () =
    Printf.printf "➢ ";
    Out_channel.flush stdout;

    match input_line stdin with
    | exception End_of_file ->
        print_endline "\nGoodbye!";
        ()
    | line -> (
        match String.trim line with
        | "" -> loop ()
        | ":q" | ":quit" ->
            print_endline "Goodbye!";
            ()
        | input ->
            begin try
              let lexer = Lexer.create input "<repl>" in
              let parser = Parser.create lexer in
              let expr = Parser.parse_expr parser in
              let value = Evaluator.eval expr in
              print_endline (Evaluator.string_of_value value)
            with
            | Parser.Error (Parser.Unexpected_token _) ->
                Printf.eprintf "Parse error: unexpected token\n"
            | exn -> Printf.eprintf "Error: %s\n" (Printexc.to_string exn)
            end;
            loop ())
  in
  loop ()
