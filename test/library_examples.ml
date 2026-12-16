(* Prints a Midnite program that runs every example in the doc comments of the
   standard library: its [main] is where each example is that is not [True],
   so it is the empty list when all of them hold. The CLI test runs it. *)

open Frontend
open Docs

let () =
  let library = Standard_library.modules in
  let ( let* ) = Result.bind in
  let examples =
    let* program = Reference.library_program ~library in
    List.fold_left
      (fun examples page ->
        let* examples = examples in
        let* more = Reference.examples page in
        Ok (examples @ more))
      (Ok [])
      (Reference.of_library program)
  in
  match examples with
  | Error diagnostic ->
      prerr_endline diagnostic.message;
      exit 1
  | Ok examples ->
      (* A module that no file has by default is imported. *)
      List.iter
        (fun (name, _) ->
          if not (List.mem_assoc name Loader.defaults) then
            Printf.printf "import %s\n" name)
        library;
      print_string
        "fun failed(examples) =\n\
        \  examples\n\
        \  |> List.filter(fn (example) -> not Pair.second(example))\n\
        \  |> List.map(Pair.first)\n\n\
         main =\n\
        \  failed([\n";
      List.iteri
        (fun index (example : Example.t) ->
          Printf.printf "    Pair(\"%s:%d\",\n" example.location.filename
            example.location.position.line;
          List.iter
            (fun (line : string Ast.located) ->
              Printf.printf "      %s\n" line.node)
            example.lines;
          Printf.printf "    )%s\n"
            (if index = List.length examples - 1 then "" else ","))
        examples;
      print_string "  ])\n"
