let () =
  let paths = List.sort compare (List.tl (Array.to_list Sys.argv)) in
  print_string "let modules =\n  [\n";
  List.iter
    (fun path ->
      let name = Filename.remove_extension (Filename.basename path) in
      let source = In_channel.with_open_bin path In_channel.input_all in
      Printf.printf "    (%S, %S);\n" name source)
    paths;
  print_string "  ]\n"
