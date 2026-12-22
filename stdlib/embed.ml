open Frontend

let read path = In_channel.with_open_bin path In_channel.input_all

let () =
  let paths = List.sort compare (List.tl (Array.to_list Sys.argv)) in
  let modules, tables =
    List.partition
      (fun path -> Filename.check_suffix path Loader.extension)
      paths
  in
  print_string "let modules =\n  [\n";
  List.iter
    (fun path ->
      let name = Filename.remove_extension (Filename.basename path) in
      let table = Library_source.table path in
      let generated =
        if List.mem table tables then Some (read table) else None
      in
      let source = Library_source.compose (read path) generated in
      Printf.printf "    (%S, %S);\n" name source)
    modules;
  print_string "  ]\n"
