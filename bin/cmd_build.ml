open Cmdliner

let run file output : (unit, string) result =
  (* By default write the entry beside its source. With an output path,
     use its directory as the root for the other modules. *)
  let emit =
    Backend.Codegen.generate_program ~entry_in_place:(Option.is_none output)
  in
  let refuses (entry : Frontend.Loader.file) =
    if entry.origin = Test && Option.is_none output then
      Some
        "a test client can import from two source trees; give the output a \
         place of its own with -o"
    else None
  in
  match Cli.compile ~refuses ~emit file with
  | Error message -> Error message
  | Ok (compiled : Backend.Codegen.compiled) -> (
      let target =
        match output with
        | Some target -> target
        | None -> Filename.remove_extension file ^ ".mjs"
      in
      (* Compare all output names from the same root. Even when the entry is
         written in place, Midnite/Option.mjs can be midnite/Option.mjs. *)
      let rec place directory relative = function
        | 0 -> (directory, relative)
        | down ->
            place
              (Filename.dirname directory)
              (Filename.concat (Filename.basename directory) relative)
              (down - 1)
      in
      (* From inside src/Geometry the user can write just Demo.nite. Count
         back up from the same complete module path as the loader. *)
      let here =
        if compiled.entry_down = 0 then target
        else Cli.tree_path ~testing:false file
      in
      let directory, relative =
        place (Filename.dirname here) (Filename.basename target)
          compiled.entry_down
      in
      let same name =
        String.lowercase_ascii name = String.lowercase_ascii relative
      in
      let rec top name =
        match Filename.dirname name with "." -> name | above -> top above
      in
      let in_directory (name, _) = Filename.dirname name <> "." in
      let module_of name =
        String.concat "."
          (String.split_on_char '/' (Filename.remove_extension name))
      in
      match
        ( List.find_opt (fun (name, _) -> same name) compiled.modules,
          List.find_opt
            (fun entry -> in_directory entry && same (top (fst entry)))
            compiled.modules )
      with
      | Some (name, _), _
        when Filename.dirname name = Frontend.Loader.standard_directory ->
          Error
            (Printf.sprintf
               "%s is where the standard module `%s` goes; choose another name \
                with -o"
               target
               (Filename.remove_extension (Filename.basename name)))
      | Some (name, _), _ ->
          Error
            (Printf.sprintf
               "%s is where the module `%s` of this program goes; choose \
                another name with -o"
               target (module_of name))
      | None, Some (name, _) when top name = Frontend.Loader.standard_directory
        ->
          Error
            (Printf.sprintf
               "%s is where the modules of the standard library go; choose \
                another name with -o"
               target)
      | None, Some (name, _) when top name = Backend.Codegen.package_directory
        ->
          Error
            (Printf.sprintf
               "%s is where package dependencies go; choose another name with \
                -o"
               target)
      | None, Some (name, _) ->
          Error
            (Printf.sprintf
               "%s is the directory that the module `%s` of this program goes \
                into; choose another name with -o"
               target (module_of name))
      | None, None -> (
          match Cli.one_file compiled.modules with
          | Some message -> Error message
          | None -> (
              match
                List.iter
                  (fun (name, javascript) ->
                    Cli.write_module ~directory name javascript)
                  compiled.modules;
                Cli.write target compiled.entry
              with
              | exception Sys_error message -> Error message
              | () ->
                  Printf.printf "Compiled %s to %s\n" file target;
                  Ok ())))

let cmd =
  let doc = "Compile a program to JavaScript modules" in
  let info = Cmd.info "build" ~doc in

  let output =
    let doc =
      "Where to write the JavaScript module of $(i,FILE). Defaults to \
       $(i,FILE) with its extension replaced by $(b,.mjs). A client in \
       $(b,test/) requires an explicit output path. With $(i,PATH), write \
       imported modules from the directory of $(i,PATH), so that \
       $(b,Geometry.Shape) goes to $(b,Geometry/Shape.mjs). Standard modules \
       go under $(b,midnite/) and package dependencies under \
       $(b,midnite-packages/). Missing directories are created."
    in
    Arg.(
      value & opt (some string) None & info [ "o"; "output" ] ~docv:"PATH" ~doc)
  in

  Cmd.make info Term.(const run $ Cli.source_file $ output)
