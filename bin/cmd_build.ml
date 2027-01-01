open Cmdliner

let run file output : (unit, string) result =
  (* Without a place to write to, the output goes where the source is: the
     ES module of every file beside the file. With one, the entry is written
     there under the name given, and the other modules from its directory. *)
  let emit (context : Semantics.Type_checker.context) =
    Javascript.Codegen.generate_program ~entry_in_place:(Option.is_none output)
      context.program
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
  | Ok (compiled : Javascript.Codegen.compiled) -> (
      let target =
        match output with
        | Some target -> target
        | None -> Filename.remove_extension file ^ ".mjs"
      in
      (* Compare every output from the same directory. Where the file system
         ignores case, an entry at [Midnite/Option.mjs] would take the place
         of the standard library's [midnite/Option.mjs]. *)
      let rec place directory relative = function
        | 0 -> (directory, relative)
        | down ->
            place
              (Filename.dirname directory)
              (Filename.concat (Filename.basename directory) relative)
              (down - 1)
      in
      let directory, relative =
        place (Filename.dirname target) (Filename.basename target)
          compiled.entry_down
      in
      let entry = String.lowercase_ascii relative in
      let same name = String.lowercase_ascii name = entry in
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
       $(i,FILE) with its extension replaced by $(b,.mjs), which puts the \
       JavaScript module of every file of the program beside that file. A \
       client in $(b,test/) requires an explicit output path. With $(i,PATH), \
       every module that $(i,FILE) reaches is written from the directory of \
       $(i,PATH): under its own name, in a directory for each name before a \
       dot, so that $(b,Geometry.Shape) goes to $(b,Geometry/Shape.mjs). The \
       modules of the standard library that the program uses go into \
       $(b,midnite/) there. A directory of $(i,PATH) that is not there is \
       made."
    in
    Arg.(
      value & opt (some string) None & info [ "o"; "output" ] ~docv:"PATH" ~doc)
  in

  Cmd.make info Term.(const run $ Cli.source_file $ output)
