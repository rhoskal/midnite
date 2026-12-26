open Cmdliner

type format = Html | Markdown

let run file library output format : (unit, string) result =
  let files ~title pages =
    match format with
    | Html -> Docs.Html.files ~title pages
    | Markdown -> Docs.Markdown.files ~title pages
  in
  let extension = match format with Html -> ".html" | Markdown -> ".md" in
  (* Write the reference [pages] into the directory, and say that [what] is
     documented there. *)
  let write ~title ~what pages =
    match Docs.Reference.clash ~extension pages with
    | Some message -> Error message
    | None -> (
        match
          List.iter
            (fun (name, text) -> Cli.write (Filename.concat output name) text)
            (files ~title pages)
        with
        | exception Sys_error message -> Error message
        | () ->
            Printf.printf "Documented %s in %s\n" what output;
            Ok ())
  in
  (* The pages of a program, once every example on them has passed the type
     checker: a reference shows no call that the function no longer takes. *)
  let documented (program : Semantics.Type_checker.program) pages =
    Result.map
      (fun (_ : Semantics.Type_checker.examples list) ->
        (* Check the examples in internal helpers too, but don't publish a
           page for each one just because the public module uses it. *)
        let entry =
          Option.map Common.Module_id.name
            (List.hd (List.rev program.modules)).name
        in
        List.filter
          (fun (page : Docs.Reference.page) ->
            Some page.name = entry
            || not (Semantics.Type_checker.is_internal program page.name))
          pages)
      (Docs.Reference.check_examples ~library:Standard_library.modules program
         pages)
  in
  match (file, library) with
  | Some _, true ->
      Error
        "--library writes the reference of the standard library, and takes no \
         file"
  | None, false ->
      Error
        "name the file of the module to document, or write --library for the \
         standard library"
  | None, true -> (
      let library = Standard_library.modules in
      match
        Result.bind (Docs.Reference.library_program ~library) (fun program ->
            documented program (Docs.Reference.of_library program))
      with
      | Ok pages ->
          write ~title:"The standard library" ~what:"the standard library" pages
      | Error diagnostic ->
          (* A mistake in the library is one in the compiler. *)
          Cli.report diagnostic;
          Error "could not compile the standard library")
  | Some file, false -> (
      (* A file without a header exposes nothing, so there is nothing to
         write about it. *)
      let refuses (entry : Frontend.Loader.file) =
        match entry.name with
        | Some _ -> None
        | None ->
            Some
              (Printf.sprintf
                 "%s has no header, so it is a script and exposes nothing to \
                  document"
                 file)
      in
      match
        Cli.compile ~refuses
          ~emit:(fun program ->
            documented program (Docs.Reference.of_program program))
          file
      with
      | Error message -> Error message
      | Ok pages -> write ~title:"Modules" ~what:file pages)

let cmd =
  let doc = "Write the reference of a module from its doc comments" in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Writes a page for the module in $(i,FILE) and one for every module of \
         the program that it reaches through its imports, omitting \
         dependencies and internal helpers of packages. An index lists the \
         pages. A page shows what the module exposes: each declaration with \
         its types, and the doc comment above it.";
      `P
        "With $(b,--library) and no $(i,FILE), writes the reference of the \
         standard library that this compiler has.";
    ]
  in
  let info = Cmd.info "docs" ~doc ~man in

  let file =
    let doc =
      "The Midnite source file ($(b,.nite)) of a module. A file without a \
       header exposes nothing, and is not documented."
    in
    Arg.(value & pos 0 (some non_dir_file) None & info [] ~docv:"FILE" ~doc)
  in
  let library =
    let doc = "Document the standard library instead of a file." in
    Arg.(value & flag & info [ "library" ] ~doc)
  in
  let output =
    let doc =
      "The directory to write into, which is made if it is not there. Every \
       page goes directly into it under the name of its module, as in \
       $(b,Geometry.Shape.html), beside $(b,index.html)."
    in
    Arg.(
      required
      & opt (some string) None
      & info [ "o"; "output" ] ~docv:"DIR" ~doc)
  in
  let format =
    let doc =
      "What to write: $(b,html), or $(b,markdown) for the text of the doc \
       comments as it was written, under the declarations."
    in
    Arg.(
      value
      & opt (enum [ ("html", Html); ("markdown", Markdown) ]) Html
      & info [ "format" ] ~docv:"FORMAT" ~doc)
  in

  Cmd.make info Term.(const run $ file $ library $ output $ format)
