open Cmdliner
open Frontend

type error =
  | File_not_found of string
  | Not_midnite_file of string
  | Io_error of string * string
  | Conflicting_flags
  | Would_be_reformatted of string

let pp_error ppf err =
  match err with
  | File_not_found path -> Format.fprintf ppf "file not found: %s" path
  | Not_midnite_file path -> Format.fprintf ppf "%s is not a .nite file" path
  | Io_error (path, msg) -> Format.fprintf ppf "error accessing %s: %s" path msg
  | Conflicting_flags ->
      Format.pp_print_string ppf "--check and --stdout cannot be used together"
  | Would_be_reformatted path ->
      Format.fprintf ppf "%s would be reformatted" path

let ext = ".nite"

let rec collect_recursive dir =
  let items = Sys.readdir dir in
  Array.to_list items
  |> List.filter_map (fun name ->
      let full_path = Filename.concat dir name in
      if Sys.is_directory full_path then Some (collect_recursive full_path)
      else if Filename.check_suffix name ext then Some [ full_path ]
      else None)
  |> List.concat

let collect_files target : (string list, error) result =
  if not (Sys.file_exists target) then Error (File_not_found target)
  else if Sys.is_directory target then Ok (collect_recursive target)
  else if Filename.check_suffix target ext then Ok [ target ]
  else Error (Not_midnite_file target)

let read_and_format filename : (string, error) result =
  try
    let in_channel = open_in filename in
    let original =
      really_input_string in_channel (in_channel_length in_channel)
    in
    close_in in_channel;

    let lexer = Lexer.create original filename in
    let parser = Parser.create lexer in
    let ast = Parser.parse_expr parser in
    Ok (Formatter.format_expr ast)
  with Sys_error msg -> Error (Io_error (filename, msg))

let format_in_place filename : (unit, error) result =
  match read_and_format filename with
  | Error err -> Error err
  | Ok formatted -> (
      try
        let out_channel = open_out filename in
        output_string out_channel formatted;
        close_out out_channel;
        Ok ()
      with Sys_error msg -> Error (Io_error (filename, msg)))

let check_format filename : (unit, error) result =
  match read_and_format filename with
  | Error err -> Error err
  | Ok formatted -> (
      try
        let in_channel = open_in filename in
        let original =
          really_input_string in_channel (in_channel_length in_channel)
        in
        close_in in_channel;
        if formatted <> original then Error (Would_be_reformatted filename)
        else Ok ()
      with Sys_error msg -> Error (Io_error (filename, msg)))

let print_to_stdout filename : (unit, error) result =
  match read_and_format filename with
  | Error err -> Error err
  | Ok formatted ->
      print_string formatted;
      Ok ()

let run target check stdout : (unit, string) result =
  if check && stdout then
    Error (Format.asprintf "%a" pp_error Conflicting_flags)
  else
    match collect_files target with
    | Error err -> Error (Format.asprintf "%a" pp_error err)
    | Ok files ->
        let rec process = function
          | [] -> Ok ()
          | file :: rest -> (
              let result =
                if check then check_format file
                else if stdout then print_to_stdout file
                else format_in_place file
              in
              match result with
              | Error err -> Error (Format.asprintf "%a" pp_error err)
              | Ok () -> process rest)
        in
        process files

let cmd =
  let doc = "Format source code file or directory" in
  let info = Cmd.info "fmt" ~doc in

  let path_arg =
    let doc = "File or directory to format" in
    Arg.(required & pos 0 (some file) None & info [] ~docv:"PATH" ~doc)
  in

  let check_flag =
    let doc =
      "Do not write changes. Exit with non-zero if any file would be modified."
    in
    Arg.(value & flag & info [ "check" ] ~doc)
  in

  let stdout_flag =
    let doc = "Write formatted output to stdout instead of modifying files." in
    Arg.(value & flag & info [ "stdout" ] ~doc)
  in

  Cmd.make info Term.(const run $ path_arg $ check_flag $ stdout_flag)
