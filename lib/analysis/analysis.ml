open Common
open Frontend
open Semantics

type error = Input of string | Diagnostic of Diagnostics.t

type t = {
  entry : string;
  result : (Type_checker.program, error) result;
  reads : string list;
  listings : string list;
  source : string -> string option;
}

(* What [path] contributes to a listing of [directory]. A new file can
   introduce a directory at each step of a dotted import. *)
let rec child directory path =
  let parent = Filename.dirname path in
  if parent = path then None
  else if parent = directory then Some (Filename.basename path)
  else child directory parent

let check ~library ~(files : Loader.files) ~unsaved ~entry =
  let reads = ref [] and listings = ref [] in
  let read path =
    let result =
      match List.assoc_opt path unsaved with
      | Some text -> Ok text
      | None -> files.read path
    in
    reads := (path, result) :: !reads;
    result
  in
  let list directory =
    listings := directory :: !listings;
    let add names (path, _) =
      match child directory path with
      | Some name when not (List.mem name names) -> name :: names
      | _ -> names
    in
    List.fold_left add (files.list directory) unsaved
  in
  let result =
    match read entry with
    | Error message -> Error (Input message)
    | Ok source ->
        Result.bind
          (Loader.load ~library ~files:{ read; list } ~path:entry ~source)
          (Type_checker.check_program ~library)
        |> Result.map_error (fun d -> Diagnostic d)
  in
  let sources = !reads in
  let source path =
    match List.assoc_opt path sources with
    | Some result -> Result.to_option result
    | None -> Loader.standard_source ~library path
  in
  {
    entry;
    result;
    reads = List.rev_map fst sources;
    listings = List.rev !listings;
    source;
  }

let lint snapshot =
  match snapshot.result with
  | Error _ as error -> error
  | Ok program -> Ok (Lint.check (List.hd (List.rev program.modules)))
