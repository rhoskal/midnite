open Selection

let format = 2

let requirements needs =
  let requirement { target; since; before } =
    `List
      [ `String (name target); `String (number since); `String (number before) ]
  in
  `List (List.map requirement needs)

let records releases =
  let release { package; version; requires; digest } =
    `Assoc
      [
        ("package", `String (name package));
        ("version", `String (number version));
        ("blake2b-256", `String digest);
        ("requires", requirements requires);
      ]
  in
  `List (List.map release releases)

let text json = Yojson.Basic.pretty_to_string json ^ "\n"
let encode_releases releases = text (records releases)

let encode { project; releases } =
  text
    (`Assoc
       [
         ("format", `Int format);
         ("root", `String (name project.root));
         ("dependencies", requirements project.dependencies);
         ("test-dependencies", requirements project.test_dependencies);
         ("releases", records releases);
       ])

exception Invalid

let invalid () = raise_notrace Invalid

let id value =
  match Common.Package_id.of_string value with
  | Some ({ authority = Some _; _ } as id) -> id
  | _ -> invalid ()

let version s =
  match String.split_on_char '.' s |> List.map int_of_string_opt with
  | [ Some a; Some b; Some c ]
    when a > 0 && b >= 0 && c >= 0 && number (a, b, c) = s ->
      (a, b, c)
  | _ -> invalid ()

let pin text =
  match String.split_on_char '@' text with
  | [ package; number ] -> (
      try Some (id package, version number) with Invalid -> None)
  | _ -> None

let need = function
  | `List [ `String target; `String since; `String before ] ->
      let since = version since and before = version before in
      if since >= before then invalid ();
      { target = id target; since; before }
  | _ -> invalid ()

let needs = function `List xs -> List.map need xs | _ -> invalid ()

let fields = function
  | `Assoc xs -> List.sort (fun (a, _) (b, _) -> String.compare a b) xs
  | _ -> invalid ()

let release value =
  match fields value with
  | [
   ("blake2b-256", `String digest);
   ("package", `String package);
   ("requires", dependencies);
   ("version", `String v);
  ]
    when String.length digest = 2 * Digest.BLAKE256.hash_length
         && String.for_all
              (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
              digest ->
      {
        package = id package;
        version = version v;
        requires = needs dependencies;
        digest;
      }
  | _ -> invalid ()

let releases = function `List rows -> List.map release rows | _ -> invalid ()

let parse message read text =
  try Ok (read (Yojson.Basic.from_string text))
  with Invalid | Yojson.Json_error _ -> Error message

let decode_releases =
  parse "invalid experimental release records" (fun json ->
      let rows = releases json in
      let keys = List.map (fun r -> (r.package, r.version)) rows in
      if List.compare_lengths keys (List.sort_uniq compare keys) <> 0 then
        invalid ();
      rows)

let decode =
  parse "invalid experimental package lock" (fun json ->
      match fields json with
      | [
       ("dependencies", dependencies);
       ("format", `Int v);
       ("releases", rows);
       ("root", `String root);
       ("test-dependencies", tests);
      ]
        when v = format ->
          let project =
            {
              root = id root;
              dependencies = needs dependencies;
              test_dependencies = needs tests;
            }
          in
          { project; releases = releases rows }
      | _ -> invalid ())
