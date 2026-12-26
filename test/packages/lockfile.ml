open Selection

let format = 2

let encode { project; releases } =
  let requirement { target; since; before } =
    `List
      [ `String (name target); `String (number since); `String (number before) ]
  in
  let requirements needs = `List (List.map requirement needs) in
  let release { package; version; requires; digest } =
    `Assoc
      [
        ("package", `String (name package));
        ("version", `String (number version));
        ("blake2b-256", `String digest);
        ("requires", requirements requires);
      ]
  in
  Yojson.Basic.pretty_to_string
    (`Assoc
       [
         ("format", `Int format);
         ("root", `String (name project.root));
         ("dependencies", requirements project.dependencies);
         ("test-dependencies", requirements project.test_dependencies);
         ("releases", `List (List.map release releases));
       ])
  ^ "\n"

let decode text =
  let exception Invalid in
  let invalid () = raise_notrace Invalid in
  let slug s =
    if
      s <> ""
      && s.[0] >= 'a'
      && s.[0] <= 'z'
      && String.for_all
           (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false)
           s
    then s
    else invalid ()
  in
  let id value =
    match String.split_on_char ':' value with
    | [ source; scoped ] -> (
        match String.split_on_char '/' scoped with
        | [ scope; name ] ->
            Scope.{ source = slug source; scope = slug scope; name = slug name }
        | _ -> invalid ())
    | _ -> invalid ()
  in
  let version s =
    match String.split_on_char '.' s |> List.map int_of_string_opt with
    | [ Some a; Some b; Some c ]
      when a > 0 && b >= 0 && c >= 0 && number (a, b, c) = s ->
        (a, b, c)
    | _ -> invalid ()
  in
  let need = function
    | `List [ `String target; `String since; `String before ] ->
        { target = id target; since = version since; before = version before }
    | _ -> invalid ()
  in
  let needs = function `List xs -> List.map need xs | _ -> invalid () in
  let fields = function
    | `Assoc xs -> List.sort (fun (a, _) (b, _) -> String.compare a b) xs
    | _ -> invalid ()
  in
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
  in
  try
    match fields (Yojson.Basic.from_string text) with
    | [
     ("dependencies", dependencies);
     ("format", `Int v);
     ("releases", `List rows);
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
        Ok { project; releases = List.map release rows }
    | _ -> invalid ()
  with Invalid | Yojson.Json_error _ ->
    Error "invalid experimental package lock"
