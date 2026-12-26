open Alcotest
open Frontend

(* Keep every attempted read, including failed ones. A rejected path or
   package name must not be probed just to improve the error message. *)
let check_graph ?(tests = false) ?(root = "/work") inputs expected_reads =
  let reads = ref [] in
  let read path =
    reads := path :: !reads;
    List.assoc_opt path inputs |> Option.to_result ~none:"missing"
  in
  let at =
    Common.Location.
      {
        filename = "Main.nite";
        span = { start = 0; stop = 0 };
        position = { line = 1; column = 1 };
      }
  in
  let result =
    Common.Diagnostics.catch (fun () ->
        Workspace.load ~at ~read ~directory:root ~reserved:Loader.reserved
          ~tests)
  in
  check (list string) "only expected reads" expected_reads (List.rev !reads);
  result

let accepted = function
  | Ok graph -> graph
  | Error (d : Common.Diagnostics.t) -> fail d.message

let rejected reason = function
  | Error (d : Common.Diagnostics.t)
    when String.includes ~affix:reason d.message ->
      ()
  | Error d -> failf "expected %s, got %s" reason d.message
  | Ok _ -> failf "expected %s" reason

let root = "/work/midnite.toml"
let kit = "/work/kit/midnite.toml"
let app = "[package]\nname = 'team/app'\nexposes = []\n"

let member =
  "[package]\nworkspace = '..'\nname = 'team/kit'\nexposes = ['Check']\n"

let catalog = app ^ "[workspace]\n\"team/kit\" = 'kit'\n"
let normal = "[dependencies]\n\"team/kit\" = { modules = ['Check'] }\n"

let isolated_tests () =
  let inputs =
    [
      ( root,
        catalog ^ "[test-dependencies]\n\"team/kit\" = { modules = ['Check'] }"
      );
      ( kit,
        member
        ^ "[test-dependencies]\n\"team/unavailable\" = { modules = ['Other'] }"
      );
    ]
  in
  let production = accepted (check_graph inputs [ root ]) in
  let suite = accepted (check_graph ~tests:true inputs [ root; kit ]) in
  let visible package test =
    Option.is_some (Workspace.resolve package ~test "Check")
  in
  check bool "no test graph in production" false (visible production true);
  check bool "no privilege passed to application modules" false
    (visible suite false);
  check bool "test client" true (visible suite true)

let private_paths () =
  List.iter
    (fun path ->
      let text =
        app ^ "[workspace]\n\"team/kit\" = '" ^ path ^ "'\n" ^ normal
      in
      rejected "below the workspace" (check_graph [ (root, text) ] [ root ]))
    [ "/outside"; "../kit"; "kit/../outside"; "kit//other" ];
  rejected "must name an ancestor"
    (check_graph
       [
         ( kit,
           "[package]\n\
            name = 'team/kit'\n\
            workspace = '../outside'\n\
            exposes = []" );
       ]
       ~root:"/work/kit" [ kit ]);
  rejected "only the workspace root"
    (check_graph
       [
         (root, catalog ^ normal);
         (kit, member ^ "[workspace]\n\"other/data\" = 'data'");
       ]
       [ root; kit ])

let membership () =
  rejected "not in the local workspace"
    (check_graph
       [
         (root, app ^ "[workspace]\n\"another/kit\" = 'kit'\n" ^ normal);
         (kit, member);
       ]
       [ root ]);
  rejected "not a member at this path"
    (check_graph ~root:"/work/kit"
       [ (kit, member); (root, app ^ "[workspace]\n\"team/kit\" = 'other'") ]
       [ kit; root ]);
  rejected "expected package"
    (check_graph [ (root, catalog ^ normal); (kit, app) ] [ root; kit ])

let authorities () =
  let other = "/work/other/midnite.toml" in
  let sources =
    app
    ^ {|[workspace]
"company:team/kit" = "kit"
"public:team/kit" = "other"
|}
  in
  let both =
    sources
    ^ {|[dependencies]
"company:team/kit" = { modules = ["Check"] }
"public:team/kit" = { modules = ["Check"], prefix = "Other" }
|}
  in
  let inputs = [ (root, both); (kit, member); (other, member) ] in
  let client = accepted (check_graph inputs [ root; kit; other ]) in
  let module_id spelling =
    let package, name =
      Option.get (Workspace.resolve client ~test:false spelling)
    in
    Workspace.identity (Some package) name
  in
  let own = accepted (check_graph ~root:"/work/kit" inputs [ kit; root ]) in
  let here = Workspace.identity (Some own) "Check" in
  check bool "same as entry and import" true (here = module_id "Check");
  check bool "same name, different authority" false
    (here = module_id "Other.Check");
  check string "import does not rename the module" "public:team/kit:Check"
    (Common.Module_id.key (module_id "Other.Check"));
  check bool "not a dependency of itself" false
    (Common.Module_id.dependency ~root:(Some (Workspace.id own)) here);
  check bool "dependency of the client" true
    (Common.Module_id.dependency ~root:(Some (Workspace.id client)) here);
  rejected "not in the local workspace"
    (check_graph [ (root, sources ^ normal) ] [ root ]);
  rejected "directory of both"
    (check_graph [ (root, catalog ^ "'public:team/kit' = 'kit'") ] [ root ]);
  rejected "only the workspace can assign an authority"
    (check_graph
       [
         (root, both);
         (kit, "[package]\nname = 'company:team/kit'\nexposes = []");
       ]
       [ root; kit ])

let source_edges () =
  let client =
    app
    ^ {|[workspace]
"company:team/kit" = "kit"
"public:team/lib" = "lib"
"public:team/kit" = "other"
[dependencies]
|}
  in
  let local = "'company:team/kit' = { modules = ['Check'] }\n" in
  let lib = "'public:team/lib' = { modules = ['Api'] }" in
  let library = "/work/lib/midnite.toml"
  and other = "/work/other/midnite.toml" in
  let supplier edge =
    ( library,
      {|[package]
name = "team/lib"
workspace = ".."
exposes = ["Api"]
|} ^ edge
    )
  in
  let graph =
    accepted
      (check_graph
         [
           (root, client ^ local ^ lib);
           (kit, member);
           supplier normal;
           (other, member);
         ]
         [ root; kit; library; other ])
  in
  let supplying package name =
    fst (Option.get (Workspace.resolve package ~test:false name))
  in
  check string "implicit edge stays at the requester's authority"
    "public:team/kit"
    (Workspace.name (supplying (supplying graph "Api") "Check"));
  let forbidden = supplier ("[dependencies]\n" ^ local) in
  rejected "another authority"
    (check_graph [ (root, client ^ lib); forbidden ] [ root; library ]);
  rejected "another authority"
    (check_graph
       [ (root, client ^ local ^ lib); (kit, member); forbidden ]
       [ root; kit; library ]);
  rejected "could not read `/work/other/midnite.toml`"
    (check_graph
       [ (root, client ^ local ^ lib); (kit, member); supplier normal ]
       [ root; kit; library; other ])

let overlapping_roots () =
  let reject members =
    let text = app ^ "[workspace]\n" ^ members in
    rejected "belongs to the enclosing project"
      (check_graph [ (root, text) ] [ root ])
  in
  reject "'company:team/kit' = 'src'";
  reject "'team/helpers' = 'test'";
  reject "'company:team/kit' = 'lib/src'\n'public:team/kit' = 'lib'";
  reject "'public:team/kit' = 'lib'\n'company:team/kit' = 'lib/test'"

let selected () =
  let id name = Option.get (Common.Package_id.of_string name) in
  let project = id "company:team/app" in
  let private_kit = id "company:team/kit"
  and public_kit = id "public:team/kit" in
  let local = (private_kit, "/work/kit") and mirror = (public_kit, "/mirror") in
  let graph ?(dependencies = [ local; mirror ]) ?(reserved = Loader.reserved)
      requires requests =
    Common.Diagnostics.catch @@ fun () ->
    (* The local catalogue points at a different supplier, and the original
       workspace of this release is not even present in the snapshot. *)
    let root =
      Workspace.bind ~owner:project ~directory:"/work" ~requires
        ~test_dependencies:[] (catalog ^ requests)
    in
    let bind (owner, directory) =
      Workspace.bind ~owner ~directory ~requires:[]
        "[package]\nname = 'team/kit'\nworkspace = '../..'\nexposes = ['Check']"
    in
    Workspace.selected ~root
      ~dependencies:(List.map bind dependencies)
      ~reserved
  in
  let supplier package spelling =
    fst (Option.get (Workspace.resolve package ~test:false spelling))
  in
  let only = accepted (graph ~dependencies:[ mirror ] [ public_kit ] normal) in
  check string "only the supplied edge, not a catalogue or default"
    "public:team/kit"
    (Workspace.name (supplier only "Check"));
  check string "use the selected path" "/mirror"
    (Workspace.directory (supplier only "Check"));
  (* Same snapshot, different standard names. Replaying just the release
     pins cannot reproduce the earlier language environment. *)
  rejected "non-standard module"
    (graph ~dependencies:[ mirror ]
       ~reserved:("Check" :: Loader.reserved)
       [ public_kit ] normal);
  let both = [ private_kit; public_kit ] in
  let explicit =
    {|[dependencies]
"company:team/kit" = { modules = ["Check"] }
"public:team/kit" = { modules = ["Check"], prefix = "Other" }
|}
  in
  let chosen = accepted (graph both explicit) in
  check string "first" "company:team/kit"
    (Workspace.name (supplier chosen "Check"));
  check string "second" "public:team/kit"
    (Workspace.name (supplier chosen "Other.Check"));
  rejected "name the authority" (graph both normal);
  rejected "not permitted" (graph [ private_kit ] explicit);
  rejected "does not match" (graph [ private_kit ] "");
  rejected "no selected source"
    (graph ~dependencies:[ local ] [ public_kit ] normal);
  rejected "needs an authority"
    (graph ~dependencies:[ (id "team/kit", "/other") ] [] "");
  rejected "expected package"
    (graph ~dependencies:[ (id "company:another/kit", "/other") ] [] "");
  rejected "more than one source" (graph ~dependencies:[ mirror; mirror ] [] "");
  rejected "directory of both"
    (graph ~dependencies:[ (public_kit, "/work") ] [] "");
  (* Otherwise a module of the supplier could be read as a local module,
     without going through its package or its public exports. *)
  List.iter
    (fun directory ->
      rejected "belongs to the enclosing project"
        (graph ~dependencies:[ (public_kit, directory) ] [ public_kit ] normal))
    [ "/work/src"; "/work/Internal"; "/work/src/Tools/Data" ]

let selected_tests () =
  let id name = Option.get (Common.Package_id.of_string name) in
  let kit = id "company:team/kit" in
  let graph tests =
    Common.Diagnostics.catch @@ fun () ->
    let root =
      Workspace.bind ~owner:(id "company:team/app") ~directory:"/work"
        ~requires:[] ~test_dependencies:tests
        (app ^ "[test-dependencies]\n\"team/kit\" = { modules = ['Check'] }")
    in
    Workspace.selected ~root ~dependencies:[] ~reserved:Loader.reserved
  in
  rejected "not permitted" (graph []);
  rejected "needs an authority" (graph [ id "team/kit" ]);
  let production = accepted (graph [ kit ]) in
  check bool "test requirements checked, but no test import" false
    (Option.is_some (Workspace.resolve production ~test:true "Check"))

let missing_manifests () =
  let unavailable ~from ~path = function
    | Ok _ -> fail "expected an unreadable manifest"
    | Error (d : Common.Diagnostics.t) ->
        check string "referring file" from d.location.filename;
        check string "missing input"
          (Printf.sprintf "could not read `%s`: missing" path)
          d.message
  in
  unavailable ~from:"Main.nite" ~path:root (check_graph [] [ root ]);
  unavailable ~from:kit ~path:root
    (check_graph ~root:"/work/kit" [ (kit, member) ] [ kit; root ]);
  unavailable ~from:root ~path:kit
    (check_graph [ (root, catalog ^ normal) ] [ root; kit ])

let locations () =
  let points text fragment line column =
    match check_graph [ (root, text) ] [ root ] with
    | Ok _ -> fail "expected a manifest diagnostic"
    | Error d ->
        let at = d.location in
        check string "manifest" root at.filename;
        check int "line" line at.position.line;
        check int "character, not byte" column at.position.column;
        check string "underlined text" fragment
          (String.sub text at.span.start (at.span.stop - at.span.start))
  in
  points (app ^ "z = 99999999999999999999999") "99999999999999999999999" 4 5;
  points (app ^ "name = 'other/app'") "name" 4 1;
  points (app ^ "[[unknown]]") "unknown" 4 3;
  points
    (app ^ "[dependencies]\n'other/lib' = { modules = ['Api'] }")
    "'other/lib'" 5 1;
  points "package = { name = 'λ', mystery = 1 }" "mystery" 1 25;
  points "# name = 'bad'\r\npackage.name = 'bad'\r\n" "'bad'" 2 16;
  points "[package]\nname = 'team/app'\nexposes = ['Api', # 'Api'\n  'Api']"
    "'Api'" 4 3;
  points "[package]\nname = 'team/app'\nexposes = ['Api'] ]" "]" 3 19;
  points "[package]\nname = 'team/app'\nexposes = [\"\"\"Api\"\"\", 'File']"
    "'File'" 3 23;
  points "[package]\n\"n\\u0061me\" = 'bad'" "'bad'" 2 15;
  points "[package]\nname = 'team/app'\n[bogus.child]" "bogus" 3 2

let deep_paths () =
  let depth = 2048 in
  let repeat s = String.concat "" (List.init depth (fun _ -> s)) in
  let check_at text reason column =
    let result = check_graph [ (root, text) ] [ root ] in
    rejected reason result;
    let d = Result.get_error result in
    check int "first invalid field or item" column d.location.position.column
  in
  let fields = "[package]\nname='team/app'\nexposes = " in
  let nested = String.make depth '[' ^ "'Api'" ^ String.make depth ']' in
  check_at (fields ^ nested) "expected a string" 12;
  check_at (app ^ repeat "x." ^ "y=1") "unknown manifest key `x`" 1;
  check_at
    (fields ^ repeat "{x=" ^ "1" ^ String.make depth '}')
    "expected an array" 11

let invalid_graph () =
  let try_ reason text =
    rejected reason (check_graph [ (root, text) ] [ root ])
  in
  try_ "invalid `midnite.toml`" "[package";
  try_ "scope/name" "[package]\nname = 'ambiguous'\nexposes = []";
  try_ "listed twice" "[package]\nname = 'team/app'\nexposes = ['A', 'A']";
  let conflict =
    "[package]\n\
     name = 'team/app'\n\
     exposes = ['Check']\n\
     [workspace]\n\
     \"team/kit\" = 'kit'\n" ^ normal
  in
  rejected "both exposes"
    (check_graph [ (root, conflict); (kit, member) ] [ root; kit ]);
  try_ "non-standard module"
    (catalog
   ^ "[dependencies]\n\"team/kit\" = { modules = ['Check'], prefix = 'File' }");
  let with_kit extra =
    check_graph
      [ (root, catalog ^ normal); (kit, member ^ extra) ]
      [ root; kit ]
  in
  rejected "package cycle"
    (with_kit "[dependencies]\n\"team/app\" = { modules = [] }");
  rejected "selected twice"
    (check_graph ~tests:true
       [
         ( root,
           catalog ^ normal
           ^ "[test-dependencies]\n\
              \"team/kit\" = { modules = ['Check'], prefix = 'Other' }" );
         (kit, member);
       ]
       [ root; kit ])

let () =
  run "Local workspace"
    [
      ( "graph",
        [
          test_case "root tests only" `Quick isolated_tests;
          test_case "no arbitrary paths or nested catalogues" `Quick
            private_paths;
          test_case "scope and directory must agree in both directions" `Quick
            membership;
          test_case "one owner as entry or dependency, distinct authorities"
            `Quick authorities;
          test_case "no cross-authority lookup, reuse or fallback" `Quick
            source_edges;
          test_case "a source or test tree cannot have a second owner" `Quick
            overlapping_roots;
          test_case
            "selected owners and paths cannot be redirected by a checkout"
            `Quick selected;
          test_case "check selected test edges without loading them" `Quick
            selected_tests;
          test_case "unreadable manifests point at the referring file" `Quick
            missing_manifests;
          test_case "point into headers, dotted keys, values and array items"
            `Quick locations;
          test_case "deep arrays, inline tables and dotted keys" `Quick
            deep_paths;
          test_case "reject invalid inputs before loading source" `Quick
            invalid_graph;
        ] );
    ]
