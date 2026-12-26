{
  lib,
  stdenv,
  apple-sdk_15,
  makeBinaryWrapper,
  nodejs-slim_24,
  ocamlPackages,
  python3,
  doCheck ? false,
}:

ocamlPackages.buildDunePackage {
  pname = "midnite";
  version = "0.1.0";
  outputs = [ "out" ];

  src = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions (
      [
        ../LICENSE
        ../bin
        ../dune-project
        ../lib
        ../midnite.opam
        ../stdlib
      ]
      ++ lib.optionals doCheck [
        ../docs
        ../test
      ]
    );
  };

  nativeBuildInputs = [ makeBinaryWrapper ];
  buildInputs =
    (with ocamlPackages; [
      cmarkit
      cmdliner
      jsonrpc
      lsp
      otoml
      uucp
      yojson
    ])
    # File.publish needs CLONE_NOFOLLOW_ANY in sys/clonefile.h.
    ++ lib.optional stdenv.hostPlatform.isDarwin apple-sdk_15;

  inherit doCheck;
  checkInputs = [ ocamlPackages.alcotest ];
  nativeCheckInputs = [
    nodejs-slim_24
    # Only the private package trust experiment uses the TUF reference client.
    (python3.withPackages (p: [
      p.tuf
      p.securesystemslib
      p.cryptography
      p.freezegun
    ]))
  ];
  __darwinAllowLocalNetworking = doCheck; # HTTP tests bind to loopback.

  postInstall = ''
    wrapProgram "$out/bin/midnite" --prefix PATH : ${lib.makeBinPath [ nodejs-slim_24 ]}
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/midnite" init hello
    PATH=/nowhere "$out/bin/midnite" run hello/src/Main.nite -- Nix | grep -Fx 'Hello, Nix!'
    runHook postInstallCheck
  '';

  meta = {
    mainProgram = "midnite";
    license = lib.licenses.asl20;
  };
}
