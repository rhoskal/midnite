{
  pkgs,
  ocamlPackages,
  midnite,
}:

pkgs.mkShell {
  inputsFrom = [ midnite ];

  packages =
    (with pkgs; [
      just
      nixd
      nixfmt
    ])
    ++ (with ocamlPackages; [
      ocaml-lsp
      ocamlformat_0_29_0
      odoc
      utop
    ])
    ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      pkgs.inotify-tools
      pkgs.libnotify
    ]
    ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
      pkgs.terminal-notifier
    ];

  shellHook = ''
    export LC_ALL=en_US.UTF-8
    export PATH="$PWD/_build/install/default/bin:$PATH"
  '';
}
