{
  description = "The Midnite compiler";

  inputs = {
    nix-ocaml.url = "github:nix-ocaml/nix-overlays";
    nixpkgs.follows = "nix-ocaml/nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      nix-ocaml,
    }:
    let
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];

      forEachSystem =
        f:
        nixpkgs.lib.genAttrs systems (
          system:
          f {
            inherit system;
            pkgs = nixpkgs.legacyPackages.${system};
            ocamlPackages = nix-ocaml.legacyPackages.${system}.ocaml-ng.ocamlPackages_5_5;
          }
        );
    in
    {
      packages = forEachSystem (
        { pkgs, ocamlPackages, ... }:
        {
          default = pkgs.callPackage ./nix { inherit ocamlPackages; };
        }
      );

      checks = forEachSystem (
        { system, ... }:
        {
          midnite = self.packages.${system}.default.override { doCheck = true; };
        }
      );

      devShells = forEachSystem (
        {
          pkgs,
          ocamlPackages,
          system,
        }:
        {
          default = import ./nix/shell.nix {
            inherit pkgs ocamlPackages;
            midnite = self.checks.${system}.midnite;
          };
        }
      );

      formatter = forEachSystem ({ pkgs, ... }: pkgs.nixfmt);
    };
}
