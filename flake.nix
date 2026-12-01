{
  description = "Database migrations that form a directed acyclic graph";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hspkgs = pkgs.haskellPackages.extend (
          final: _prev: {
            dag-migrations = final.callCabal2nix "dag-migrations" ./dag-migrations { };
          }
        );
      in
      {
        packages.default = hspkgs.dag-migrations;
        packages.dag-migrations = hspkgs.dag-migrations;

        devShells.default = hspkgs.shellFor {
          packages = p: [ p.dag-migrations ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.ormolu
            hspkgs.haskell-language-server
          ];
        };
      }
    );
}
