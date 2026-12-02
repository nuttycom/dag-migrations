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
            dag-migrations-conformance =
              final.callCabal2nix "dag-migrations-conformance" ./dag-migrations-conformance
                { };
          }
        );
      in
      {
        packages.default = hspkgs.dag-migrations;
        packages.dag-migrations = hspkgs.dag-migrations;
        packages.dag-migrations-conformance = hspkgs.dag-migrations-conformance;

        devShells.default = hspkgs.shellFor {
          packages = p: [
            p.dag-migrations
            p.dag-migrations-conformance
          ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.postgresql
            pkgs.ormolu
            hspkgs.haskell-language-server
          ];
        };
      }
    );
}
