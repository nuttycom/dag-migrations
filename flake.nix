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
            # The tests need a PostgreSQL server, which the check phase
            # starts with scripts/with-test-postgres. The phase replaces the
            # builder's, keeping its check flags; the package needs neither
            # its test wrapper nor testTargets.
            dag-migrations-postgresql-simple = pkgs.haskell.lib.overrideCabal (final.callCabal2nix
              "dag-migrations-postgresql-simple"
              ./dag-migrations-postgresql-simple
              { }
            ) (old: {
              testToolDepends = (old.testToolDepends or [ ]) ++ [ pkgs.postgresql ];
              checkPhase = ''
                runHook preCheck
                ${pkgs.bash}/bin/bash ${./scripts/with-test-postgres} ./Setup test \
                  --show-details=streaming $checkFlags ''${checkFlagsArray:+"''${checkFlagsArray[@]}"}
                runHook postCheck
              '';
            });
          }
        );
      in
      {
        packages.default = hspkgs.dag-migrations;
        packages.dag-migrations = hspkgs.dag-migrations;
        packages.dag-migrations-conformance = hspkgs.dag-migrations-conformance;
        packages.dag-migrations-postgresql-simple = hspkgs.dag-migrations-postgresql-simple;

        devShells.default = hspkgs.shellFor {
          packages = p: [
            p.dag-migrations
            p.dag-migrations-conformance
            p.dag-migrations-postgresql-simple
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
