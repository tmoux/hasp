{
  description = "hasp - Typed algebraic parser combinators with linear-time guarantees";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs =
    { self, nixpkgs }:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = import nixpkgs { inherit system; };
          hpkgs = pkgs.haskellPackages;
          hasp = hpkgs.callCabal2nix "hasp" ./. { };
        in
        {
          default = hasp;
          inherit hasp;
        }
      );

      checks = forAllSystems (system: {
        hasp = self.packages.${system}.hasp;
      });

      devShells = forAllSystems (
        system:
        let
          pkgs = import nixpkgs { inherit system; };
          hpkgs = pkgs.haskellPackages;
          haspDev = pkgs.haskell.lib.overrideCabal
            (hpkgs.callCabal2nixWithOptions "hasp" ./. "--benchmark" { })
            (old: {
              testHaskellDepends =
                (old.testHaskellDepends or [ ]) ++ (old.benchmarkHaskellDepends or [ ]);
            });
        in
        {
          default = hpkgs.shellFor {
            packages = _: [ haspDev ];
            nativeBuildInputs = with pkgs; [
              cabal-install
              hpkgs.haskell-language-server
              hpkgs.fourmolu
              hpkgs.hlint
              hpkgs.cabal-gild
              hpkgs.ghcid
              hpkgs.tasty-discover
              hpkgs.alex
              hpkgs.happy
              pkg-config
              zlib
            ];
            shellHook = ''
              echo "hasp dev shell ready (GHC $(ghc --numeric-version), cabal $(cabal --numeric-version))"
            '';
          };
        }
      );
    };
}
