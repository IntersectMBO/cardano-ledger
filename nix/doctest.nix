# Provide a custom-built doctest that's compatible with haskell.nix

{ config, nixpkgs }:

let
  doctest = nixpkgs.haskell-nix.hackage-package {
    name = "doctest";
    version = "0.24.3";
    inherit (config) compiler-nix-name;
    # ghc-paths >= 0.1.0.13 uses build-type: Hooks and needs Cabal >= 3.16,
    # which haskell.nix's setup builder can't handle when GHC's bundled Cabal is older.
    cabalProjectLocal = ''
      constraints: ghc-paths < 0.1.0.13
    '';
    modules = [{
      packages = {
        ghc-paths.patches = nixpkgs.haskellPackages.ghc-paths.patches;
      };
    }];
  };
in { doctest = doctest.getComponent "exe:doctest"; }
