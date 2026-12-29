inputs: final: prev:

let
  inherit (prev) lib;
  inherit (final) haskell-nix;

  # Local packages from cabal.project.
  projectPackageNames = [
    "ouroboros-consensus"
    "ouroboros-consensus-cardano"
    "ouroboros-consensus-protocol"
    "ouroboros-consensus-diffusion"
    "sop-extras"
    "strict-sop-core"
  ];
  hsPkgs = haskell-nix.cabalProject {
    src = ./..;
    compiler-nix-name = "ghc967";
    flake.variants = {
      ghc910 = { compiler-nix-name = lib.mkForce "ghc9101"; };
    };
    inputMap = {
      "https://chap.intersectmbo.org/" = inputs.CHaP;
    };
    modules = [
      {
        packages = lib.genAttrs projectPackageNames (_: {
          ghcOptions = [ "-Werror" ];
        });
      }
      {
        # Options related to tasty-golden:
        packages.ouroboros-consensus-cardano.components.tests =
          lib.listToAttrs (builtins.map
            (n: lib.nameValuePair "${n}-test" {
              testFlags = lib.mkForce [ "--no-create" ];
              extraSrcFiles = [ "golden/${n}/**/*" ];
            }) [ "byron" "shelley" "cardano" ]);
      }
    ];
    flake.variants = {
      noAsserts = {
        src = lib.mkForce (final.applyPatches {
          name = "consensus-src-no-asserts";
          src = ./..;
          postPatch = ''echo > asserts.cabal'';
        });
      };
      profiled = {
        modules = [{
          enableLibraryProfiling = true;
          enableProfiling = true;
          # https://well-typed.com/blog/2023/03/prof-late/
          profilingDetail = "late";
        }];
      };
    };
  };
in
{
  inherit hsPkgs;
}
