{
  description = "Haskell DSL for generating ESPHome YAML configurations";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    flake-utils.url = "github:numtide/flake-utils";
    nix-filter.url = "github:numtide/nix-filter";
    feedback.url = "github:NorfairKing/feedback";

    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    pre-commit-hooks.inputs.nixpkgs.follows = "nixpkgs";
    weeder-nix.url = "github:NorfairKing/weeder-nix";
    weeder-nix.inputs = {
      nixpkgs.follows = "nixpkgs";
      pre-commit-hooks.follows = "pre-commit-hooks";
    };
  };

  outputs = {
    self,
    nixpkgs,
    flake-utils,
    feedback,
    nix-filter,
    pre-commit-hooks,
    ...
  } @ inputs: let
    pkgsFor = system:
      import nixpkgs {
        inherit system;
        overlays = [self.overlays.default];
      };
    filteredSrc = nix-filter.lib {
      root = ./.;
      include = [
        "app/"
        "bench/"
        "src/"
        "test/"
        "package.yaml"
        "LICENSE"
      ];
    };
  in
    {
      overlays.default = final: prev: rec {
        espbunker = final.haskell.lib.justStaticExecutables haskellPackages.espbunker;
        haskellPackages =
          prev.haskell.packages.ghc912.override
          (old: {
            overrides =
              final.lib.composeExtensions
              (old.overrides or (_: _: {}))
              (
                self: super: {
                  espbunker =
                    (self.callCabal2nix "espbunker" filteredSrc {}).overrideAttrs
                    (
                      oldAttrs: {
                        nativeBuildInputs =
                          oldAttrs.nativeBuildInputs ++ [final.esphome];
                      }
                    );
                }
              );
          });
      };
    }
    // flake-utils.lib.eachDefaultSystem (
      system: let
        pkgs = pkgsFor system;
        precommitCheck = pre-commit-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            # actionlint.enable = true;
            alejandra.enable = true;
            hlint.enable = true;
            hpack.enable = true;
            markdownlint.enable = true;
            nil.enable = true;
            ormolu.enable = true;
            ripsecrets.enable = true;
          };
        };
      in rec {
        packages = rec {
          inherit (pkgs) espbunker;
          default = espbunker;
          bench-results =
            pkgs.haskell.lib.dontHaddock
            (pkgs.haskell.lib.overrideCabal
              (pkgs.haskellPackages.espbunker.overrideAttrs (old: {
                pname = "espbunker-bench-results";
                installPhase = ''
                  runHook preInstall
                  mkdir -p $out
                  ./Setup bench --benchmark-options="--output $out/report.html --json $out/results.json --csv $out/results.csv +RTS -T"
                  runHook postInstall
                '';
              }))
              (old: {
                doBenchmark = true;
                doCheck = false;
              }));
        };

        apps = {
          espbunker = flake-utils.lib.mkApp {drv = packages.espbunker;};
          default = apps.espbunker;
        };

        checks = {
          pre-commit-check = precommitCheck;
          weeder-check = inputs.weeder-nix.lib.${system}.makeWeederCheck {
            haskellPackages = pkgs.haskellPackages;
            packages = ["espbunker"];
            reportOnly = true;
          };
        };

        devShells.default = pkgs.haskellPackages.shellFor {
          packages = p: [
            (pkgs.haskell.lib.overrideCabal p.espbunker (old: {
              libraryHaskellDepends =
                (old.libraryHaskellDepends or []) ++ [p.criterion];
            }))
          ];
          buildInputs = with pkgs;
          with pkgs.haskellPackages; [
            # actionlint
            alejandra
            cabal-install
            criterion
            esphome
            feedback.packages.${system}.default
            ghcid
            haskell-language-server
            hlint
            nil
            ormolu
            statix
          ];
          inherit (precommitCheck) shellHook;
        };
      }
    );
  nixConfig = {
    extra-substituters = "https://opensource.cachix.org";
    extra-trusted-public-keys = "opensource.cachix.org-1:6t9YnrHI+t4lUilDKP2sNvmFA9LCKdShfrtwPqj2vKc=";
  };
}
